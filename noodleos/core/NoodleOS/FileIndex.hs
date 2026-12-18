{-# LANGUAGE NamedFieldPuns #-}
-- | Every file's name, by target: what searching everywhere looks in
-- (NoodleOS.Server.Search), so a search asks no storage anything.
--
-- It's a copy, kept beside the state file in a SQLite file of its own, and
-- can be thrown away: NoodleOS.FileIndex.Crawl walks every target to fill
-- it, and every folder anyone lists is brought up to date as they do
-- (`watching`). What changed in a target behind noodleOS's back is found on
-- the next walk.
--
-- A search reads the names in order (an index on them alone): tens of
-- milliseconds for a million files.
module NoodleOS.FileIndex
  ( FileIndex(..)
  , Status(..)
  , Entry(..)
  , open
  , replaceFolder
  , keepOnly
  , search
  , watching
  ) where

import NoodleOS.Prelude
import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Data.ClientPath (AbsPath(..))
import Data.File (File(..), FileInfo, FileType(..))
import Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import Database.SQLite.Simple (Connection, Only(..), Query(..), SQLData(..))
import Database.SQLite.Simple qualified as Sqlite
import NoodleOS.Storage (Storage(..))
import NoodleOS.Target.Types (TargetId, toText)
import System.FilePath (takeFileName)
import System.Posix.Files (ownerReadMode, ownerWriteMode, setFileMode, unionFileModes)
import UnliftIO.Directory (createDirectoryIfMissing)
import UnliftIO.Exception (tryAny)
import System.FilePath (takeDirectory)
import Web.HttpApiData (parseUrlPiece)


data FileIndex = FileIndex
  { conn   :: MVar Connection   -- ^ one connection, used one call at a time
    -- | How far the walk of each target is (NoodleOS.FileIndex.Crawl). In memory only.
  , status :: TVar (Map TargetId Status)
  }


data Status = Status
  { walking  :: Bool
  , finished :: Maybe UTCTime   -- ^ when the last walk ended; Nothing: there hasn't been a whole one
  }


-- | A file or folder, as the index has it.
data Entry = Entry
  { target   :: TargetId
  , path     :: AbsPath
  , name     :: Text
  , isDir    :: Bool
  , mime     :: Text
  , size     :: Maybe Integer
  , modified :: Maybe UTCTime
  }


-- | The table's shape. An index file of another shape is emptied and made
-- again: it's only a copy.
shape :: Int
shape = 1


-- | Open (or make) the index at a path; ":memory:" keeps it in memory.
open :: FilePath -> IO FileIndex
open file = do
  when (file /= ":memory:") (createDirectoryIfMissing True (takeDirectory file))
  conn <- Sqlite.open file
  -- Names of files tell a lot: only noodleOS's user may read them.
  when (file /= ":memory:") $
    setFileMode file (ownerReadMode `unionFileModes` ownerWriteMode)
  Sqlite.execute_ conn "PRAGMA journal_mode = WAL"
  Sqlite.execute_ conn "PRAGMA synchronous = NORMAL"
  Sqlite.execute_ conn "PRAGMA busy_timeout = 5000"
  [Only has] <- Sqlite.query_ conn "PRAGMA user_version" :: IO [Only Int]
  when (has /= shape) $ Sqlite.withTransaction conn do
    Sqlite.execute_ conn "DROP TABLE IF EXISTS files"
    -- `folded`: the name in lower case, what a search matches.
    Sqlite.execute_ conn "CREATE TABLE files (target TEXT NOT NULL, path TEXT NOT NULL, parent TEXT NOT NULL, name TEXT NOT NULL, folded TEXT NOT NULL, dir INTEGER NOT NULL, mime TEXT NOT NULL, size INTEGER, modified INTEGER, PRIMARY KEY (target, path))"
    Sqlite.execute_ conn "CREATE INDEX files_parent ON files (target, parent)"
    Sqlite.execute_ conn "CREATE INDEX files_folded ON files (folded)"
    Sqlite.execute_ conn (Query ("PRAGMA user_version = " <> txt_pack (show shape)))
  lock   <- newMVar conn
  status <- newTVarIO map_empty
  pure FileIndex { conn = lock, status }


-- | What a folder holds now. What it held and no longer does goes, with
-- everything that was under it; what's the same isn't written again.
replaceFolder :: FileIndex -> TargetId -> AbsPath -> [FileInfo] -> IO ()
replaceFolder idx tid dir files = withMVar idx.conn \c -> Sqlite.withTransaction c do
  held <- Sqlite.query c "SELECT path, dir, size, modified FROM files WHERE target = ? AND parent = ?" (t, parent)
  let was = map_fromList [ (p, (d, s, m)) | (p, d, s, m) <- held ] :: Map Text (Bool, Maybe Int, Maybe Int)
      now = map_fromList [ (plain f.path, f) | f <- files, plain f.path /= parent ]
  for_ (map_toList was) \(p, (wasDir, _, _)) -> do
    let stillDir = maybe False (\f -> f.content == Dir) (map_lookup p now)
    unless (map_member p now) $
      Sqlite.execute c "DELETE FROM files WHERE target = ? AND path = ?" (t, p)
    -- Everything under a folder that's gone: the paths from "p/" up to "p0" ('0' follows '/').
    when (wasDir && not stillDir) $
      Sqlite.execute c "DELETE FROM files WHERE target = ? AND path >= ? AND path < ?" (t, p <> "/", p <> "0")
  for_ (map_toList now) \(p, f) -> do
    let isDir = f.content == Dir
        size  = fromIntegral <$> f.size :: Maybe Int
        mtime = posix <$> f.mtime
        name  = txt_pack (takeFileName (txt_unpack p))
    unless (map_lookup p was == Just (isDir, size, mtime)) $
      Sqlite.execute c "INSERT OR REPLACE INTO files (target, path, parent, name, folded, dir, mime, size, modified) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?)"
        (t, p, parent, name, txt_toLower name, isDir, txt_decode f.mimetype, size, mtime)
  where
    t      = toText tid
    parent = plain dir
    -- A path as it's kept: no slash at its end (the root, "/", is "").
    plain (AbsPath p) = txt_pack (reverse (dropWhile (== '/') (reverse p)))
    posix = truncate . utcTimeToPOSIXSeconds :: UTCTime -> Int


-- | Forget every target but these (one that was removed).
keepOnly :: FileIndex -> [TargetId] -> IO ()
keepOnly idx tids = withMVar idx.conn \c -> do
  has <- Sqlite.query_ c "SELECT DISTINCT target FROM files"
  for_ [ t | Only t <- has, t `notElem` map toText tids ] \t ->
    Sqlite.execute c "DELETE FROM files WHERE target = ?" (Only (t :: Text))


-- | The files in these targets whose name has every one of the words in it
-- (whatever the case), at most `limit`: a name that starts with the first
-- word before the others, then the shorter names.
search :: FileIndex -> [TargetId] -> [Text] -> Int -> IO [Entry]
search _ [] _ _ = pure []
search _ _ [] _ = pure []
search idx tids ws@(first : _) limit = withMVar idx.conn \c -> do
  rows <- Sqlite.query c (Query sql) params
  pure [ Entry { target, path = AbsPath (txt_unpack p), name, isDir, mime
               , size = fromIntegral <$> (size :: Maybe Int)
               , modified = posixSecondsToUTCTime . fromIntegral <$> (modified :: Maybe Int) }
       | (t, p, name, isDir, mime, size, modified) <- rows, Right target <- [parseUrlPiece t] ]
  where
    sql = "SELECT target, path, name, dir, mime, size, modified FROM files WHERE "
       <> txt_intercalate " AND " (map (const "folded LIKE ? ESCAPE '\\'") ws)
       <> " AND target IN (" <> txt_intercalate ", " (map (const "?") tids) <> ")"
       <> " ORDER BY (folded LIKE ? ESCAPE '\\') DESC, length(folded), folded LIMIT ?"
    params = map (\w -> SQLText ("%" <> literal w <> "%")) ws
          <> map (SQLText . toText) tids
          <> [ SQLText (literal first <> "%"), SQLInteger (fromIntegral limit) ]
    -- The word itself: LIKE's own characters stand for themselves.
    literal = txt_toLower . txt_replace "%" "\\%" . txt_replace "_" "\\_" . txt_replace "\\" "\\\\"


-- | The storage, with every folder it lists brought up to date in the index.
-- (Not being able to isn't a reason to fail the listing.)
watching :: MonadUnliftIO m => FileIndex -> TargetId -> Storage m -> Storage m
watching idx tid storage = storage
  { ls = \dir -> do
      files <- storage.ls dir
      void (liftIO (tryAny (replaceFolder idx tid dir files)))
      pure files
  }
