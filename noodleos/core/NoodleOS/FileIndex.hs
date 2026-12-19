{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE LambdaCase #-}
-- | Every file's name, by target: what searching everywhere looks in
-- (NoodleOS.Server.Search), so a search asks no storage anything.
--
-- It's a copy, kept beside the state file in a SQLite file of its own, and
-- can be thrown away: every target is followed (NoodleOS.Freshness), and
-- whatever is learnt of a folder is put here. What says how far following a
-- target got (when it was last walked whole, where its change feed was read
-- to) is kept with the names it goes with: lose the one, and the other goes.
--
-- A search reads the names in order (an index on them alone): tens of
-- milliseconds for a million files.
--
-- What's written goes through one connection, a call at a time. What's only
-- read (a search, a thumbnail) has connections of its own, a few, so many
-- people looking at once don't wait for each other, nor for a folder being
-- written: the file is in WAL mode, where readers and the writer don't
-- block one another.
module NoodleOS.FileIndex
  ( FileIndex(..)
  , Status(..)
  , Entry(..)
  , open
  , replaceFolder
  , walked
  , cursorOf
  , keepCursor
  , keepOnly
  , search
  , thumbnailOf
  , keepThumbnail
  ) where

import NoodleOS.Prelude
import GHC.Conc (getNumProcessors)
import Control.Monad (replicateM)
import UnliftIO.STM (retrySTM)
import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Concurrent.QSem (QSem, newQSem)
import Data.ClientPath (AbsPath(..))
import Data.File (File(..), FileInfo, FileType(..))
import Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import Database.SQLite.Simple (Connection, Only(..), Query(..), SQLData(..))
import Database.SQLite.Simple qualified as Sqlite
import NoodleOS.Target.Types (TargetId, toText)
import NoodleOS.Location (Location)
import NoodleOS.Location qualified as Location
import System.FilePath (takeFileName)
import System.Posix.Files (ownerReadMode, ownerWriteMode, setFileMode, unionFileModes)
import UnliftIO.Directory (createDirectoryIfMissing)
import System.FilePath (takeDirectory)
import Web.HttpApiData (parseUrlPiece)


data FileIndex = FileIndex
  { conn    :: MVar Connection   -- ^ what's written: one connection, used one call at a time
    -- | Connections to read with, those not in use. None for an index in
    -- memory, which only its one connection sees: it's read through that.
  , readers :: Maybe (TVar [Connection])
    -- | Thumbnails being made at once: as many as there are cores, up to
    -- eight (each holds an image whole in memory).
  , making :: QSem
    -- | How far the walk of each target is (NoodleOS.Freshness). In memory only.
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
shape = 3


-- | Open (or make) the index at a path; ":memory:" keeps it in memory.
open :: FilePath -> IO FileIndex
open file = do
  when (file /= ":memory:") (createDirectoryIfMissing True (takeDirectory file))
  conn <- connect
  -- Names of files tell a lot: only noodleOS's user may read them.
  when (file /= ":memory:") $
    setFileMode file (ownerReadMode `unionFileModes` ownerWriteMode)
  [Only has] <- Sqlite.query_ conn "PRAGMA user_version" :: IO [Only Int]
  when (has /= shape) $ Sqlite.withTransaction conn do
    Sqlite.execute_ conn "DROP TABLE IF EXISTS files"
    -- `folded`: the name in lower case, what a search matches.
    Sqlite.execute_ conn "CREATE TABLE files (target TEXT NOT NULL, path TEXT NOT NULL, parent TEXT NOT NULL, name TEXT NOT NULL, folded TEXT NOT NULL, dir INTEGER NOT NULL, mime TEXT NOT NULL, size INTEGER, modified INTEGER, PRIMARY KEY (target, path))"
    Sqlite.execute_ conn "CREATE INDEX files_parent ON files (target, parent)"
    Sqlite.execute_ conn "CREATE INDEX files_folded ON files (folded)"
    -- A file's thumbnail (NoodleOS.Thumbnail), as of a version of the file
    -- ("mtime-size"). No bytes: one was tried for, and can't be made.
    Sqlite.execute_ conn "DROP TABLE IF EXISTS thumbnails"
    Sqlite.execute_ conn "CREATE TABLE thumbnails (target TEXT NOT NULL, path TEXT NOT NULL, version TEXT NOT NULL, mime TEXT NOT NULL, bytes BLOB NOT NULL, made INTEGER NOT NULL, PRIMARY KEY (target, path))"
    Sqlite.execute_ conn "DROP TABLE IF EXISTS targets"
    Sqlite.execute_ conn "CREATE TABLE targets (target TEXT PRIMARY KEY, walked INTEGER, cursor TEXT)"
    Sqlite.execute_ conn (Query ("PRAGMA user_version = " <> txt_pack (show shape)))
  lock    <- newMVar conn
  readers <- if file == ":memory:" then pure Nothing else do
    made <- replicateM readersAtOnce (connect >>= \c -> c <$ Sqlite.execute_ c "PRAGMA query_only = ON")
    Just <$> newTVarIO made
  was    <- Sqlite.query_ conn "SELECT target, walked FROM targets WHERE walked IS NOT NULL"
  status <- newTVarIO $ map_fromList
    [ (tid, Status { walking = False, finished = Just (posixSecondsToUTCTime (fromIntegral (at :: Int))) })
    | (t, at) <- was, Right tid <- [parseUrlPiece t] ]
  -- One to a core (they're made in C, each on a thread of its own), up to eight.
  making <- newQSem . max 2 . min 8 =<< getNumProcessors
  pure FileIndex { conn = lock, readers, making, status }
  where
    connect = do
      c <- Sqlite.open file
      Sqlite.execute_ c "PRAGMA journal_mode = WAL"
      Sqlite.execute_ c "PRAGMA synchronous = NORMAL"
      Sqlite.execute_ c "PRAGMA busy_timeout = 5000"
      pure c


-- | How many read at the same time: more than that wait their turn.
readersAtOnce :: Int
readersAtOnce = 4


-- | Read the index: with a connection of the readers' where there are any,
-- which doesn't wait for what's being written.
reading :: FileIndex -> (Connection -> IO a) -> IO a
reading idx act = case idx.readers of
  Nothing   -> withMVar idx.conn act
  Just free -> bracket
    (atomically (readTVar free >>= \case { [] -> retrySTM; c : rest -> c <$ writeTVar free rest }))
    (\c -> atomically (modifyTVar' free (c :)))
    act


-- | What a folder holds now. What it held and no longer does goes, with
-- everything that was under it; what's the same isn't written again.
-- True: it wasn't what the index had.
replaceFolder :: FileIndex -> Location -> [FileInfo] -> IO Bool
replaceFolder idx at files = withMVar idx.conn \c -> Sqlite.withTransaction c do
  held <- Sqlite.query c "SELECT path, dir, size, modified FROM files WHERE target = ? AND parent = ?" (t, parent)
  let was = map_fromList [ (p, (d, s, m)) | (p, d, s, m) <- held ] :: Map Text (Bool, Maybe Int, Maybe Int)
      now = map_fromList [ (plain f.path, f) | f <- files, plain f.path /= parent ]
  for_ (map_toList was) \(p, (wasDir, _, _)) -> do
    let stillDir = maybe False (\f -> f.content == Dir) (map_lookup p now)
    unless (map_member p now) do
      Sqlite.execute c "DELETE FROM files WHERE target = ? AND path = ?" (t, p)
      Sqlite.execute c "DELETE FROM thumbnails WHERE target = ? AND path = ?" (t, p)
    -- Everything under a folder that's gone: the paths from "p/" up to "p0" ('0' follows '/').
    when (wasDir && not stillDir) do
      Sqlite.execute c "DELETE FROM files WHERE target = ? AND path >= ? AND path < ?" (t, p <> "/", p <> "0")
      Sqlite.execute c "DELETE FROM thumbnails WHERE target = ? AND path >= ? AND path < ?" (t, p <> "/", p <> "0")
  let fresh = [ (p, f, entry) | (p, f) <- map_toList now
              , let entry = (f.content == Dir, fromIntegral <$> f.size, posix <$> f.mtime)
              , map_lookup p was /= Just entry ]
  for_ fresh \(p, f, (isDir, size, mtime)) -> do
    let name = txt_pack (takeFileName (txt_unpack p))
    -- It's not the file its thumbnail was made of.
    when (map_member p was) $
      Sqlite.execute c "DELETE FROM thumbnails WHERE target = ? AND path = ?" (t, p)
    Sqlite.execute c "INSERT OR REPLACE INTO files (target, path, parent, name, folded, dir, mime, size, modified) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?)"
      (t, p, parent, name, txt_toLower name, isDir, txt_decode f.mimetype, size, mtime)
  pure (not (null fresh) || any (`map_notMember` now) (map_keys was))
  where
    t      = toText (Location.targetOf at)
    parent = plain (Location.pathOf at)
    plain = plainPath
    posix = truncate . utcTimeToPOSIXSeconds :: UTCTime -> Int


-- | The target has just been walked whole: what's here is all of it (as
-- far as a walk goes).
walked :: FileIndex -> TargetId -> IO ()
walked idx tid = do
  now <- time_now
  withMVar idx.conn \c ->
    Sqlite.execute c "INSERT INTO targets (target, walked) VALUES (?, ?) ON CONFLICT (target) DO UPDATE SET walked = excluded.walked"
      (toText tid, truncate (utcTimeToPOSIXSeconds now) :: Int)
  atomically (modifyTVar' idx.status (map_insert tid Status { walking = False, finished = Just now }))


-- | Where the target's change feed was read to: what's here has every change before it.
cursorOf :: FileIndex -> TargetId -> IO (Maybe Text)
cursorOf idx tid = reading idx \c -> do
  rows <- Sqlite.query c "SELECT cursor FROM targets WHERE target = ?" (Only (toText tid))
  pure (listToMaybe [ cursor | Only (Just cursor) <- rows ])


keepCursor :: FileIndex -> TargetId -> Text -> IO ()
keepCursor idx tid cursor = withMVar idx.conn \c ->
  Sqlite.execute c "INSERT INTO targets (target, cursor) VALUES (?, ?) ON CONFLICT (target) DO UPDATE SET cursor = excluded.cursor"
    (toText tid, cursor)


-- | Forget every target but these (one that was removed).
keepOnly :: FileIndex -> [TargetId] -> IO ()
keepOnly idx tids = withMVar idx.conn \c -> do
  has <- (<>) <$> Sqlite.query_ c "SELECT DISTINCT target FROM files" <*> Sqlite.query_ c "SELECT target FROM targets"
  for_ [ t | Only t <- has, t `notElem` map toText tids ] \t -> do
    Sqlite.execute c "DELETE FROM files WHERE target = ?" (Only (t :: Text))
    Sqlite.execute c "DELETE FROM targets WHERE target = ?" (Only t)
    Sqlite.execute c "DELETE FROM thumbnails WHERE target = ?" (Only t)


-- | The files in these targets whose name has every one of the words in it
-- (whatever the case), at most `limit`: a name that starts with the first
-- word before the others, then the shorter names.
search :: FileIndex -> [TargetId] -> [Text] -> Int -> IO [Entry]
search _ [] _ _ = pure []
search _ _ [] _ = pure []
search idx tids ws@(first : _) limit = reading idx \c -> do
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


-- | How many thumbnails are kept: past that, the oldest go.
thumbnailsAtMost :: Int
thumbnailsAtMost = 200000


-- | The thumbnail kept of a file, if it's of this version of it: its type
-- and bytes (no bytes: one can't be made of this file).
thumbnailOf :: FileIndex -> Location -> Text -> IO (Maybe (Text, ByteString))
thumbnailOf idx at version = reading idx \c -> do
  rows <- Sqlite.query c "SELECT mime, bytes FROM thumbnails WHERE target = ? AND path = ? AND version = ?"
            (toText (Location.targetOf at), plainPath (Location.pathOf at), version)
  pure (listToMaybe rows)


-- | Keep a file's thumbnail, in place of any it had. Now and then, where
-- there are more than `thumbnailsAtMost`, the oldest tenth are let go of.
keepThumbnail :: FileIndex -> Location -> Text -> Text -> ByteString -> IO ()
keepThumbnail idx at version mime bytes = withMVar idx.conn \c -> do
  now <- truncate . utcTimeToPOSIXSeconds <$> time_now :: IO Int
  Sqlite.execute c "INSERT OR REPLACE INTO thumbnails (target, path, version, mime, bytes, made) VALUES (?, ?, ?, ?, ?, ?)"
    (toText (Location.targetOf at), plainPath (Location.pathOf at), version, mime, bytes, now)
  when (now `mod` 97 == 0) do
    [Only kept] <- Sqlite.query_ c "SELECT COUNT(*) FROM thumbnails" :: IO [Only Int]
    when (kept > thumbnailsAtMost) $
      Sqlite.execute c "DELETE FROM thumbnails WHERE rowid IN (SELECT rowid FROM thumbnails ORDER BY made LIMIT ?)" (Only (kept `div` 10))


-- | A path as it's kept: no slash at its end (the root, "/", is "").
plainPath :: AbsPath -> Text
plainPath (AbsPath p) = txt_pack (reverse (dropWhile (== '/') (reverse p)))
