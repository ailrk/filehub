{-# LANGUAGE ConstraintKinds #-}
-- | What a backend does with files: the one interface every backend
-- implements (see NoodleOS.Backend). It has no state: every operation names the
-- path it acts on. Where a session is (its current folder) is the session's
-- business (NoodleOS.Session), not the storage's.
module NoodleOS.Storage
  ( Storage(..)
  , MonadStorage
  , readAll
  , upload
  , zipFolder
  , invalidFileName
  ) where

import NoodleOS.Prelude
import Conduit (ResourceT, bracketP, runConduitRes, sinkFile, sinkLazy, sourceFile, (.|), yieldMany)
import Control.Monad.Trans.Resource (MonadResource)
import Control.Service.Cache (MonadCache)
import Control.Service.LockManager (MonadLockManager)
import Data.ClientPath (AbsPath(..))
import Log (MonadLog)
import Data.Conduit (ConduitT)
import Data.File (File(..), FileContent(..), FileInfo, FileType(..), FileWithContent, defaultFileWithContent)
import Data.UUID qualified as UUID
import Data.UUID.V4 qualified as UUID
import Data.Zip qualified as Zip
import NoodleOS.Error (Error'(..), NoodleOSError(..))
import Prelude hiding (readFile, writeFile)
import Servant.Multipart (Mem, FileData(..))
import System.FilePath ((</>), takeFileName)
import UnliftIO.Async (pooledForConcurrentlyN_)
import UnliftIO.Directory (createDirectoryIfMissing, getTemporaryDirectory, removeDirectoryRecursive, removeFile)


-- | What storages need of the monad they run in: to do IO and hand it to
-- other threads, to log, a cache and locks (Control.Service.*), and to hold
-- things open until the request is over. noodleOS's own monad is one
-- (NoodleOS.Monad); the storages don't know it.
type MonadStorage m = (MonadUnliftIO m, MonadLog m, MonadCache m, MonadLockManager m, MonadResource m)


data Storage m = Storage
  { get         :: AbsPath -> m FileInfo

    -- | The file's bytes, streamed: from an offset, up to a length.
  , readStream  :: FileInfo -> Maybe Integer -> Maybe Integer -> m (ConduitT () ByteString (ResourceT IO) ())

  , write       :: FileWithContent -> m ()

  , mv          :: [(AbsPath, AbsPath)] -> m ()

    -- | Make dst a symlink like the symlink src. Only for backends whose
    -- capabilities say `symlinks` (see NoodleOS.Backend).
  , copyLink    :: AbsPath -> AbsPath -> m ()

  , rename      :: AbsPath -> String -> m ()

  , delete      :: AbsPath -> m ()

  , new         :: AbsPath -> m FileInfo

  , newFolder   :: AbsPath -> m FileInfo

  , ls          :: AbsPath -> m [FileInfo]

    -- | A file as is; a folder as a zip, where the backend can make one.
  , download    :: AbsPath -> m (ConduitT () ByteString (ResourceT IO) ())

  , isDirectory :: AbsPath -> m Bool

    -- | Where a path really is, as a path of the same target: symlinks
    -- followed, on backends that have them; the path itself elsewhere. What
    -- access is checked against, besides the path as named (NoodleOS.Access).
  , resolve     :: AbsPath -> m AbsPath

  , doesExist   :: AbsPath -> m Bool
  }


-- | A whole file in memory: for small things (the text editor, previews).
readAll :: MonadIO m => Storage m -> FileInfo -> m ByteString
readAll storage file = do
  source <- storage.readStream file Nothing Nothing
  liftIO (lBS_toStrict <$> runConduitRes (source .| sinkLazy))


-- | An uploaded file, into a folder: the same for every backend.
upload :: MonadIO m => Storage m -> AbsPath -> FileData Mem -> m ()
upload storage (AbsPath dir) file = do
  let name    = txt_unpack file.fdFileName
      payload = file.fdPayload
  for_ (invalidFileName name) \why -> throwIO (NoodleOSError InvalidPath why)
  storage.write defaultFileWithContent
    { path     = AbsPath (dir </> name)
    , mimetype = txt_encode file.fdFileCType
    , size     = Just (fromIntegral (lBS_length payload))
    , content  = FileContentConduit (yieldMany (lBS_toChunks payload))
    }


-- | A folder as a zip, for backends that can't make one themselves: its files
-- are fetched into a temporary copy (a few at a time), zipped, and the copy
-- removed. The zip itself is removed once it's been sent.
zipFolder :: MonadUnliftIO m => Storage m -> AbsPath -> m (ConduitT () ByteString (ResourceT IO) ())
zipFolder storage folder = do
  tmp  <- getTemporaryDirectory
  name <- UUID.toString <$> liftIO UUID.nextRandom
  let copy    = tmp </> ("noodleos-zip-" <> name)
      zipPath = tmp </> ("noodleos-zip-" <> name <> ".zip")
      fetch (AbsPath dir) local = do
        createDirectoryIfMissing True local
        entries <- storage.ls (AbsPath dir)
        pooledForConcurrentlyN_ 4 entries \entry -> do
          let local' = local </> takeFileName (coerce entry.path)
          case entry.content of
            Dir     -> fetch entry.path local'
            Regular -> do
              source <- storage.readStream entry Nothing Nothing
              liftIO (runConduitRes (source .| sinkFile local'))
  (fetch folder copy >> liftIO (Zip.packDir zipPath copy))
    `finally` removeDirectoryRecursive copy
  pure (bracketP (pure ()) (\_ -> removeFile zipPath) (\_ -> sourceFile zipPath))


-- | Why a name can't be used for a new file or folder, if it can't.
-- Shared by every backend.
invalidFileName :: String -> Maybe String
invalidFileName name
  | null name                = Just "Empty filename"
  | '/' `elem` name          = Just "Filename may not contain '/'"
  | '\0' `elem` name         = Just "Filename may not contain null byte"
  | name `elem` [".", ".."]  = Just "Filename may not be '.' or '..'"
  | otherwise                = Nothing
