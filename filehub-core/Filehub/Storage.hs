-- | What a backend does with files: the one interface every backend
-- implements (see Filehub.Backend). It has no state: every operation names the
-- path it acts on. Where a session is (its current folder) is the session's
-- business (Filehub.Session), not the storage's.
module Filehub.Storage
  ( Storage(..)
  , readAll
  , upload
  , invalidFileName
  ) where

import Filehub.Prelude
import Conduit (ResourceT, runConduitRes, sinkLazy, (.|), yieldMany)
import Data.ClientPath (AbsPath(..))
import Data.Conduit (ConduitT)
import Data.File (File(..), FileContent(..), FileInfo, FileWithContent, defaultFileWithContent)
import Filehub.Error (Error'(..), FilehubError(..))
import Prelude hiding (readFile, writeFile)
import Servant.Multipart (Mem, FileData(..))
import System.FilePath ((</>))


data Storage m = Storage
  { get         :: AbsPath -> m FileInfo

    -- | The file's bytes, streamed: from an offset, up to a length.
  , readStream  :: FileInfo -> Maybe Integer -> Maybe Integer -> m (ConduitT () ByteString (ResourceT IO) ())

  , write       :: FileWithContent -> m ()

  , mv          :: [(AbsPath, AbsPath)] -> m ()

    -- | Make dst a symlink like the symlink src. Only for backends whose
    -- capabilities say `symlinks` (see Filehub.Backend).
  , copyLink    :: AbsPath -> AbsPath -> m ()

  , rename      :: AbsPath -> String -> m ()

  , delete      :: AbsPath -> m ()

  , new         :: AbsPath -> m FileInfo

  , newFolder   :: AbsPath -> m FileInfo

  , ls          :: AbsPath -> m [FileInfo]

    -- | A file as is; a folder as a zip, where the backend can make one.
  , download    :: AbsPath -> m (ConduitT () ByteString (ResourceT IO) ())

  , isDirectory :: AbsPath -> m Bool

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
  for_ (invalidFileName name) \why -> throwIO (FilehubError InvalidPath why)
  storage.write defaultFileWithContent
    { path     = AbsPath (dir </> name)
    , mimetype = txt_encode file.fdFileCType
    , size     = Just (fromIntegral (lBS_length payload))
    , content  = FileContentConduit (yieldMany (lBS_toChunks payload))
    }


-- | Why a name can't be used for a new file or folder, if it can't.
-- Shared by every backend.
invalidFileName :: String -> Maybe String
invalidFileName name
  | null name                = Just "Empty filename"
  | '/' `elem` name          = Just "Filename may not contain '/'"
  | '\0' `elem` name         = Just "Filename may not contain null byte"
  | name `elem` [".", ".."]  = Just "Filename may not be '.' or '..'"
  | otherwise                = Nothing
