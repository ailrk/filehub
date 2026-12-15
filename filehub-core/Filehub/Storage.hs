module Filehub.Storage where


import Data.ByteString (ByteString)
import Conduit (ResourceT)
import Data.File (FileInfo, FileWithContent)
import Data.ClientPath (ClientPath, AbsPath)
import Data.Conduit (ConduitT)
import Prelude hiding (readFile, writeFile)
import Servant.Multipart ( Mem, FileData )


data Storage m = Storage
  { get         :: AbsPath -> m FileInfo

  , read        :: FileInfo -> m ByteString

  , readStream  :: FileInfo -> Maybe Integer -> Maybe Integer -> m (ConduitT () ByteString (ResourceT IO) ())

  , write       :: FileWithContent -> m ()

  , mv          :: [(AbsPath, AbsPath)] -> m ()

    -- | Make dst a symlink like the symlink src (filesystem targets only).
  , copyLink    :: AbsPath -> AbsPath -> m ()

  , rename      :: AbsPath -> String -> m ()

  , delete      :: AbsPath -> m ()

  , new         :: AbsPath -> m FileInfo

  , newFolder   :: AbsPath -> m FileInfo

  , ls          :: AbsPath -> m [FileInfo]

  , cd          :: AbsPath -> m ()

  , lsCwd       :: m [FileInfo]

  , upload      :: FileData Mem -> m ()

  , download    :: ClientPath -> m (ConduitT () ByteString (ResourceT IO) ())

  , isDirectory :: AbsPath -> m Bool

  , doesExist   :: AbsPath -> m Bool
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
