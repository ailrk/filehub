{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
module Data.File
  ( FileType(..)
  , FileContent(..)
  , File(..)
  , FileInfo
  , FileWithContent
  , IsLink(..)
  , defaultFileInfo
  , defaultFileWithContent
  , withContent
  , extractFileInfo
  , version
  )
  where

import Data.ByteString (ByteString)
import Data.Maybe (fromMaybe)
import Data.Time (UTCTime, defaultTimeLocale, formatTime)
import GHC.Generics (Generic)
import Network.Mime (MimeType)
import Conduit (ConduitT, ResourceT)
import Text.Debug (Debug (..))
import Data.ClientPath (AbsPath (..))


data FileType
  = Regular
  | Dir
  deriving (Show, Eq, Ord, Generic)


data IsLink
  = Link
  | BrokenLink
  | NotLink
  deriving (Eq, Show, Generic, Debug)

instance Debug FileType


data FileContent
  = FileContentRaw ByteString
  -- ^ Raw bytestring content
  | FileContentConduit (ConduitT () ByteString (ResourceT IO) ())
  -- ^ Content is ready as conduit
  | FileContentDir [FileWithContent]
  -- ^ Directory structure
  | FileContentNull
  -- ^ No content


instance Debug FileContent where
  debug (FileContentRaw _)     = "FileContentRaw"
  debug (FileContentConduit _) = "FileContentConduit"
  debug (FileContentDir _)     = "FileContentDir"
  debug FileContentNull        = "FileContentNull"


data File a = File
  { path     :: AbsPath
  , atime    :: Maybe UTCTime
  , mtime    :: Maybe UTCTime
  , size     :: Maybe Integer
  , mimetype :: MimeType
  , isLink   :: IsLink
  , content  :: a
  }
  deriving (Eq, Show, Generic, Debug)


-- | What changes when the file's content does: "mtime-size", or just the size
-- where the storage tells no mtime. The file's ETag, and the `v` in a URL the
-- browser may keep (see `serve`).
version :: File a -> String
version file = maybe "" (\t -> formatTime defaultTimeLocale "%s" t <> "-") file.mtime <> show (fromMaybe 0 file.size)


type FileInfo        = File FileType
type FileWithContent = File FileContent


defaultFileInfo :: FileInfo
defaultFileInfo =
  File
    { path      = AbsPath ""
    , atime     = Nothing
    , mtime     = Nothing
    , size      = Nothing
    , mimetype  = "application/octet-stream"
    , isLink    = NotLink
    , content   = Regular
    }


defaultFileWithContent :: FileWithContent
defaultFileWithContent =
  File
    { path      = AbsPath ""
    , atime     = Nothing
    , mtime     = Nothing
    , size      = Nothing
    , mimetype  = "application/octet-stream"
    , isLink    = NotLink
    , content   = FileContentNull
    }


withContent :: FileInfo -> FileContent -> FileWithContent
withContent file content =
  File
    { path      = file.path
    , atime     = file.atime
    , mtime     = file.mtime
    , size      = file.size
    , mimetype  = file.mimetype
    , isLink    = NotLink
    , content   = content
    }


extractFileInfo :: FileWithContent -> FileInfo
extractFileInfo file =
  File
    { path     = file.path
    , atime    = file.atime
    , mtime    = file.mtime
    , size     = file.size
    , mimetype = file.mimetype
    , isLink    = NotLink
    , content  = case file.content of
                   FileContentDir _ -> Dir
                   _ -> Regular
    }
