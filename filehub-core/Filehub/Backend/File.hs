{-# LANGUAGE NamedFieldPuns #-}
-- | Local folders as targets: `type = "fs"`, `root = "/path"`.
module Filehub.Backend.File (backend) where

import Filehub.Prelude
import Data.ClientPath (AbsPath(..), Root(..), fromClientPath)
import Data.File (File(..))
import Data.DiskUsage (getDiskUsage)
import Data.Map.Strict qualified as Map
import Filehub.Backend.Types (Backend(..), TargetDisplay(..), Capabilities(..))
import Filehub.Error (Error'(..), FilehubError(..))
import Filehub.Monad (Filehub)
import Filehub.Storage (Storage(..))
import Filehub.Storage.File qualified as File
import Log (logAttention)
import System.FilePath (takeFileName, dropTrailingPathSeparator)
import Target.File (FileSys, Target(..), Config(..))
import Target.File qualified as Target
import Text.Toml (TomlValue(..))
import Text.Toml qualified as Toml
import UnliftIO.Directory (doesDirectoryExist)


backend :: Backend FileSys
backend = Backend
  { name         = "fs"
  , label        = "Filesystem"
  , field        = "root"
  , placeholder  = "/path/to/folder"
  , decode       = \tbl -> Config <$> Toml.getString "root" tbl
  , encode       = \FileBackend { root = Root (AbsPath p) } -> Map.fromList [("root", TString (txt_pack p))]
  , initialize   = Target.initialize
  , root         = \FileBackend { root } -> root
  , display      = \FileBackend { targetName, root = Root (AbsPath p) } -> TargetDisplay
      { icon     = "bxs-folder"
      , name     = fromMaybe (txt_pack (case takeFileName (dropTrailingPathSeparator p) of "" -> p; n -> n)) targetName
      , location = txt_pack p
      }
  , storage      = storage
  , usage        = \FileBackend { root = Root (AbsPath p) } -> getDiskUsage p
  , capabilities = Capabilities { symlinks = True, folders = True }
  }


-- | Every operation that follows a path (reads, writes, lists or enters it)
-- refuses one that resolves outside the root, e.g. through a symlink.
-- Operations on an entry itself (get, delete, rename, move) don't follow it.
storage :: Target FileSys -> TVar AbsPath -> Storage Filehub
storage fileSys@FileBackend { root } currentDir =
  Storage
    { get         = File.get
    , read        = \file -> followable file.path >> File.read file
    , readStream  = \file mOff mLen -> followable file.path >> File.readStream file mOff mLen
    , ls          = \dir -> followable dir >> File.ls dir
    , cd          = \dir -> do
                      followable dir
                      exists <- doesDirectoryExist (coerce dir)
                      unless exists do
                        logAttention "[nmb224] dir doesn't exists:" dir
                        throwIO (FilehubError InvalidDir "Can't enter, not a directory")
                      atomically do writeTVar currentDir dir
    , isDirectory = File.isDirectory
    , doesExist   = File.doesExist
    , write       = \file -> followable file.path >> File.write file
    , mv          = File.mv
    , copyLink    = File.copyLink
    , rename      = File.rename
    , delete      = File.delete
    , new         = \path -> followable path >> File.new path
    , newFolder   = \path -> followable path >> File.newFolder path
    , lsCwd       = atomically (readTVar currentDir) >>= \dir -> followable dir >> File.lsCwd dir
    , upload      = \filedata -> do
                      dir <- atomically (readTVar currentDir)
                      followable dir
                      File.upload dir filedata
    , download    = \clientPath -> do
                      followable (fromClientPath root clientPath)
                      File.download fileSys clientPath
    }
  where
    followable :: AbsPath -> Filehub ()
    followable path = do
      ok <- File.resolvesWithinRoot root path
      unless ok do
        throwIO (FilehubError InvalidPath "path resolves outside the configured root")
