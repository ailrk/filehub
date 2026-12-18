{-# LANGUAGE NamedFieldPuns #-}
-- | Local folders as targets: `type = "fs"`, `root = "/path"`.
module NoodleOS.Backend.File (backend) where

import NoodleOS.Prelude
import NoodleOS.Storage.Changes (ChangeSource(..))
import Data.ClientPath (AbsPath(..), Root(..))
import Data.File (File(..))
import Data.DiskUsage (getDiskUsage)
import Data.Map.Strict qualified as Map
import NoodleOS.Backend.Types (Backend(..), TargetDisplay(..), Capabilities(..), Field(..))
import NoodleOS.Error (Error'(..), NoodleOSError(..))
import NoodleOS.Storage (MonadStorage, Storage(..))
import NoodleOS.Storage.File qualified as File
import System.FilePath (takeFileName, dropTrailingPathSeparator)
import NoodleOS.Target.File (FileSys, Target(..), Config(..))
import NoodleOS.Target.File qualified as Target
import Text.Toml (TomlValue(..))
import Text.Toml qualified as Toml


backend :: Backend FileSys
backend = Backend
  { name         = "fs"
  , label        = "Filesystem"
  , fields       = [ Field { key = "root", label = "Folder", placeholder = "/path/to/folder", required = True } ]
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
  , reachable    = \_ -> pure Nothing
  -- The folder is watched: told of each change as it happens.
  , changes      = \FileBackend { root = Root (AbsPath p) } -> Pushed (File.watch p)
  , capabilities = Capabilities { symlinks = True, folders = True }
  }


-- | Every operation that follows a path (reads, writes, lists, or asks
-- whether it's a folder, as entering one does) refuses one that resolves
-- outside the root, e.g. through a symlink. Operations on an entry itself
-- (get, delete, rename, move) don't follow it.
storage :: MonadStorage m => Target FileSys -> Storage m
storage FileBackend { root } =
  Storage
    { get         = File.get
    , readStream  = \file mOff mLen -> followable file.path >> File.readStream file mOff mLen
    , ls          = \dir -> followable dir >> File.ls dir
    , isDirectory = \dir -> followable dir >> File.isDirectory dir
    , resolve     = File.resolveInRoot root
    , doesExist   = File.doesExist
    , write       = \file -> followable file.path >> File.write file
    , mv          = File.mv
    , copyLink    = File.copyLink
    , rename      = File.rename
    , delete      = File.delete
    , new         = \path -> followable path >> File.new path
    , newFolder   = \path -> followable path >> File.newFolder path
    , download    = \path -> followable path >> File.download path
    }
  where
    followable :: MonadStorage m => AbsPath -> m ()
    followable path = do
      ok <- File.resolvesWithinRoot root path
      unless ok do
        throwIO (NoodleOSError InvalidPath "path resolves outside the configured root")
