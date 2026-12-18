{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ExistentialQuantification #-}
-- | What a storage backend is to the rest of noodleOS (see NoodleOS.Backend for
-- the registry). One record per backend holds everything specific to it: how
-- it's configured, how it's shown, and its Storage. Nothing outside the
-- backend's own module looks inside its targets.
module NoodleOS.Backend.Types
  ( Backend(..)
  , SomeBackend(..)
  , TargetDisplay(..)
  , Capabilities(..)
  , Field(..)
  ) where

import NoodleOS.Prelude
import Data.ClientPath (Root)
import Data.DiskUsage (DiskUsage)
import Data.Typeable (Typeable)
import NoodleOS.Storage (MonadStorage, Storage)
import NoodleOS.Storage.Changes (ChangeSource)
import Log (MonadLog)
import NoodleOS.Target.Types (IsTarget(..))
import Text.Debug (Debug)
import Text.Toml (TomlTable, TomlError)


data Backend a = Backend
  { name         :: Text   -- ^ its `type` in a [[target]] table: "fs", "s3"
  , label        :: Text   -- ^ for people: "Filesystem"
  , fields       :: [Field]   -- ^ what Settings → Targets asks for; the first is also the CLI flag's value
  , decode       :: TomlTable -> Either TomlError (Config a)   -- ^ a [[target]] table, `type` aside
  , encode       :: Target a -> TomlTable                      -- ^ back to that table (targets added in Settings are saved so)
  , initialize   :: forall m. (MonadLog m, MonadIO m) => Config a -> m (Target a)
  , root         :: Target a -> Root                           -- ^ every path of the target is under it
  , display      :: Target a -> TargetDisplay
  , storage      :: forall m. MonadStorage m => Target a -> Storage m
  , usage        :: forall m. MonadStorage m => Target a -> m (Maybe DiskUsage)   -- ^ how full it is, if that can be known
  -- | Can its files be got at right now? Asked every so often, for the mark
  -- beside the target (NoodleOS.Targets.checkHealth). Nothing: they're on
  -- this machine, there's nothing to ask.
  , reachable    :: forall m. MonadStorage m => Target a -> m (Maybe Bool)
  -- | How it tells what changed in it behind noodleOS's back (NoodleOS.Storage.Changes).
  , changes      :: forall m. MonadStorage m => Target a -> ChangeSource m
  , capabilities :: Capabilities
  }


-- | A backend of any target type, as the registry lists them.
data SomeBackend = forall a. (Typeable a, IsTarget a, Debug (Target a)) => SomeBackend (Backend a)


-- | A setting of a [[target]] table, as Settings asks for it.
data Field = Field
  { key         :: Text   -- ^ its key in the table: "root", "username"
  , label       :: Text
  , placeholder :: Text
  , required    :: Bool
  }


-- | How a target is shown: the sidebar, Settings, History.
data TargetDisplay = TargetDisplay
  { icon     :: Text   -- ^ a boxicons class
  , name     :: Text   -- ^ short: a folder's name, a bucket
  , location :: Text   -- ^ in full: the folder's path, the bucket
  }


-- | What a backend can hold, where that changes what noodleOS offers.
data Capabilities = Capabilities
  { symlinks :: Bool   -- ^ pasting a symlink recreates it (else it's skipped)
  , folders  :: Bool   -- ^ empty folders can be made
  }
