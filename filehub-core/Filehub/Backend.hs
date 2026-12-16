{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NamedFieldPuns #-}
-- | The storage backends, and what the app asks of a target through them.
--
-- This is the one list of backends. To add one, write a `Backend` (see
-- Filehub.Backend.Types and the two below) and put it in `backends`: config,
-- Settings, the sidebar, paste and sessions all go through here, so nothing
-- else changes. Home is a target but not a backend: it has no storage.
module Filehub.Backend
  ( module Filehub.Backend.Types
  , backends
  , lookupBackend
  , withBackend
  , targetRoot
  , targetDisplay
  , targetCapabilities
  , targetUsage
  , targetStorage
  , targetConfig
  , checkTarget
  , openTarget
  ) where

import Filehub.Prelude
import Data.ClientPath (AbsPath(..), Root(..))
import Data.DiskUsage (DiskUsage)
import Filehub.Backend.File qualified as File
import Filehub.Backend.S3 qualified as S3
import Filehub.Backend.Types
import Filehub.Monad (Filehub)
import Filehub.Storage (Storage)
import Log (MonadLog)
import Target.Types (AnyTarget(..), Target, TargetHandler(..), handleTarget)
import Text.Toml (TomlTable, TomlError(..))


backends :: [SomeBackend]
backends =
  [ SomeBackend File.backend
  , SomeBackend S3.backend
  ]


lookupBackend :: Text -> Maybe SomeBackend
lookupBackend n = find (\(SomeBackend b) -> b.name == n) backends


-- | Use a target with its backend. Nothing for Home.
withBackend :: AnyTarget -> (forall a. Backend a -> Target a -> r) -> Maybe r
withBackend t k = handleTarget t [ TargetHandler (k b) | SomeBackend b <- backends ]


-- | Every path of the target is under this. Home's is empty.
targetRoot :: AnyTarget -> Root
targetRoot t = fromMaybe (Root (AbsPath "")) (withBackend t \b x -> b.root x)


targetDisplay :: AnyTarget -> Maybe TargetDisplay
targetDisplay t = withBackend t \b x -> b.display x


targetCapabilities :: AnyTarget -> Maybe Capabilities
targetCapabilities t = withBackend t \b _ -> b.capabilities


targetUsage :: AnyTarget -> Filehub (Maybe DiskUsage)
targetUsage t = fromMaybe (pure Nothing) (withBackend t \b x -> b.usage x)


-- | The target's storage, given the session's current folder.
targetStorage :: AnyTarget -> TVar AbsPath -> Maybe (Storage Filehub)
targetStorage t currentDir = withBackend t \b x -> b.storage x currentDir


-- | What to save to make the target again: its backend's name and its table.
targetConfig :: AnyTarget -> Maybe (Text, TomlTable)
targetConfig t = withBackend t \b x -> (b.name, b.encode x)


-- | Whether a [[target]] table (`type` aside) is one a backend can make.
checkTarget :: Text -> TomlTable -> Either TomlError ()
checkTarget typ tbl = case lookupBackend typ of
  Nothing                -> Left (TomlError ("unknown target type: " <> typ))
  Just (SomeBackend b)   -> void (b.decode tbl)


-- | Make a target from its backend's name and its table.
openTarget :: (MonadLog m, MonadIO m) => Text -> TomlTable -> m (Either Text AnyTarget)
openTarget typ tbl = case lookupBackend typ of
  Nothing              -> pure (Left ("unknown target type: " <> typ))
  -- Matched, not b.initialize: a field polymorphic in m has no HasField.
  Just (SomeBackend Backend { decode, initialize }) -> case decode tbl of
    Left (TomlError e) -> pure (Left e)
    Right cfg          -> Right . AnyTarget <$> initialize cfg
