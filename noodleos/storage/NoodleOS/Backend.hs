{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE NamedFieldPuns #-}
-- | The storage backends, and what the app asks of a target through them.
--
-- This is the one list of backends. To add one, write a `Backend` (see
-- NoodleOS.Backend.Types and the ones below) and put it in `backends`: config,
-- Settings, the sidebar, paste and sessions all go through here, so nothing
-- else changes. Home is a target but not a backend: it has no storage.
--
-- Backend plugins (programs noodleOS starts, NoodleOS.Sidecar.Client) add
-- backends at startup: `allBackends plugins`. Their targets all have one
-- Haskell type, so a plugin target's backend comes from its own plugin.
module NoodleOS.Backend
  ( module NoodleOS.Backend.Types
  , backends
  , allBackends
  , lookupBackend
  , withBackend
  , targetRoot
  , targetDisplay
  , targetCapabilities
  , targetUsage
  , targetStorage
  , targetReachable
  , targetChanges
  , targetConfig
  , checkTarget
  , openTarget
  , openTargetAtStartup
  ) where

import NoodleOS.Prelude
import NoodleOS.Storage.Changes (ChangeSource(..))
import UnliftIO.Exception (tryAny)
import Data.ClientPath (AbsPath(..), Root(..))
import Data.DiskUsage (DiskUsage)
import NoodleOS.Backend.File qualified as File
import NoodleOS.Backend.S3 qualified as S3
import NoodleOS.Backend.WebDAV qualified as WebDAV
import NoodleOS.Backend.Sidecar qualified as Sidecar
import NoodleOS.Sidecar.Client (BackendPlugin, Plugin(..), PluginConfig(..))
import NoodleOS.Backend.Types
import NoodleOS.Storage (MonadStorage, Storage)
import Log (MonadLog)
import NoodleOS.Target.Types (AnyTarget(..), Target, TargetHandler(..), handleTarget)
import NoodleOS.Target.Sidecar (Sidecar, Target(..), Config(..))
import NoodleOS.Target.Sidecar qualified as Target
import Text.Toml (TomlTable, TomlError(..))


backends :: [SomeBackend]
backends =
  [ SomeBackend File.backend
  , SomeBackend S3.backend
  , SomeBackend WebDAV.backend
  ]


-- | The built-in backends, then one per backend plugin.
allBackends :: [BackendPlugin] -> [SomeBackend]
allBackends plugins = backends <> [ SomeBackend (Sidecar.backendFor p) | p <- plugins ]


-- | The backend of a [[target]] `type`, among the built-in ones and the plugins'.
lookupBackend :: [BackendPlugin] -> Text -> Maybe SomeBackend
lookupBackend plugins n = find (\(SomeBackend b) -> b.name == n) (allBackends plugins)


-- | Use a target with its backend. Nothing for Home.
withBackend :: AnyTarget -> (forall a. Backend a -> Target a -> r) -> Maybe r
withBackend t k = handleTarget t $
  TargetHandler (\(s :: Target Sidecar) -> k (Sidecar.backendFor s.plugin) s)
  : [ TargetHandler (k b) | SomeBackend b <- backends ]


-- | Every path of the target is under this. Home's is empty.
targetRoot :: AnyTarget -> Root
targetRoot t = fromMaybe (Root (AbsPath "")) (withBackend t \b x -> b.root x)


targetDisplay :: AnyTarget -> Maybe TargetDisplay
targetDisplay t = withBackend t \b x -> b.display x


targetCapabilities :: AnyTarget -> Maybe Capabilities
targetCapabilities t = withBackend t \b _ -> b.capabilities


-- | How full the target is. One that can't say right now (out of reach) has
-- no size: that's not an error to show.
-- (Matched, not b.usage and b.storage: a field polymorphic in m has no HasField.)
targetUsage :: MonadStorage m => AnyTarget -> m (Maybe DiskUsage)
targetUsage t = fromMaybe (pure Nothing) (withBackend t \Backend { usage } x -> either (const Nothing) id <$> tryAny (usage x))


-- | How the target tells what changed in it (Home doesn't: nothing is kept of it).
targetChanges :: MonadStorage m => AnyTarget -> ChangeSource m
targetChanges t = fromMaybe NoSignal (withBackend t \Backend { changes } x -> changes x)


-- | Can the target's files be got at right now? Nothing where there's nothing to ask.
targetReachable :: MonadStorage m => AnyTarget -> m (Maybe Bool)
targetReachable t = fromMaybe (pure Nothing) (withBackend t \Backend { reachable } x -> reachable x)


targetStorage :: MonadStorage m => AnyTarget -> Maybe (Storage m)
targetStorage t = withBackend t \Backend { storage } x -> storage x


-- | What to save to make the target again: its backend's name and its table.
targetConfig :: AnyTarget -> Maybe (Text, TomlTable)
targetConfig t = withBackend t \b x -> (b.name, b.encode x)


-- | Whether a [[target]] table (`type` aside) is one a built-in backend can
-- make. Other types may be backend plugins', known once they've started: Nothing.
checkTarget :: Text -> TomlTable -> Maybe (Either TomlError ())
checkTarget typ tbl = case lookupBackend [] typ of
  Nothing              -> Nothing
  Just (SomeBackend b) -> Just (void (b.decode tbl))


-- | Make a target from its backend's name and its table.
-- | `openTarget`, for the targets in the config when noodleOS starts: a backend
-- plugin's target that won't open yet is kept, not connected, and tried again
-- when it's used (NoodleOS.Target.Sidecar), so a network or a token can't stop noodleOS.
openTargetAtStartup :: (MonadLog m, MonadIO m) => [BackendPlugin] -> Text -> TomlTable -> m (Either Text AnyTarget)
openTargetAtStartup plugins typ tbl = case filter (\p -> p.config.typeName == typ) plugins of
  (p : _) | isNothing (lookupBuiltin typ) -> Right . AnyTarget <$> Target.initializeOrPending SidecarConfig { plugin = p, settings = tbl }
  _ -> openTarget plugins typ tbl
  where lookupBuiltin = lookupBackend []


openTarget :: (MonadLog m, MonadIO m) => [BackendPlugin] -> Text -> TomlTable -> m (Either Text AnyTarget)
openTarget plugins typ tbl = case lookupBackend plugins typ of
  Nothing              -> pure (Left ("unknown target type: " <> typ <> " (not built in, and no [[backend_plugin]] provides it)"))
  -- Matched, not b.initialize: a field polymorphic in m has no HasField.
  Just (SomeBackend Backend { decode, initialize }) -> case decode tbl of
    Left (TomlError e) -> pure (Left e)
    Right cfg          -> Right . AnyTarget <$> initialize cfg
