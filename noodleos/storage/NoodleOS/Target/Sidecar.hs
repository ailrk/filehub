{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE LambdaCase #-}
-- | A target of a backend plugin (NoodleOS.Sidecar.Client): one Haskell type
-- for every plugin's targets. The target holds its plugin, the [[target]]
-- table it was made from (passed to the plugin as is), and how the plugin
-- said to show it.
--
-- A target from the config that won't open when noodleOS starts (the network
-- is down, a token expired) is kept, not connected: using it tries again, and
-- shows the plugin's error until it works. noodleOS starts either way.
module NoodleOS.Target.Sidecar where

import NoodleOS.Prelude
import Data.Aeson ((.:), (.=), object)
import Data.Aeson.Types (parseEither, withObject)
import Data.UUID (UUID)
import Data.UUID.V5 qualified as UUID
import NoodleOS.Error (NoodleOSError(..), Error'(..))
import NoodleOS.Sidecar.Client (BackendPlugin, Plugin(..), PluginConfig(..), Manifest(..), request, rememberTarget)
import NoodleOS.Sidecar.Shapes (tomlToJSON)
import Log (logInfo_, logAttention_, MonadLog)
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import NoodleOS.Target.Types (TargetId(..), Target, IsTarget(..), HasTargetId(..), toText)
import Text.Debug (Debug(..))
import Text.Toml (TomlTable)


data Sidecar


instance IsTarget Sidecar where
  data instance Target Sidecar = SidecarTarget
    { targetId :: TargetId
    , plugin   :: BackendPlugin
    , settings :: TomlTable   -- ^ the [[target]] table, `type` aside: saved as is
    , name     :: Text        -- ^ short, as the plugin said: a folder, an account
    , location :: Text        -- ^ in full
    , state    :: TVar Connected
    }

  data instance Config Sidecar = SidecarConfig
    { plugin   :: BackendPlugin
    , settings :: TomlTable
    }


instance Debug (Target Sidecar) where
  debug SidecarTarget { targetId, plugin } = mconcat [ "[<SidecarTarget>, ", debug targetId, ", ", txt_unpack plugin.config.typeName, "]" ]


instance Debug (Config Sidecar) where
  debug SidecarConfig { plugin } = "SidecarConfig " <> txt_unpack plugin.config.typeName


instance HasTargetId (Target Sidecar) where
  getTargetId SidecarTarget { targetId } = targetId


-- | Whether the plugin has the target open; if not, why, and when it was last tried.
-- Or it waits for someone to sign in: trying again won't help until then.
data Connected = Connected | NotConnected Text UTCTime | SignedOut Text


notConnected :: NoodleOSError -> UTCTime -> Connected
notConnected err now = case err of
  NoodleOSError SignInNeeded why -> SignedOut (txt_pack why)
  _                              -> NotConnected (errorText err) now


targetNs :: UUID
targetNs = UUID.generateNamed UUID.namespaceDNS (bs_unpack (txt_encode "noodleos.target.sidecar"))


-- | Open a target with its plugin. The same plugin type and settings are the
-- same target. The plugin checks the settings; its error is reported as is.
initialize :: (MonadLog m, MonadIO m) => Config Sidecar -> m (Target Sidecar)
initialize cfg@SidecarConfig { plugin } = do
  let tid = targetIdOf cfg
      typ = plugin.config.typeName
  (name, location) <- liftIO (openWith plugin tid cfg.settings) >>= either throwIO pure
  logInfo_ [i|[sc7t2q] Initialized: #{tid} - #{typ} #{location}|]
  state <- liftIO (newTVarIO Connected)
  pure SidecarTarget { targetId = tid, plugin, settings = cfg.settings, name, location, state }


-- | `initialize`, but a target that won't open is kept, not connected, and
-- tried again when it's used.
initializeOrPending :: (MonadLog m, MonadIO m) => Config Sidecar -> m (Target Sidecar)
initializeOrPending cfg@SidecarConfig { plugin } = do
  let tid = targetIdOf cfg
      typ = plugin.config.typeName
  liftIO (openWith plugin tid cfg.settings) >>= \case
    Right (name, location) -> do
      logInfo_ [i|[sc7t2q] Initialized: #{tid} - #{typ} #{location}|]
      state <- liftIO (newTVarIO Connected)
      pure SidecarTarget { targetId = tid, plugin, settings = cfg.settings, name, location, state }
    Left err -> do
      let why = errorText err
      case err of
        NoodleOSError SignInNeeded _ -> logInfo_ [i|[sc7t4s] Signed out: #{tid} - #{typ}: #{why} (an admin signs in by opening it)|]
        _ -> logAttention_ [i|[sc7t3r] Not connected: #{tid} - #{typ}: #{why} (trying again when it's used)|]
      now <- liftIO getCurrentTime
      state <- liftIO (newTVarIO (notConnected err now))
      pure SidecarTarget { targetId = tid, plugin, settings = cfg.settings
                         , name = plugin.manifest.label, location = "not connected: " <> txt_take 300 why, state }


-- | Before using a target: open it, if it isn't. Tried at most every few
-- seconds; meanwhile, the last error.
ensureOpen :: Target Sidecar -> IO ()
ensureOpen t = readTVarIO t.state >>= \case
  Connected -> pure ()
  NotConnected why tried -> do
    now <- getCurrentTime
    if diffUTCTime now tried < 5
      then throwIO (NoodleOSError TargetError (txt_unpack why))
      else openWith t.plugin t.targetId t.settings >>= \case
        Right _ -> atomically (writeTVar t.state Connected)
        Left err -> do
          atomically (writeTVar t.state (notConnected err now))
          throwIO err
  SignedOut why -> throwIO (NoodleOSError SignInNeeded (txt_unpack why))


isConnected :: Target Sidecar -> IO Bool
isConnected t = readTVarIO t.state <&> \case
  Connected -> True
  _         -> False


targetIdOf :: Config Sidecar -> TargetId
targetIdOf SidecarConfig { plugin, settings } =
  TargetId (UUID.generateNamed targetNs (bs_unpack (txt_encode (plugin.config.typeName <> "|" <> txt_show settings))))


-- | Ask the plugin to open it: its name and location, or its error.
openWith :: BackendPlugin -> TargetId -> TomlTable -> IO (Either NoodleOSError (Text, Text))
openWith plugin tid settings = try do
  -- With what signing in to it made, if someone has (NoodleOS.Server.TargetSignIn).
  credential <- map_lookup (toText tid) <$> readTVarIO plugin.credentials
  let params = object ([ "target" .= toText tid, "config" .= tomlToJSON settings ] <> [ "credential" .= c | Just c <- [credential] ])
  answer <- request plugin "target/open" params
  (name, location) <- case parseEither (withObject "target/open result" \o -> (,) <$> o .: "name" <*> o .: "location") answer of
    Left e  -> throwIO (NoodleOSError TargetError ("the backend plugin answered target/open oddly: " <> e))
    Right x -> pure x
  rememberTarget plugin (toText tid) params
  pure (txt_take 200 name, txt_take 500 location)


errorText :: NoodleOSError -> Text
errorText (NoodleOSError _ msg) = txt_pack msg
