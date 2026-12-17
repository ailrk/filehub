{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE TypeFamilies #-}
-- | A target of a backend plugin (Filehub.Sidecar.Client): one Haskell type
-- for every plugin's targets. The target holds its plugin, the [[target]]
-- table it was made from (passed to the plugin as is), and how the plugin
-- said to show it.
module Target.Sidecar where

import Filehub.Prelude
import Data.Aeson ((.:), (.=), object)
import Data.Aeson.Types (parseEither, withObject)
import Data.UUID (UUID)
import Data.UUID.V5 qualified as UUID
import Filehub.Error (FilehubError(..), Error'(..))
import Filehub.Sidecar.Client (Plugin(..), PluginConfig(..), request, rememberTarget)
import Filehub.Sidecar.Protocol (tomlToJSON)
import Log (logInfo_, MonadLog)
import Target.Types (TargetId(..), Target, IsTarget(..), HasTargetId(..), toText)
import Text.Debug (Debug(..))
import Text.Toml (TomlTable)


data Sidecar


instance IsTarget Sidecar where
  data instance Target Sidecar = SidecarTarget
    { targetId :: TargetId
    , plugin   :: Plugin
    , settings :: TomlTable   -- ^ the [[target]] table, `type` aside: saved as is
    , name     :: Text        -- ^ short, as the plugin said: a folder, an account
    , location :: Text        -- ^ in full
    }

  data instance Config Sidecar = SidecarConfig
    { plugin   :: Plugin
    , settings :: TomlTable
    }


instance Debug (Target Sidecar) where
  debug SidecarTarget { targetId, plugin } = mconcat [ "[<SidecarTarget>, ", debug targetId, ", ", txt_unpack plugin.config.typeName, "]" ]


instance Debug (Config Sidecar) where
  debug SidecarConfig { plugin } = "SidecarConfig " <> txt_unpack plugin.config.typeName


instance HasTargetId (Target Sidecar) where
  getTargetId SidecarTarget { targetId } = targetId


targetNs :: UUID
targetNs = UUID.generateNamed UUID.namespaceDNS (bs_unpack (txt_encode "filehub.target.sidecar"))


-- | Open a target with its plugin. The same plugin type and settings are the
-- same target. The plugin checks the settings; its error is reported as is.
initialize :: (MonadLog m, MonadIO m) => Config Sidecar -> m (Target Sidecar)
initialize SidecarConfig { plugin, settings } = do
  let typ      = plugin.config.typeName
      targetId = TargetId (UUID.generateNamed targetNs (bs_unpack (txt_encode (typ <> "|" <> txt_show settings))))
      config   = tomlToJSON settings
  answer <- liftIO (request plugin "target/open" (object [ "target" .= toText targetId, "config" .= config ]))
  (name, location) <- case parseEither (withObject "target/open result" \o -> (,) <$> o .: "name" <*> o .: "location") answer of
    Left e  -> throwIO (FilehubError TargetError ("the backend plugin answered target/open oddly: " <> e))
    Right x -> pure x
  liftIO (rememberTarget plugin (toText targetId) config)
  logInfo_ [i|[sc7t2q] Initialized: #{targetId} - #{typ} #{location}|]
  pure SidecarTarget { targetId, plugin, settings, name = txt_take 200 name, location = txt_take 500 location }
