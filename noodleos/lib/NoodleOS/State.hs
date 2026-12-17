{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
-- | Settings made in the UI, in the state file (NoodleOS.Store): the theme
-- and locale, and the targets and plugins added. They're saved whole, at
-- once, after every change, and read back when noodleOS starts; the config
-- file's own settings win over them (NoodleOS.main).
module NoodleOS.State
  ( Stored(..)
  , defaultStatePath
  , loadSettings
  , saveSettings
  , exportSettings
  , forgetOidcLogins
  ) where

import NoodleOS.Prelude
import Data.Aeson (FromJSON(..), ToJSON(..), object, withObject, (.:), (.=))
import NoodleOS.Config (Config(..), TargetConfig(..), Targets(..))
import NoodleOS.Config.Toml qualified as Toml
import NoodleOS.Locale (Locale)
import NoodleOS.Plugin (StaticPlugin(..), StaticPlugins(..), JsPluginSource(..), decodePlugin, pluginToTable)
import NoodleOS.Store (Store(..), CollectionName(Settings, TomlPlugins, JsPlugins), allDocs, getDoc)
import NoodleOS.Store qualified as Store
import NoodleOS.Theme (Theme)
import Data.Aeson (Value(..))
import Data.Aeson.KeyMap qualified as KeyMap
import NoodleOS.Store (Collection(..))
import System.Directory (XdgDirectory(..), getXdgDirectory)
import Text.Toml qualified as TomlText


-- | What Settings changed, as noodleOS keeps it.
data Stored = Stored
  { theme     :: Maybe Theme
  , locale    :: Maybe Locale
  , targets   :: [(Text, TargetConfig)]   -- ^ by target id
  , plugins   :: [StaticPlugin]
  , jsPlugins :: [JsPluginSource]
  }


-- | $XDG_STATE_HOME/noodleos/noodleos.db (~/.local/state/noodleos/noodleos.db).
defaultStatePath :: IO FilePath
defaultStatePath = (<> "/noodleos.db") <$> getXdgDirectory XdgState "noodleos"


loadSettings :: (Text -> IO ()) -> Store -> IO Stored
loadSettings warn store = do
  let settings = store.collection Settings
  theme  <- getDoc warn settings "theme"  <&> (>>= either (const Nothing) Just . Toml.parseTheme)
  locale <- getDoc warn settings "locale" <&> (>>= either (const Nothing) Just . Toml.parseLocale)
  targets   <- map (\(k, StoredTarget t) -> (k, t)) <$> allDocs warn (store.collection Store.Targets)
  plugins   <- map (\(_, StoredPlugin p) -> p) <$> allDocs warn (store.collection TomlPlugins)
  jsPlugins <- map (\(name, StoredJs source) -> JsPluginSource { name, source }) <$> allDocs warn (store.collection JsPlugins)
  pure Stored { theme, locale, targets, plugins, jsPlugins }


-- | Replace what's stored with this, all at once.
saveSettings :: Store -> Stored -> IO ()
saveSettings store s = store.replace
  [ (Settings, [ ("theme", toJSON (Toml.encodeTheme t)) | Just t <- [s.theme] ]
            <> [ ("locale", toJSON (Toml.encodeLocale l)) | Just l <- [s.locale] ])
  , (Store.Targets, [ (tid, toJSON (StoredTarget t)) | (tid, t) <- s.targets ])
  , (TomlPlugins, [ (p.name, toJSON (StoredPlugin p)) | p <- s.plugins ])
  , (JsPlugins, [ (p.name, toJSON (StoredJs p.source)) | p <- s.jsPlugins ])
  ]


-- | The settings made in the UI as a config file, to download.
exportSettings :: Stored -> Text
exportSettings s = Toml.serializeConfig (mempty :: Config Maybe)
  { theme     = s.theme
  , locale    = s.locale
  , targets   = Targets (map snd s.targets)
  , plugins   = StaticPlugins s.plugins
  , jsPlugins = s.jsPlugins
  }


-- Targets and TOML plugins are kept as the TOML they'd be in a config file:
-- whatever a backend or plugin reads from its table survives as is.

newtype StoredTarget = StoredTarget TargetConfig

instance ToJSON StoredTarget where
  toJSON (StoredTarget t) = object [ "type" .= t.backend, "toml" .= TomlText.encode t.settings ]

instance FromJSON StoredTarget where
  parseJSON = withObject "target" \o -> do
    backend <- o .: "type"
    toml <- o .: "toml"
    settings <- either (fail . show) pure (TomlText.parse toml)
    pure (StoredTarget TargetConfig { backend, settings })


newtype StoredPlugin = StoredPlugin StaticPlugin

instance ToJSON StoredPlugin where
  toJSON (StoredPlugin p) = object [ "toml" .= TomlText.encode (pluginToTable p) ]

instance FromJSON StoredPlugin where
  parseJSON = withObject "plugin" \o -> do
    toml <- o .: "toml"
    either (fail . show) (pure . StoredPlugin) (TomlText.parse toml >>= decodePlugin)


newtype StoredJs = StoredJs Text

instance ToJSON StoredJs where
  toJSON (StoredJs source) = object [ "source" .= source ]

instance FromJSON StoredJs where
  parseJSON = withObject "js plugin" \o -> StoredJs <$> o .: "source"


-- | Once no OIDC provider is configured, no one is logged in through one:
-- logins kept from before the restart are dropped.
forgetOidcLogins :: Store -> Bool -> IO ()
forgetOidcLogins store hasOIDC = do
  let active = store.collection Store.ActiveUsers
  unless hasOIDC do
    stored <- active.list
    for_ stored \(k, v) -> case v of
      Object o | KeyMap.member "oidc" o -> active.delete k
      _ -> pure ()
