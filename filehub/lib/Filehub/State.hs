{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
-- | Settings made in the UI, in the state file (Filehub.Store): the theme
-- and locale, and the targets and plugins added. They're saved whole, at
-- once, after every change, and read back when Filehub starts; the config
-- file's own settings win over them (Filehub.main).
module Filehub.State
  ( Stored(..)
  , defaultStatePath
  , loadSettings
  , saveSettings
  , exportSettings
  , reconcileLogins
  ) where

import Filehub.Prelude
import Data.Aeson (FromJSON(..), ToJSON(..), object, withObject, (.:), (.=))
import Filehub.Config (Config(..), TargetConfig(..), Targets(..))
import Filehub.Config.Toml qualified as Toml
import Filehub.Locale (Locale)
import Filehub.Plugin (StaticPlugin(..), StaticPlugins(..), JsPluginSource(..), decodePlugin, pluginToTable)
import Filehub.Store (Store(..), CollectionName(Settings, TomlPlugins, JsPlugins), allDocs, getDoc)
import Filehub.Store qualified as Store
import Filehub.Theme (Theme)
import Data.Aeson (Value(..))
import Data.Aeson.KeyMap qualified as KeyMap
import Filehub.Auth.Simple (matchesHash)
import Filehub.Auth.Types (PasswordHash(..), SimpleAuthUserDB(..), UserRecord(..), Username(..), authIdFromText, authIdKey)
import Filehub.Store (Collection(..))
import System.Directory (XdgDirectory(..), getXdgDirectory)
import Text.Toml qualified as TomlText


-- | What Settings changed, as Filehub keeps it.
data Stored = Stored
  { theme     :: Maybe Theme
  , locale    :: Maybe Locale
  , targets   :: [(Text, TargetConfig)]   -- ^ by target id
  , plugins   :: [StaticPlugin]
  , jsPlugins :: [JsPluginSource]
  }


-- | $XDG_STATE_HOME/filehub/filehub.db (~/.local/state/filehub/filehub.db).
defaultStatePath :: IO FilePath
defaultStatePath = (<> "/filehub.db") <$> getXdgDirectory XdgState "filehub"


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


-- | Logins kept from before a restart are only good while the config still
-- has their user, with the same password: a user removed, or whose password
-- changed, is logged out everywhere. (So is every OIDC user, once no
-- provider is configured.) The state file remembers a hash of each password
-- to tell.
reconcileLogins :: Store -> [UserRecord] -> SimpleAuthUserDB -> Bool -> IO ()
reconcileLogins store users (SimpleAuthUserDB db) hasOIDC = do
  let logins = store.collection Store.Logins
      active = store.collection Store.ActiveUsers
  before <- logins.list
  let changed = [ name | (name, String h) <- before
                       , maybe True (\u -> not (matchesHash (PasswordHash (txt_encode h)) (txt_encode (txt_pack u.password))))
                                    (find (\u -> txt_pack u.username == name) users) ]
  for_ changed \name -> active.delete (authIdKey (authIdFromText name))
  store.replace [ (Store.Logins, [ (name, String (txt_decode h)) | (Username name, PasswordHash h) <- map_toList db ]) ]
  unless hasOIDC do
    stored <- active.list
    for_ stored \(k, v) -> case v of
      Object o | KeyMap.member "oidc" o -> active.delete k
      _ -> pure ()
