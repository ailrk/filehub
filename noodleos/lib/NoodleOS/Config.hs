module NoodleOS.Config
  ( Config(..)
  , TargetConfig(..)
  , Targets(..)
  , CustomThemeDark(..)
  , CustomThemeLight(..)
  , OidcAuthProviders(..)
  , merge
  )
  where

import NoodleOS.Prelude
import NoodleOS.Auth.Types qualified as Auth.OIDC
import NoodleOS.Locale (Locale (..))
import NoodleOS.Plugin (StaticPlugins, JsPluginSource)
import NoodleOS.Sidecar.Client (PluginConfig)
import NoodleOS.Theme (Theme (..), CustomTheme)
import Text.Toml (TomlTable)
import Log (LogLevel (..))


data Config f = Config
  { port                  :: f Int
  , theme                 :: f Theme
  , verbosity             :: f LogLevel
  , readOnly              :: f Bool
  , locale                :: f Locale
  , customThemeDark       :: f (Maybe CustomThemeDark)
  , customThemeLight      :: f (Maybe CustomThemeLight)
  , targets               :: Targets
  , oidcAuthProviders     :: OidcAuthProviders
  , plugins               :: StaticPlugins
  , pluginJsFiles         :: [FilePath]
  , jsPlugins             :: [JsPluginSource]   -- ^ added in Settings: only in an export of them
  , backendPlugins        :: [PluginConfig]     -- ^ [[backend_plugin]]: programs noodleOS starts (config files only)
  , authPlugins           :: [PluginConfig]     -- ^ [[auth_plugin]]: programs that check passwords (config files only)
  , stateFile             :: Maybe FilePath     -- ^ `state = "…"`: the state file (--state wins over it)
  , trustProxy            :: Maybe Bool         -- ^ `trust_proxy`: noodleOS is behind a reverse proxy; believe X-Forwarded-For
  , setupSecret           :: Maybe Text         -- ^ `setup_secret`: makes the first admin, in the browser (or NOODLEOS_SETUP_SECRET)
  }


-- | New type wrappers for each config.
newtype Targets               = Targets               { unTargets               :: [TargetConfig] }           deriving newtype (Semigroup, Monoid)
newtype OidcAuthProviders     = OidcAuthProviders     { unOidcAuthProviders     :: [Auth.OIDC.Provider] }     deriving newtype (Semigroup, Monoid)
newtype CustomThemeDark       = CustomThemeDark       { unCustomThemeDark       :: CustomTheme }              deriving (Show)
newtype CustomThemeLight      = CustomThemeLight      { unCustomThemeLight      :: CustomTheme }              deriving (Show)


-- | A [[target]]: its backend (the table's `type`) and the rest of the table,
-- which only that backend reads (see NoodleOS.Backend).
data TargetConfig = TargetConfig
  { backend  :: Text
  , settings :: TomlTable
  }
  deriving (Show, Eq)


-- | Later config wins for scalar fields; list fields concatenate.
instance Semigroup (Config Maybe) where
  a <> b = Config
    { port                  = b.port <|> a.port
    , theme                 = b.theme <|> a.theme
    , verbosity             = b.verbosity <|> a.verbosity
    , readOnly              = b.readOnly <|> a.readOnly
    , locale                = b.locale <|> a.locale
    , customThemeDark       = b.customThemeDark <|> a.customThemeDark
    , customThemeLight      = b.customThemeLight <|> a.customThemeLight
    , targets               = a.targets <> b.targets
    , oidcAuthProviders     = a.oidcAuthProviders <> b.oidcAuthProviders
    , plugins               = a.plugins <> b.plugins
    , pluginJsFiles         = a.pluginJsFiles <> b.pluginJsFiles
    , jsPlugins             = a.jsPlugins <> b.jsPlugins
    , backendPlugins        = a.backendPlugins <> b.backendPlugins
    , authPlugins           = a.authPlugins <> b.authPlugins
    , stateFile             = b.stateFile <|> a.stateFile
    , trustProxy            = b.trustProxy <|> a.trustProxy
    , setupSecret           = b.setupSecret <|> a.setupSecret
    }

instance Monoid (Config Maybe) where
  mempty = Config Nothing Nothing Nothing Nothing Nothing Nothing Nothing mempty mempty mempty [] [] [] [] Nothing Nothing Nothing


-- | The second config overrides the first one.
merge :: Config Maybe -> Config Maybe -> Either String (Config Identity)
merge cfg1 cfg2 = do
  port             <- maybe (Left "port is missing") Right (cfg2.port <|> cfg1.port)
  theme            <- maybe (Right Dark)             Right (cfg2.theme <|> cfg1.theme)
  verbosity        <- maybe (Right LogInfo)          Right (cfg2.verbosity <|> cfg1.verbosity)
  readOnly         <- maybe (Right False)            Right (cfg2.readOnly <|> cfg1.readOnly)
  locale           <- maybe (Right EN)               Right (cfg2.locale <|> cfg1.locale)
  let customThemeDark      = (join cfg2.customThemeDark <|> join cfg1.customThemeDark)
  let customThemeLight     = (join cfg2.customThemeLight <|> join cfg1.customThemeLight)
  let targets              = mconcat [cfg1.targets, cfg2.targets]
  let oidcAuthProviders    = mconcat [cfg1.oidcAuthProviders , cfg2.oidcAuthProviders]
  let plugins              = mconcat [cfg1.plugins, cfg2.plugins]
  let pluginJsFiles        = cfg1.pluginJsFiles <> cfg2.pluginJsFiles
  let jsPlugins            = cfg1.jsPlugins <> cfg2.jsPlugins
  let backendPlugins       = cfg1.backendPlugins <> cfg2.backendPlugins
      authPlugins          = cfg1.authPlugins <> cfg2.authPlugins
  let stateFile            = cfg2.stateFile <|> cfg1.stateFile
  let trustProxy           = cfg2.trustProxy <|> cfg1.trustProxy
  pure
    Config
      { port                  = Identity port
      , theme                 = Identity theme
      , verbosity             = Identity verbosity
      , readOnly              = Identity readOnly
      , locale                = Identity locale
      , customThemeDark       = Identity customThemeDark
      , customThemeLight      = Identity customThemeLight
      , targets               = targets
      , oidcAuthProviders     = oidcAuthProviders
      , plugins               = plugins
      , pluginJsFiles         = pluginJsFiles
      , jsPlugins             = jsPlugins
      , backendPlugins        = backendPlugins
      , authPlugins           = authPlugins
      , stateFile             = stateFile
      , trustProxy            = trustProxy
      , setupSecret           = cfg2.setupSecret <|> cfg1.setupSecret
      }
