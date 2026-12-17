module Filehub.Config
  ( Config(..)
  , TargetConfig(..)
  , Targets(..)
  , CustomThemeDark(..)
  , CustomThemeLight(..)
  , SimpleAuthUserRecords(..)
  , OidcAuthProviders(..)
  , merge
  )
  where

import Filehub.Prelude
import Filehub.Auth.Types qualified as Auth.OIDC
import Filehub.Auth.Types qualified as Auth.Simple
import Filehub.Locale (Locale (..))
import Filehub.Plugin (StaticPlugins, JsPluginSource)
import Filehub.Sidecar.Client (PluginConfig)
import Filehub.Theme (Theme (..), CustomTheme)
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
  , simpleAuthUserRecords :: SimpleAuthUserRecords
  , oidcAuthProviders     :: OidcAuthProviders
  , plugins               :: StaticPlugins
  , pluginJsFiles         :: [FilePath]
  , jsPlugins             :: [JsPluginSource]   -- ^ added in Settings: only in an export of them
  , backendPlugins        :: [PluginConfig]     -- ^ [[backend_plugin]]: programs Filehub starts (config files only)
  , stateFile             :: Maybe FilePath     -- ^ `state = "…"`: the state file (--state wins over it)
  , trustProxy            :: Maybe Bool         -- ^ `trust_proxy`: Filehub is behind a reverse proxy; believe X-Forwarded-For
  , admins                :: [Text]             -- ^ `admins`: emails that are admins when they sign in through OIDC
  }


-- | New type wrappers for each config.
newtype Targets               = Targets               { unTargets               :: [TargetConfig] }           deriving newtype (Semigroup, Monoid)
newtype SimpleAuthUserRecords = SimpleAuthUserRecords { unSimpleAuthUserRecords :: [Auth.Simple.UserRecord] } deriving newtype (Semigroup, Monoid)
newtype OidcAuthProviders     = OidcAuthProviders     { unOidcAuthProviders     :: [Auth.OIDC.Provider] }     deriving newtype (Semigroup, Monoid)
newtype CustomThemeDark       = CustomThemeDark       { unCustomThemeDark       :: CustomTheme }              deriving (Show)
newtype CustomThemeLight      = CustomThemeLight      { unCustomThemeLight      :: CustomTheme }              deriving (Show)


-- | A [[target]]: its backend (the table's `type`) and the rest of the table,
-- which only that backend reads (see Filehub.Backend).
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
    , simpleAuthUserRecords = a.simpleAuthUserRecords <> b.simpleAuthUserRecords
    , oidcAuthProviders     = a.oidcAuthProviders <> b.oidcAuthProviders
    , plugins               = a.plugins <> b.plugins
    , pluginJsFiles         = a.pluginJsFiles <> b.pluginJsFiles
    , jsPlugins             = a.jsPlugins <> b.jsPlugins
    , backendPlugins        = a.backendPlugins <> b.backendPlugins
    , stateFile             = b.stateFile <|> a.stateFile
    , trustProxy            = b.trustProxy <|> a.trustProxy
    , admins                = a.admins <> b.admins
    }

instance Monoid (Config Maybe) where
  mempty = Config Nothing Nothing Nothing Nothing Nothing Nothing Nothing mempty mempty mempty mempty [] [] [] Nothing Nothing []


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
  let simpleAuthLoginUsers = mconcat [cfg1.simpleAuthUserRecords, cfg2.simpleAuthUserRecords]
  let oidcAuthProviders    = mconcat [cfg1.oidcAuthProviders , cfg2.oidcAuthProviders]
  let plugins              = mconcat [cfg1.plugins, cfg2.plugins]
  let pluginJsFiles        = cfg1.pluginJsFiles <> cfg2.pluginJsFiles
  let jsPlugins            = cfg1.jsPlugins <> cfg2.jsPlugins
  let backendPlugins       = cfg1.backendPlugins <> cfg2.backendPlugins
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
      , simpleAuthUserRecords = simpleAuthLoginUsers
      , oidcAuthProviders     = oidcAuthProviders
      , plugins               = plugins
      , pluginJsFiles         = pluginJsFiles
      , jsPlugins             = jsPlugins
      , backendPlugins        = backendPlugins
      , stateFile             = stateFile
      , trustProxy            = trustProxy
      , admins                = cfg1.admins <> cfg2.admins
      }
