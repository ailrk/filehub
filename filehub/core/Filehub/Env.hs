-- |
-- Maintainer  :  jimmy@ailrk.com
-- Copyright   :  (c) 2025-present Jinyang yao
--
-- This module defines the top level `Env` record that holds all the application
-- configuration and states. `Env` is accessed through the top level Reader effect.
-- Every new piece of configuration or state that needs to be accessed by the
-- `Filehub` effect should be added here.
module Filehub.Env
  ( Env(..)
  , hasNoLogin
  , allPluginJsFiles
  )
  where

import Filehub.Store (Store)
import Filehub.Access.Types (Users)
import Filehub.Prelude
import Filehub.ActiveUser qualified as ActiveUser
import Filehub.ActiveUser (HasActiveUsers(..))
import Filehub.Auth.Types (AuthId, OIDCAuthProviders(..), authIdKey)
import Filehub.Locale (Locale)
import Data.Aeson (Value)
import Filehub.Session.Types qualified as Session
import Filehub.SharedLink (SharedLinkPool)
import Filehub.Theme (Theme, CustomTheme)
import Log (Logger, LogLevel)
import Filehub.Sidecar.Client (Plugin)
import Network.HTTP.Client qualified as HTTP
import Target.Types (AnyTarget, TargetId)
import Control.Handle.Cache (Cache)
import Control.Handle.LockManager (LockManager)
import Filehub.History (History, HasHistory(..))
import Filehub.Plugin (StaticPlugin, PluginJsFile, JsPluginSource, addedJsFile)
import Filehub.RateLimit (RateLimiters)


data Env = Env
  { -- The port number the filehub listens on.
    port              :: !Int
    -- Default theme for new sessions (mutable so settings UI can change it live).
  , theme             :: TVar Theme
    -- The session pool that maps from `SessionId` to `session`
  , sessionPool       :: Session.Pool
    -- Session duration setting. An idle session will expire after the duration.
  , sessionDuration   :: NominalDiffTime
    -- List of targets. `Target` is existential, it hides different target backends.
  , targets           :: TVar [(TargetId, AnyTarget)]
    -- Top level readonly setting.
  , readOnly          :: Bool
    -- Behind a reverse proxy: clients' addresses come from X-Forwarded-For.
  , trustProxy        :: Bool
    -- Top level logging facility.
  , logger            :: Logger
    -- Log level configuaration.
  , logLevel          :: LogLevel
    -- Turn on/off the HTTP logging.
  , enableWAILog      :: Bool
    -- Default locale for new sessions (mutable so settings UI can change it live).
  , locale            :: TVar Locale
    -- Everyone who can log in, with their grants (Filehub.Access): kept in the
    -- state file. The first admin is made in the browser with the setup
    -- secret (Filehub.Users); everyone else by an admin.
  , users             :: TVar Users
    -- Does Filehub ask who you are? Not without a setup secret, users or
    -- OIDC: then anyone who reaches it may do everything. Decided at startup.
  , loginRequired     :: Bool
    -- What proves someone may make the first admin (`setup_secret`).
  , setupSecret       :: Maybe Text
    -- Started with --recover: the setup secret makes one more admin.
  , recovering        :: TVar Bool
    -- OIDC configurations for OIDC loging mechanism
  , oidcAuthProviders :: OIDCAuthProviders
    -- Pool of all shared links
  , sharedLinkPool    :: SharedLinkPool
    -- Map from `AuthId` to `ActiveUser`. The definition of an active user depends on
    -- its login method. An active user can have multiple sessions.
  , activeUsers       :: ActiveUser.Pool
    -- top level http-tls manager
  , httpManager       :: HTTP.Manager
    -- Global cache
  , cache             :: Cache IO
    -- Global lock registry
  , lockManager       :: LockManager IO
    -- dark custom theme
  , customThemeDark   :: Maybe CustomTheme
    -- light custom theme
  , customThemeLight  :: Maybe CustomTheme
    -- global operation history (capped at 500 entries)
  , history           :: History
    -- Plugins from the static config (immutable after startup).
  , basePlugins       :: [StaticPlugin]
    -- Every plugin: the config's and those added in Settings; updated without restart.
  , plugins           :: TVar [StaticPlugin]
    -- The plugins added in Settings (kept in the state file).
  , addedPlugins    :: TVar [StaticPlugin]
    -- JavaScript plugins added in Settings (kept in the state file).
  , addedJsPlugins    :: TVar [JsPluginSource]
    -- Backend plugins Filehub started ([[backend_plugin]]): more target types.
  , backendPlugins    :: [Plugin]
    -- The targets added in Settings (also in `targets`; kept in the state file).
  , addedTargets    :: TVar [AnyTarget]
    -- TargetIds present at startup (from file/CLI config); cannot be removed via UI.
  , staticTargetIds   :: Set TargetId
    -- The state file (Filehub.Store): sessions, share links, history, settings.
  , store             :: Store
    -- Save what Settings changed (theme, locale, added targets and plugins) to the store.
  , saveSettings      :: IO ()
    -- What Settings changed, as a config file to download.
  , exportSettings    :: IO Text
    -- Per-use-case rate limiters (sliding window, keyed by client IP).
  , rateLimiters      :: RateLimiters
    -- JS plugin files, read at startup.
  , pluginJsFiles     :: [PluginJsFile]
    -- Workspace state store: latest (serverVersion, WorkspaceState JSON) per AuthId.
    -- Used by PUT /workspace/state to relay state across a user's sessions.
  , workspaceStates   :: TVar (Map AuthId (Int, Value))
    -- Who is on which shared desktop (Filehub.Desktop): everyone on one has
    -- its workspace document, not their own. Kept in the state file.
  , desktops          :: TVar (Map AuthId Text)
    -- Who's in each workspace document right now, by tab: when last heard
    -- from, and where they are (Filehub.Server.Presence). In memory only.
  , presence          :: TVar (Map AuthId (Map Text (UTCTime, Value)))
  }


-- | Check if there is login information provided when the program starts.
-- | Every JS plugin pages load: the plugin_js files, then those added in Settings.
allPluginJsFiles :: MonadIO m => Env -> m [PluginJsFile]
allPluginJsFiles env = (env.pluginJsFiles <>) . map addedJsFile <$> readTVarIO env.addedJsPlugins


hasNoLogin :: Env -> Bool
hasNoLogin env = not env.loginRequired


instance HasHistory Env where
  getHistoryHandle env = env.history
  historyUser env sessionId = do
    sessions <- readTVarIO env.sessionPool.pool
    pure (authIdKey <$> (map_lookup sessionId sessions >>= (.authId)))


instance HasActiveUsers Env where
  getActiveUsersPool env = env.activeUsers
