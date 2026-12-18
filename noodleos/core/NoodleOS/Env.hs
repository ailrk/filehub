-- |
-- Maintainer  :  jimmy@ailrk.com
-- Copyright   :  (c) 2025-present Jinyang yao
--
-- This module defines the top level `Env` record that holds all the application
-- configuration and states. `Env` is accessed through the top level Reader effect.
-- Every new piece of configuration or state that needs to be accessed by the
-- `noodleOS` effect should be added here.
module NoodleOS.Env
  ( Env(..)
  , hasNoLogin
  , allPluginJsFiles
  )
  where

import NoodleOS.Store (Store)
import NoodleOS.Access.Types (Users)
import NoodleOS.Avatar.Types (Avatar)
import NoodleOS.Room.Types (Room)
import NoodleOS.Users.State (UserEvents)
import NoodleOS.Prelude
import NoodleOS.ActiveUser qualified as ActiveUser
import NoodleOS.ActiveUser (HasActiveUsers(..))
import NoodleOS.Auth.Types (AuthId, OIDCAuthProviders(..), authIdKey)
import NoodleOS.Locale (Locale)
import Data.Aeson (Value)
import NoodleOS.Session.Types qualified as Session
import NoodleOS.SharedLink (SharedLinkPool)
import NoodleOS.Theme (Theme, CustomTheme)
import Log (Logger, LogLevel)
import NoodleOS.Auth.Plugin (AuthPlugin)
import NoodleOS.Sidecar.Client (BackendPlugin)
import Network.HTTP.Client qualified as HTTP
import NoodleOS.Target.Types (AnyTarget, TargetId)
import Control.Handle.Cache (Cache)
import Control.Handle.LockManager (LockManager)
import NoodleOS.History (History, HasHistory(..))
import NoodleOS.Plugin (PluginJsFile, JsPluginSource, addedJsFile)
import NoodleOS.Sidecar.Log (PluginLog)
import NoodleOS.RateLimit (RateLimiters)
import NoodleOS.FileIndex (FileIndex)


data Env = Env
  { -- The port number the noodleos listens on.
    port              :: !Int
    -- Light or dark, for a browser that hasn't chosen (js/theme.ts keeps its choice).
  , theme             :: Theme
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
    -- Everyone who can log in, with their grants (NoodleOS.Access): kept in the
    -- state file. The first admin is made in the browser with the setup
    -- secret (NoodleOS.Users); everyone else by an admin.
  , users             :: TVar Users
    -- Does noodleOS ask who you are? Not without a setup secret, users or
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
    -- JavaScript plugins added in Settings (kept in the state file).
  , addedJsPlugins    :: TVar [JsPluginSource]
    -- What the backend and auth plugins said, and what became of them (Settings → Debug).
  , pluginLog         :: PluginLog
    -- Backend plugins noodleOS started ([[backend_plugin]]): more target types.
  , backendPlugins    :: [BackendPlugin]
    -- Programs that check passwords for the users made through them (NoodleOS.Auth.Method).
  , authPlugins       :: [AuthPlugin]
    -- The targets added in Settings (also in `targets`; kept in the state file).
  , addedTargets    :: TVar [AnyTarget]
    -- TargetIds present at startup (from file/CLI config); cannot be removed via UI.
  , staticTargetIds   :: Set TargetId
    -- The state file (NoodleOS.Store): sessions, share links, history, settings.
  , store             :: Store
    -- Save what Settings changed (the default language, added targets and plugins) to the store.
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
    -- The rooms to share (NoodleOS.Room), and who is in which now: they have
    -- its workspace document, not their own. Kept in the state file.
  , rooms             :: TVar (Map Text Room)
  , roomOccupants     :: TVar (Map AuthId Text)
    -- The pictures users uploaded of themselves (NoodleOS.Avatar). Kept in the state file.
  , avatars           :: TVar (Map AuthId Avatar)
    -- What follows when an account is removed, or its password changed
    -- (NoodleOS.Setup.userEvents: their sessions end, they leave their rooms).
  , userEvents        :: UserEvents
    -- Who's in each workspace document right now, by tab: when last heard
    -- from, who it is, and where they are (NoodleOS.Server.Presence). In memory only.
  , presence          :: TVar (Map AuthId (Map Text (UTCTime, AuthId, Value)))
    -- Whether each remote target's files could be got at when last asked
    -- (NoodleOS.Targets.checkHealth). Targets on this machine aren't here. In memory only.
  , targetHealth      :: TVar (Map TargetId Bool)
    -- Every file's name, for searching everywhere: a copy, filled by walking the targets.
  , fileIndex         :: FileIndex
    -- Each target being followed for changes (NoodleOS.Freshness): cancelled when the target goes.
  , followers         :: TVar (Map TargetId (Async ()))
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
