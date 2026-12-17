module Util.Env where

import Filehub.Prelude
import Data.Time (secondsToNominalDiffTime)
import Cache.InMemory qualified
import Control.Handle.Cache qualified as Cache
import Control.Handle.LockManager qualified as LockManager
import Data.ClientPath (Root(..), AbsPath(..))
import Data.Maybe (fromJust)
import Data.UUID qualified as UUID
import Filehub.ActiveUser qualified as ActiveUser
import Filehub.Access.Types (User(..))
import Filehub.Auth.Types (OIDCAuthProviders(..))
import Filehub.Users qualified as Users
import Filehub.Env (Env(..))
import Filehub.History qualified as History
import Filehub.Locale (Locale(..))
import Filehub.RateLimit qualified as RateLimit
import Filehub.Session qualified as Session
import Filehub.SharedLink qualified as SharedLink
import Filehub.Theme (Theme(..))
import Filehub.Store.SQLite qualified as Store.SQLite
import Filehub.Store (Store(..), CollectionName(..))
import LockManager.Local qualified
import Log (mkLogger, LogMessage(..), Logger, LogLevel (..))
import Network.HTTP.Client.TLS (newTlsManager)
import Target.File (Target(..))
import Target.Types (TargetId(..), AnyTarget(..))


defaultEnv :: IO Env
defaultEnv = do
  store          <- Store.SQLite.open ":memory:"
  sessionPool    <- Session.newPool (store.collection Sessions)
  activeUserPool <- ActiveUser.new (store.collection ActiveUsers)
  logger         <- nullLogger
  httpManager    <- newTlsManager
  cache          <- Cache.makeInMemoryCache <$> Cache.InMemory.new 1000
  lockManager    <- LockManager.makeLocalLockManager <$> LockManager.Local.new
  targets        <- newTVarIO [ ( tid
                                , AnyTarget FileBackend
                                  { targetId   = tid
                                  , targetName = Nothing
                                  , root       = Root (AbsPath root)
                                  }
                                )
                              ]
  sharedLinkPool <- SharedLink.newShareLinkPool (\_ -> pure ()) (store.collection SharedLinks)
  rateLimiters   <- RateLimit.newRateLimiters
  history        <- History.newHistory store.history
  themeVar       <- newTVarIO Dark
  localeVar      <- newTVarIO EN
  pluginsVar     <- newTVarIO []
  addedPluginsVar  <- newTVarIO []
  addedJsVar     <- newTVarIO []
  addedTargetsVar  <- newTVarIO []
  wsStatesVar    <- newTVarIO mempty
  presenceVar    <- newTVarIO mempty
  recoveringVar  <- newTVarIO False
  desktopsVar    <- newTVarIO mempty
  usersVar       <- newTVarIO mempty
  let env =
        Env
          { port              = 0
          , theme             = themeVar
          , sessionPool       = sessionPool
          , sessionDuration   = secondsToNominalDiffTime (60 * 60)
          , sharedLinkPool    = sharedLinkPool
          , targets           = targets
          , readOnly          = False
          , users             = usersVar
          , loginRequired     = False
          , setupSecret       = Nothing
          , recovering        = recoveringVar
          , trustProxy        = False
          , locale            = localeVar
          , logger            = logger
          , logLevel          = LogTrace
          , enableWAILog      = False
          , customThemeDark   = Nothing
          , customThemeLight  = Nothing
          , oidcAuthProviders = OIDCAuthProviders mempty
          , httpManager       = httpManager
          , cache             = cache
          , lockManager       = lockManager
          , activeUsers       = activeUserPool
          , history           = history
          , basePlugins       = []
          , plugins           = pluginsVar
          , addedPlugins    = addedPluginsVar
          , addedJsPlugins    = addedJsVar
          , backendPlugins    = []
          , addedTargets    = addedTargetsVar
          , staticTargetIds   = set_singleton tid
          , store             = store
          , saveSettings      = pure ()
          , exportSettings    = pure ""
          , rateLimiters      = rateLimiters
          , pluginJsFiles     = []
          , workspaceStates   = wsStatesVar
          , presence          = presenceVar
          , desktops          = desktopsVar
          }
  pure env


nullLogger :: IO Logger
nullLogger = mkLogger "" $ \msg -> do
  putStrLn (txt_unpack $ "    " <> msg.lmMessage)
  pure ()


root :: FilePath
root = "/tmp/filehub-test/"


tid :: TargetId
tid = TargetId $ fromJust . UUID.fromString $ "11111111-35ad-49bb-b118-8e8fc24abf80"


-- | The Env asking for logins, with these admins (name and password) already made.
withAdmins :: [(Text, Text)] -> Env -> IO Env
withAdmins admins env = do
  made <- for admins \(name, password) -> do
    hash <- Users.hashPassword password
    pure (Users.passwordUserId name, User { name = name, email = Nothing, provider = Nothing, password = Just hash, admin = True, grants = [] })
  atomically (writeTVar env.users (map_fromList made))
  pure env { loginRequired = True, setupSecret = Just "test-setup-secret" }
