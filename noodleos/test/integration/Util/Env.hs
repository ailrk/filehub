module Util.Env where

import NoodleOS.Prelude
import Data.Time (secondsToNominalDiffTime)
import Cache.InMemory qualified
import Control.Handle.Cache qualified as Cache
import Control.Handle.LockManager qualified as LockManager
import Data.ClientPath (Root(..), AbsPath(..))
import Data.Maybe (fromJust)
import Data.UUID qualified as UUID
import NoodleOS.ActiveUser qualified as ActiveUser
import NoodleOS.Access.Types (User(..))
import NoodleOS.Auth.Types (OIDCAuthProviders(..))
import NoodleOS.Users qualified as Users
import NoodleOS.Setup qualified as Setup
import NoodleOS.Env (Env(..))
import NoodleOS.History qualified as History
import NoodleOS.FileIndex qualified as FileIndex
import NoodleOS.Locale (Locale(..))
import NoodleOS.RateLimit qualified as RateLimit
import NoodleOS.Sidecar.Log qualified as Sidecar.Log
import NoodleOS.Session qualified as Session
import NoodleOS.SharedLink qualified as SharedLink
import NoodleOS.Theme (Theme(..))
import NoodleOS.Store.SQLite qualified as Store.SQLite
import NoodleOS.Store (Store(..), CollectionName(..))
import LockManager.Local qualified
import Log (mkLogger, LogMessage(..), Logger, LogLevel (..))
import Network.HTTP.Client.TLS (newTlsManager)
import NoodleOS.Target.File (Target(..))
import NoodleOS.Target.Types (TargetId(..), AnyTarget(..))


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
  localeVar      <- newTVarIO EN
  addedJsVar     <- newTVarIO []
  addedTargetsVar  <- newTVarIO []
  wsStatesVar    <- newTVarIO mempty
  presenceVar    <- newTVarIO mempty
  targetHealthVar <- newTVarIO mempty
  fileIndex      <- FileIndex.open ":memory:"
  followersVar   <- newTVarIO mempty
  recoveringVar  <- newTVarIO False
  roomsVar       <- newTVarIO mempty
  pluginLog      <- Sidecar.Log.new
  roomOccupantsVar <- newTVarIO mempty
  avatarsVar     <- newTVarIO mempty
  usersVar       <- newTVarIO mempty
  let env =
        Env
          { port              = 0
          , theme             = Dark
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
          , addedJsPlugins    = addedJsVar
          , backendPlugins    = []
          , pluginLog         = pluginLog
          , authPlugins       = []
          , addedTargets    = addedTargetsVar
          , staticTargetIds   = set_singleton tid
          , store             = store
          , saveSettings      = pure ()
          , exportSettings    = pure ""
          , rateLimiters      = rateLimiters
          , pluginJsFiles     = []
          , workspaceStates   = wsStatesVar
          , presence          = presenceVar
          , targetHealth      = targetHealthVar
          , fileIndex         = fileIndex
          , followers         = followersVar
          , rooms             = roomsVar
          , roomOccupants     = roomOccupantsVar
          , avatars           = avatarsVar
          , userEvents        = Setup.userEvents env
          }
  pure env


nullLogger :: IO Logger
nullLogger = mkLogger "" $ \msg -> do
  putStrLn (txt_unpack $ "    " <> msg.lmMessage)
  pure ()


root :: FilePath
root = "/tmp/noodleos-test/"


tid :: TargetId
tid = TargetId $ fromJust . UUID.fromString $ "11111111-35ad-49bb-b118-8e8fc24abf80"


-- | The Env asking for logins, with these admins (name and password) already made.
withAdmins :: [(Text, Text)] -> Env -> IO Env
withAdmins admins env = do
  made <- for admins \(name, password) -> do
    hash <- Users.hashPassword password
    pure (Users.passwordUserId name, User { name = name, email = Nothing, provider = Nothing, password = Just hash, admin = True, isRoot = True, grants = [] })
  atomically (writeTVar env.users (map_fromList made))
  pure env { loginRequired = True, setupSecret = Just "test-setup-secret" }
