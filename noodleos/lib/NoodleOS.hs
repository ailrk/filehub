{-# LANGUAGE CPP #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiWayIf #-}
-- |
-- Maintainer  :  jimmy@ailrk.com
-- Copyright   :  (c) 2025-present Jinyang yao
--
-- The entrance of noodleos.
module NoodleOS (main , mainDev)
  where

import NoodleOS.Prelude
import Cache.InMemory
import NoodleOS.ActiveUser qualified as ActiveUser
import NoodleOS.Auth.Types (OIDCAuthProviders(..))
import NoodleOS.Config (Config(..), TargetConfig (..), Targets(..))
import NoodleOS.Plugin (PluginJsFile(..))
import NoodleOS.Config qualified as Config
import NoodleOS.Config.Options (Options(..))
import NoodleOS.Config.Options qualified as Config.Options
import NoodleOS.Config.Toml qualified as Config.Toml
import NoodleOS.State qualified as State
import NoodleOS.Users qualified as Users
import NoodleOS.Setup qualified as Setup
import NoodleOS.Targets qualified as Targets
import NoodleOS.FileIndex qualified as FileIndex
import NoodleOS.Freshness qualified as Freshness
import NoodleOS.Monad (runNoodleOS)
import NoodleOS.Room qualified as Room
import NoodleOS.Workspace qualified as Workspace
import NoodleOS.Avatar qualified as Avatar
import NoodleOS.Store (Store(..))
import NoodleOS.Store qualified as Store
import NoodleOS.Store.SQLite qualified as Store.SQLite
import NoodleOS.Env (Env(..))
import NoodleOS.GC qualified as GC
import NoodleOS.History qualified as History
import NoodleOS.RateLimit qualified as RateLimit
import NoodleOS.Log qualified as Log
import NoodleOS.Server (application)
import NoodleOS.Session qualified as Session
import NoodleOS.SharedLink qualified as SharedLink
import LockManager.Local qualified
import Network.HTTP.Client.TLS (newTlsManager)
import Network.Wai.Handler.Warp (setPort, defaultSettings, runSettings)
import Prelude hiding (init, readFile)
import Servant.Conduit ()
import System.Environment (withArgs, lookupEnv)
import Control.Monad (mfilter)
import NoodleOS.Access.Types (User(..))
import NoodleOS.Backend qualified as Backend
import NoodleOS.Target.Types (TargetId, AnyTarget (..), getTargetId, newHomeTarget)
import UnliftIO (hFlush, stdout, hSetBuffering, BufferMode (..), stderr, tryAny, displayException)
import Log (logInfo_, logAttention_, runLogT, LogLevel(..))
import NoodleOS.Auth.Plugin (AuthManifest(..), authManifest)
import NoodleOS.Sidecar.Client (Plugin(..), PluginConfig(..), Manifest(..), backendManifest, startPlugin, stopPlugin)
import NoodleOS.Sidecar.Log qualified as Sidecar.Log
import Control.Handle.Cache qualified as Cache
import Control.Handle.LockManager qualified as LockManager


main :: IO ()
main = Log.withColoredStdoutLogger \logger -> do
  Options
    { configFiles        = configFiles
    , optionConfig
    , statePath
    , recover
    } <- Config.Options.parseOptions

  -- Load static config files (merged, later wins for scalars)
  fileConfigs <- traverse (Config.Toml.parseConfigFile . Just) configFiles
  let fileConfig = mconcat fileConfigs

  -- The state file: what noodleOS keeps between runs (NoodleOS.Store). The
  -- settings made in the UI come from it; the config file's own win over them.
  -- Where: --state, else the config file's `state`, else ~/.local/state/noodleos/noodleos.db.
  stateFile <- maybe State.defaultStatePath pure (statePath <|> fileConfig.stateFile)
  store <- Store.SQLite.open stateFile
  stored <- State.loadSettings (\t -> runLogT "state" logger LogInfo (logAttention_ t)) store
  let storedConfig = (mempty :: Config Maybe) { Config.locale = stored.locale }

  Config
    { port                  = Identity port
    , theme                 = Identity theme
    , verbosity             = Identity verbosity
    , readOnly              = Identity readOnly
    , trustProxy            = trustProxyOpt
    , setupSecret           = configSecret
    , locale                = Identity locale
    , customThemeDark       = Identity customThemeDark
    , customThemeLight      = Identity customThemeLight
    , targets               = targetConfigs
    , oidcAuthProviders     = oidcAuthProviders
    , pluginJsFiles         = pluginJsFilePaths
    } <-
      either
        (\err -> throwIO (userError err))
        pure
        -- Precedence: options > config files > what Settings saved > defaults.
        (Config.merge (storedConfig <> fileConfig) optionConfig)

  jsFileContents <- for pluginJsFilePaths \path -> do
    r <- tryIO (txt_readFile path)
    pure PluginJsFile { file = baseName path, source = either (Left . txt_pack . show) Right r }

  when (null targetConfigs.unTargets) do
    throwIO (userError "No target specified")

  runLogT "main" logger verbosity do
    logInfo_ [i|port:      #{port}|]
    logInfo_ [i|theme:     #{theme}|]
    logInfo_ [i|verbosity: #{verbosity}|]
    logInfo_ [i|readonly:  #{readOnly}|]
    logInfo_ [i|locale:    #{locale}|]
    logInfo_ [i|plugin_js: #{pluginJsFilePaths}|]
#ifdef DEBUG
    logInfo_ [i|debug:     true|]
#endif

  -- Backend plugins first: their targets are opened below. A plugin that won't
  -- start, or claims a type that's taken, is logged and left out.
  pluginLog <- Sidecar.Log.new
  -- What a plugin says, and why one didn't start: logged, and kept for Settings → Debug.
  let logLine t = Sidecar.Log.record pluginLog t >> runLogT "plugins" logger verbosity (logInfo_ t)
      notStarted e = liftIO (Sidecar.Log.record pluginLog e) >> logAttention_ e
  signedIn <- map_fromList <$> (store.collection Store.TargetCredentials).list
  backendPluginsList <- runLogT "plugins" logger verbosity do
    foldM (\started cfg -> do
      let typ = cfg.typeName
      if | isJust (Backend.lookupBackend started typ) -> do
             logAttention_ [i|backend_plugin "#{typ}": that target type is already taken; not starting it|]
             pure started
         | otherwise -> liftIO (startPlugin backendManifest logLine cfg) >>= \case
             Left e  -> notStarted e >> pure started
             Right p -> do
               let label = p.manifest.label
               logInfo_ [i|backend_plugin "#{typ}": started (#{label})|]
               -- What signing in to its targets made, to open them with (NoodleOS.Target.Sidecar).
               atomically (writeTVar p.credentials signedIn)
               pure (started <> [p]))
      [] fileConfig.backendPlugins   -- config files only: Settings can't add one

  -- Auth plugins: programs that check passwords (NoodleOS.Auth.Method). One
  -- that won't start is logged and left out: its users can't log in until it does.
  authPluginsList <- runLogT "plugins" logger verbosity do
    foldM (\started cfg -> do
      let name = cfg.typeName
      if | any (\p -> p.config.typeName == name) started -> do
             logAttention_ [i|auth_plugin "#{name}": there are two by that name; not starting the second|]
             pure started
         | otherwise -> liftIO (startPlugin authManifest logLine cfg) >>= \case
             Left e  -> notStarted e >> pure started
             Right p -> do
               let label = p.manifest.label
               logInfo_ [i|auth_plugin "#{name}": started (#{label})|]
               pure (started <> [p]))
      [] fileConfig.authPlugins

  -- Sessions from before a restart come back when their browser does
  -- (Session.restoreSession); expired ones, and their users, are dropped now.
  Session.pruneStored (store.collection Store.Sessions) (store.collection Store.ActiveUsers)
  sessionPool <- Session.newPool (store.collection Store.Sessions)

  -- Stopped as noodleOS stops (Ctrl+C included), while the logger is still there:
  -- otherwise their supervisors outlive it, and start them again.
  flip finally (Session.flushSessions sessionPool >> traverse_ stopPlugin backendPluginsList >> traverse_ stopPlugin authPluginsList >> store.close) do
    env <- do
      activeUserPool <- ActiveUser.new (store.collection Store.ActiveUsers)

      -- Home virtual target — always present, always first
      let homeTarget = newHomeTarget
      let homeEntry = (getTargetId (AnyTarget homeTarget), AnyTarget homeTarget)

      -- Static targets from CLI + file config
      -- (One of each: a target the config has twice is one target.)
      targetsList    <- fmap (oneOfEach set_empty) . runLogT "targets" logger verbosity
                          $ fromTargetConfig backendPluginsList targetConfigs.unTargets
      let staticTids = set_fromList (fst <$> (homeEntry : targetsList))

      -- Targets added in Settings; one the config file also has is the config's.
      -- One that won't open (its plugin is gone, its folder is) doesn't stop
      -- noodleOS: it's left out, and kept in the state file for when it can.
      opened <- for stored.targets \(key, c) ->
        tryAny (runLogT "targets" logger verbosity (fromTargetConfig backendPluginsList [c])) >>= \case
          Right ts -> pure (Right ts)
          Left e -> do
            let why = txt_pack (displayException e)
                typ = c.backend
            runLogT "targets" logger verbosity $
              logAttention_ [i|a target added in Settings (#{typ}) can't be opened, and is left out: #{why}|]
            pure (Left (key, c))
      let unopenedTargets = [ kc | Left kc <- opened ]
          addedTargetsList  = oneOfEach staticTids (concat [ ts | Right ts <- opened ])
      targetsVar     <- newTVarIO (homeEntry : targetsList ++ addedTargetsList)
      addedTargetsVar  <- newTVarIO (snd <$> addedTargetsList)

      addedJsVar      <- newTVarIO stored.jsPlugins

      -- Everyone who can log in is in the state file (NoodleOS.Users). The
      -- first admin is made in the browser, with the setup secret: from the
      -- environment (NOODLEOS_SETUP_SECRET), else the config's `setup_secret`.
      users       <- liftIO (Users.loadUsers (\t -> runLogT "state" logger LogInfo (logAttention_ t)) (store.collection Store.Users))
      usersVar    <- newTVarIO users
      envSecret   <- liftIO (lookupEnv "NOODLEOS_SETUP_SECRET")
      let providers     = oidcAuthProviders.unOidcAuthProviders
          setupSecret   = mfilter (not . txt_null) ((txt_pack <$> envSecret) <|> configSecret)
          hasAdmin      = any (.admin) (map_elems users)
          -- Without a secret, users or OIDC, noodleOS asks no one who they are.
          loginRequired = isJust setupSecret || not (map_null users) || not (null providers) || not (null fileConfig.authPlugins)
      when (loginRequired && not hasAdmin && isNothing setupSecret) $
        throwIO (userError "There's no admin, and no way to make one: set setup_secret in the config (or NOODLEOS_SETUP_SECRET), then open noodleOS and make the first admin there")
      when (recover && isNothing setupSecret) $
        throwIO (userError "--recover needs the setup secret: set setup_secret in the config (or NOODLEOS_SETUP_SECRET)")
      recoveringVar <- newTVarIO recover
      runLogT "main" logger verbosity do
        when (loginRequired && not hasAdmin) (logInfo_ "No admin yet: open noodleOS and enter the setup secret to make the first one")
        when recover (logInfo_ "Recovering: open noodleOS and enter the setup secret to make a new admin")

      localeVar  <- newTVarIO locale

      liftIO $ State.forgetOidcLogins store (not (null providers))
      sharedLinkPool   <- SharedLink.newShareLinkPool (\t -> runLogT "state" logger LogInfo (logAttention_ t)) (store.collection Store.SharedLinks)
      lockManager      <- LockManager.makeLocalLockManager <$> LockManager.Local.new
      cache            <- Cache.makeInMemoryCache <$> Cache.InMemory.new 5000
      httpManager      <- newTlsManager
      history          <- History.newHistory store.history
      rateLimiters     <- RateLimit.newRateLimiters
      -- Workspace state per user, as the state file kept it.
      workspaceStates  <- liftIO (Workspace.load (\t -> runLogT "state" logger LogInfo (logAttention_ t)) (store.collection Store.Workspaces)) >>= newTVarIO

      presenceVar      <- newTVarIO map_empty
      targetHealthVar  <- newTVarIO map_empty
      followersVar     <- newTVarIO map_empty
      fileIndex        <- FileIndex.open (if stateFile == ":memory:" then stateFile else stateFile <> "-index")
      roomsVar         <- liftIO (Room.loadRooms (store.collection Store.Rooms)) >>= newTVarIO
      roomOccupantsVar <- liftIO (Room.loadOccupants (store.collection Store.RoomOccupants)) >>= newTVarIO
      avatarsVar       <- liftIO (Avatar.load (store.collection Store.Avatars)) >>= newTVarIO

      -- What Settings changed, as it is now: saved after each change, and exported.
      let currentSettings = do
            l   <- readTVarIO localeVar
            js  <- readTVarIO addedJsVar
            dts <- readTVarIO addedTargetsVar
            pure State.Stored
              { locale = Just l
              , targets = [ (txt_show (getTargetId dt), extractTargetConfig dt) | dt <- dts ] <> unopenedTargets
              , jsPlugins = js }

      -- (It names itself: what follows a change to an account runs in it.)
      let
       env = Env
        { port              = port
        , theme             = theme
        , sessionPool       = sessionPool
        , sessionDuration   = time_fromSeconds (60 * 60)
        , targets           = targetsVar
        , readOnly          = readOnly
        , users             = usersVar
        , loginRequired     = loginRequired
        , setupSecret       = setupSecret
        , recovering        = recoveringVar
        , trustProxy        = fromMaybe False trustProxyOpt
        , locale            = localeVar
        , logger            = logger
        , logLevel          = verbosity
        , enableWAILog      = True
        , customThemeDark   = (.unCustomThemeDark) <$> customThemeDark
        , customThemeLight  = (.unCustomThemeLight) <$> customThemeLight
        , oidcAuthProviders = OIDCAuthProviders providers
        , sharedLinkPool    = sharedLinkPool
        , activeUsers       = activeUserPool
        , httpManager       = httpManager
        , cache             = cache
        , lockManager       = lockManager
        , history           = history
        , addedJsPlugins    = addedJsVar
        , backendPlugins    = backendPluginsList
        , pluginLog         = pluginLog
        , authPlugins       = authPluginsList
        , addedTargets    = addedTargetsVar
        , staticTargetIds   = staticTids
        , store             = store
        , saveSettings      = currentSettings >>= State.saveSettings store
        , exportSettings    = State.exportSettings <$> currentSettings
        , rateLimiters      = rateLimiters
        , pluginJsFiles     = jsFileContents
        , workspaceStates   = workspaceStates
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

    -- Sessions that changed go to the state file every few seconds.
    _flush <- GC.start 5 [ Session.flushSessions env.sessionPool, SharedLink.flushSharedLinks env.sharedLinkPool ]

    -- Remote targets are asked, every so often, whether they still answer.
    _health <- GC.start 15 [ void (runNoodleOS env Targets.checkHealth) ]

    -- Every target is followed for what changes in it; one added later, from the next look on.
    _ <- runNoodleOS env Freshness.followTargets
    _fresh <- GC.start 15 [ void (runNoodleOS env Freshness.followTargets) ]

    _gc <- GC.start 60
      [ Session.sweepPool env.sessionPool env.activeUsers
      , SharedLink.gcSweep env.sharedLinkPool
      , RateLimit.sweepAll env.rateLimiters
      ]

    (go env `catch` handler) `finally` SharedLink.flushSharedLinks env.sharedLinkPool
  where
    go env = do
      putStr "[noodleOS server is up and running]\n" >> hFlush stdout
      let settings = setPort env.port defaultSettings
      runSettings settings (application env)
    handler (e :: SomeException) = putStrLn ("server is down " <> show e) >> hFlush stdout

    fromTargetConfig plugins opts = traverse transform opts
      where
        transform c = Backend.openTargetAtStartup plugins c.backend c.settings >>= \case
          Right t -> pure (getTargetId t, t)
          Left e  -> liftIO (throwIO (userError (txt_unpack ("target " <> c.backend <> ": " <> e))))


-- | The file name of a path, for messages ("/a/b/chess.js" -> "chess.js").
baseName :: FilePath -> Text
baseName = txt_pack . reverse . takeWhile (`notElem` ("/\\" :: String)) . reverse

-- | Reconstruct a TargetConfig from an initialised AnyTarget for persistence.
extractTargetConfig :: AnyTarget -> TargetConfig
extractTargetConfig t =
  maybe (error "extractTargetConfig: not a backend's target") (\(b, s) -> TargetConfig b s) (Backend.targetConfig t)


-- | For developement with ghciwatch
--   Run `ghciwatch --test-ghci "NoodleOS.Entry.mainDev <your args for testing>"`
--   ghciwatch will watch file changes and rerun the server automatically.
mainDev :: String -> IO ()
mainDev args = do
  hSetBuffering stdout NoBuffering
  hSetBuffering stderr NoBuffering
  withArgs (words args) main


-- | The targets without those whose id was already seen (`seen`, and earlier in the list).
oneOfEach :: Set TargetId -> [(TargetId, a)] -> [(TargetId, a)]
oneOfEach _ [] = []
oneOfEach seen ((tid, t) : rest)
  | set_member tid seen = oneOfEach seen rest
  | otherwise           = (tid, t) : oneOfEach (set_insert tid seen) rest
