{-# LANGUAGE CPP #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiWayIf #-}
-- |
-- Maintainer  :  jimmy@ailrk.com
-- Copyright   :  (c) 2025-present Jinyang yao
--
-- The entrance of filehub.
module Filehub (main , mainDev)
  where

import Filehub.Prelude
import Cache.InMemory
import Filehub.ActiveUser qualified as ActiveUser
import Filehub.Auth.Types (OIDCAuthProviders(..))
import Filehub.Auth.Simple qualified as Auth.Simple
import Filehub.Config (Config(..), TargetConfig (..), Targets(..))
import Filehub.Plugin (StaticPlugins(..), StaticPlugin(..), PluginJsFile(..), JsPluginSource)
import Filehub.Config qualified as Config
import Filehub.Config.Options (Options(..))
import Filehub.Config.Options qualified as Config.Options
import Filehub.Config.Toml qualified as Config.Toml
import Filehub.Env (Env(..))
import Filehub.GC qualified as GC
import Filehub.History qualified as History
import Filehub.RateLimit qualified as RateLimit
import Filehub.Locale (Locale)
import Filehub.Log qualified as Log
import Filehub.Server (application)
import Filehub.Session qualified as Session
import Filehub.SharedLink qualified as SharedLink
import Filehub.Theme (Theme)
import LockManager.Local qualified
import Network.HTTP.Client.TLS (newTlsManager)
import Network.Wai.Handler.Warp (setPort, defaultSettings, runSettings)
import Prelude hiding (init, readFile)
import Servant.Conduit ()
import System.Directory (doesFileExist)
import System.Environment (withArgs)
import Filehub.Backend qualified as Backend
import Target.Types (AnyTarget (..), getTargetId, newHomeTarget)
import UnliftIO (hFlush, stdout, hSetBuffering, BufferMode (..), stderr, tryIO)
import Log (logInfo_, logAttention_, runLogT)
import Filehub.Sidecar.Client (Plugin(..), PluginConfig(..), Manifest(..), startPlugin, stopPlugin)
import Control.Handle.Cache qualified as Cache
import Control.Handle.EvtLog qualified as EvtLog
import Control.Handle.LockManager qualified as LockManager


main :: IO ()
main = Log.withColoredStdoutLogger \logger -> do
  Options
    { configFiles        = configFiles
    , optionConfig
    , dynamicConfigPath
    } <- Config.Options.parseOptions

  -- Load static config files (merged, later wins for scalars)
  fileConfigs <- traverse (Config.Toml.parseConfigFile . Just) configFiles
  let fileConfig = mconcat fileConfigs

  -- Load dynamic config (created/managed by settings UI); empty if file doesn't exist
  dynFileConfig <- parseDynamicConfig dynamicConfigPath

  Config
    { port                  = Identity port
    , theme                 = Identity theme
    , verbosity             = Identity verbosity
    , readOnly              = Identity readOnly
    , locale                = Identity locale
    , customThemeDark       = Identity customThemeDark
    , customThemeLight      = Identity customThemeLight
    , targets               = targetConfigs
    , simpleAuthUserRecords = simpleAuthLoginUsers
    , oidcAuthProviders     = oidcAuthProviders
    , plugins               = plugins
    , pluginJsFiles         = pluginJsFilePaths
    } <-
      either
        (\err -> throwIO (userError err))
        pure
        -- Precedence for scalars: CLI options > dynamic config > config files.
        -- The dynamic config's targets and plugins aren't merged in: they're
        -- loaded on their own below (removable in Settings), not as static ones.
        (Config.merge (fileConfig <> withoutTargetsAndPlugins dynFileConfig) optionConfig)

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
    let StaticPlugins ps = plugins
        pluginNames = [ n | StaticPlugin { name = n } <- ps ]
    logInfo_ [i|plugins:   #{pluginNames :: [Text]}|]
    logInfo_ [i|plugin_js: #{pluginJsFilePaths}|]
#ifdef DEBUG
    logInfo_ [i|debug:     true|]
#endif

  -- Backend plugins first: their targets are opened below. A plugin that won't
  -- start, or claims a type that's taken, is logged and left out.
  backendPluginsList <- runLogT "plugins" logger verbosity do
    let logLine t = runLogT "plugins" logger verbosity (logInfo_ t)
    foldM (\started cfg -> do
      let typ = cfg.typeName
      if | isJust (Backend.lookupBackend started typ) -> do
             logAttention_ [i|backend_plugin "#{typ}": that target type is already taken; not starting it|]
             pure started
         | otherwise -> liftIO (startPlugin logLine cfg) >>= \case
             Left e  -> logAttention_ e >> pure started
             Right p -> do
               let label = p.manifest.label
               logInfo_ [i|backend_plugin "#{typ}": started (#{label})|]
               pure (started <> [p]))
      [] fileConfig.backendPlugins   -- config files only: never the dynamic config Settings writes

  -- Stopped as Filehub stops (Ctrl+C included), while the logger is still there:
  -- otherwise their supervisors outlive it, and start them again.
  flip finally (traverse_ stopPlugin backendPluginsList) do
    env <- do
      sessionPool    <- Session.newPool
      activeUserPool <- ActiveUser.new

      -- Home virtual target — always present, always first
      let homeTarget = newHomeTarget
      let homeEntry = (getTargetId (AnyTarget homeTarget), AnyTarget homeTarget)

      -- Static targets from CLI + file config
      targetsList    <- runLogT "targets" logger verbosity
                          $ fromTargetConfig backendPluginsList targetConfigs.unTargets
      let staticTids = set_fromList (fst <$> (homeEntry : targetsList))

      -- Dynamic targets previously saved by the settings UI
      dynTargetsList <- runLogT "targets" logger verbosity
                          $ fromTargetConfig backendPluginsList dynFileConfig.targets.unTargets
      targetsVar     <- newTVarIO (homeEntry : targetsList ++ dynTargetsList)
      dynTargetsVar  <- newTVarIO (snd <$> dynTargetsList)

      let basePlugins = plugins.unStaticPlugins
      let dynPlugins  = dynFileConfig.plugins.unStaticPlugins
      pluginsVar      <- newTVarIO (basePlugins ++ dynPlugins)
      dynPluginsVar   <- newTVarIO dynPlugins
      addedJsVar      <- newTVarIO dynFileConfig.jsPlugins

      themeVar   <- newTVarIO theme
      localeVar  <- newTVarIO locale

      simpleAuthUserDB <- Auth.Simple.createSimpleAuthUserDB simpleAuthLoginUsers.unSimpleAuthUserRecords
      sharedLinkPool   <- SharedLink.newShareLinkPool
      lockManager      <- LockManager.makeLocalLockManager <$> LockManager.Local.new
      cache            <- Cache.makeInMemoryCache <$> Cache.InMemory.new 5000
      httpManager      <- newTlsManager
      evtLogHandle     <- EvtLog.initialize "" 100
      history          <- History.newHistory
      rateLimiters     <- RateLimit.newRateLimiters
      workspaceStates  <- newTVarIO map_empty

      let persistCallback = buildPersistCallback
            dynamicConfigPath themeVar localeVar dynPluginsVar addedJsVar dynTargetsVar

      pure Env
        { port              = port
        , theme             = themeVar
        , sessionPool       = sessionPool
        , sessionDuration   = time_fromSeconds (60 * 60)
        , targets           = targetsVar
        , readOnly          = readOnly
        , locale            = localeVar
        , logger            = logger
        , logLevel          = verbosity
        , enableWAILog      = True
        , customThemeDark   = (.unCustomThemeDark) <$> customThemeDark
        , customThemeLight  = (.unCustomThemeLight) <$> customThemeLight
        , simpleAuthUserDB  = simpleAuthUserDB
        , oidcAuthProviders = OIDCAuthProviders (oidcAuthProviders.unOidcAuthProviders)
        , sharedLinkPool    = sharedLinkPool
        , activeUsers       = activeUserPool
        , httpManager       = httpManager
        , cache             = cache
        , lockManager       = lockManager
        , evtLogHandle      = evtLogHandle
        , history           = history
        , basePlugins       = basePlugins
        , plugins           = pluginsVar
        , dynamicPlugins    = dynPluginsVar
        , addedJsPlugins    = addedJsVar
        , backendPlugins    = backendPluginsList
        , dynamicTargets    = dynTargetsVar
        , staticTargetIds   = staticTids
        , persistDynConfig  = persistCallback
        , dynamicConfigPath = dynamicConfigPath
        , rateLimiters      = rateLimiters
        , pluginJsFiles     = jsFileContents
        , workspaceStates   = workspaceStates
        }

    _gc <- GC.start 60
      [ Session.sweepPool env.sessionPool
      , SharedLink.gcSweep env.sharedLinkPool
      , RateLimit.sweepAll env.rateLimiters
      ]

    go env `catch` handler
  where
    go env = do
      putStr "[Filehub server is up and running]\n" >> hFlush stdout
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

-- | Load the dynamic config file; return mempty if the file does not exist yet.
parseDynamicConfig :: Maybe FilePath -> IO (Config Maybe)
parseDynamicConfig Nothing     = pure mempty
parseDynamicConfig (Just path) = do
  exists <- doesFileExist path
  if exists
    then Config.Toml.parseConfigFile (Just path)
    else pure mempty


-- | Build the callback that serialises the current dynamic state to disk.
buildPersistCallback
  :: Maybe FilePath
  -> TVar Theme
  -> TVar Locale
  -> TVar [StaticPlugin]
  -> TVar [JsPluginSource]
  -> TVar [AnyTarget]
  -> IO ()
buildPersistCallback Nothing _ _ _ _ _ = pure ()
buildPersistCallback (Just path) themeVar localeVar dynPluginsVar addedJsVar dynTargetsVar = do
  themeVal   <- readTVarIO themeVar
  localeVal  <- readTVarIO localeVar
  dynPlugins <- readTVarIO dynPluginsVar
  dynTargets <- readTVarIO dynTargetsVar
  addedJs    <- readTVarIO addedJsVar
  let dynCfg = (mempty :: Config Maybe)
        { jsPlugins = addedJs
        , theme   = Just themeVal
        , locale  = Just localeVal
        , plugins = StaticPlugins dynPlugins
        , targets = Targets (extractTargetConfig <$> dynTargets)
        }
  txt_writeFile path (Config.Toml.serializeConfig dynCfg)


-- | A config with its targets and plugins left out.
withoutTargetsAndPlugins :: Config Maybe -> Config Maybe
withoutTargetsAndPlugins c = (c :: Config Maybe) { Config.targets = mempty, Config.plugins = mempty }


-- | Reconstruct a TargetConfig from an initialised AnyTarget for persistence.
extractTargetConfig :: AnyTarget -> TargetConfig
extractTargetConfig t =
  maybe (error "extractTargetConfig: not a backend's target") (\(b, s) -> TargetConfig b s) (Backend.targetConfig t)


-- | For developement with ghciwatch
--   Run `ghciwatch --test-ghci "Filehub.Entry.mainDev <your args for testing>"`
--   ghciwatch will watch file changes and rerun the server automatically.
mainDev :: String -> IO ()
mainDev args = do
  hSetBuffering stdout NoBuffering
  hSetBuffering stderr NoBuffering
  withArgs (words args) main
