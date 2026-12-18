{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE LambdaCase #-}
module NoodleOS.Server.Settings
  ( settingsPanel
  , settingsExport
  , settingsAddJsPlugin
  , settingsUpdateJsPlugin
  , settingsDeleteJsPlugin
  , settingsAddTarget
  , settingsDeleteTarget
  , settingsUpdateAppearance
  ) where

import NoodleOS.Prelude
import Control.Monad.Reader (ask)
import Data.ClientPath (Root(..))
import NoodleOS.Error (NoodleOSError(..))
import UnliftIO (tryAny, fromException, displayException)
import NoodleOS.Handler (ConfirmLogin)
import NoodleOS.Locale (Locale(..))
import NoodleOS.Monad (NoodleOS)
import NoodleOS.Plugin qualified as Plugin
import NoodleOS.Plugin (JsPluginSource(..))
import NoodleOS.Server.UI.Render (runUIPartialUpdate, UIPartialUpdate(..))
import NoodleOS.Session (withSession_, Pool(..), Selected(..), firstTargetId, targetStorageOf, Storage(..), requireAdmin, sessionIsAdmin)
import NoodleOS.Access (Access(..))
import NoodleOS.Types
import Lucid (Html, with, term)
import Servant (Headers, Header, addHeader, err400, errBody)
import NoodleOS.Backend (allBackends, lookupBackend, openTarget, targetRoot)
import Target.Types (AnyTarget(..), TargetId, getTargetId)
import Text.Toml (TomlValue(..))
import NoodleOS.Template.Settings qualified as Template
import NoodleOS.Server.Profile qualified as Profile


------------------------------------
-- Panel
------------------------------------


settingsPanel :: SessionId -> ConfirmLogin -> NoodleOS (Html ())
settingsPanel sessionId _ = do
  env        <- ask
  profile    <- Profile.profileView sessionId
  allTargets <- readTVarIO env.targets
  themeVal   <- readTVarIO env.theme
  localeVal  <- readTVarIO env.locale
  addedJs    <- readTVarIO env.addedJsPlugins
  admin      <- sessionIsAdmin sessionId
  pure $ Template.settingsPanel admin profile (map (.file) env.pluginJsFiles) addedJs (allBackends env.backendPlugins)
    allTargets env.staticTargetIds themeVal localeVal


------------------------------------
-- Export
------------------------------------


settingsExport :: SessionId -> ConfirmLogin -> NoodleOS Text
settingsExport sessionId _ = do
  requireAdmin sessionId
  env <- ask
  liftIO env.exportSettings


------------------------------------
-- Plugins added here
------------------------------------


-- | Answers with the add form: empty again and closed, or as typed with why
-- it wasn't taken.
settingsAddJsPlugin :: SessionId -> ConfirmLogin -> JsPluginForm -> NoodleOS (Html ())
settingsAddJsPlugin sessionId _ form = do
  requireAdmin sessionId
  env   <- ask
  added <- readTVarIO env.addedJsPlugins
  let name = txt_strip form.jsName
  case checkJsPlugin added Nothing name form.jsSource of
    Just err -> pure $ Template.addPluginForm (Just err) name form.jsSource
    Nothing  -> do
      atomically $ modifyTVar env.addedJsPlugins (++ [JsPluginSource { name = name, source = form.jsSource }])
      jsChanged sessionId (Just Template.addPluginClosed)


settingsUpdateJsPlugin :: Text -> SessionId -> ConfirmLogin -> JsPluginForm -> NoodleOS (Html ())
settingsUpdateJsPlugin oldName sessionId _ form = do
  requireAdmin sessionId
  env   <- ask
  added <- readTVarIO env.addedJsPlugins
  let name = txt_strip form.jsName
  case checkJsPlugin added (Just oldName) name form.jsSource of
    Just err -> pure $ Template.addedJsList added (Just (oldName, err, form.jsSource))
    Nothing  -> do
      atomically $ modifyTVar env.addedJsPlugins $ map \p ->
        if p.name == oldName then JsPluginSource { name = name, source = form.jsSource } else p
      jsChanged sessionId Nothing


settingsDeleteJsPlugin :: Text -> SessionId -> ConfirmLogin -> NoodleOS (Html ())
settingsDeleteJsPlugin name sessionId _ = do
  requireAdmin sessionId
  env <- ask
  atomically $ modifyTVar env.addedJsPlugins (filter (\p -> p.name /= name))
  jsChanged sessionId Nothing


-- | After a change: save, answer with the new list of added plugins (or with
-- `main`, the list then swapped in out of band), and have pages load the new scripts.
jsChanged :: SessionId -> Maybe (Html ()) -> NoodleOS (Html ())
jsChanged sessionId main = do
  env <- ask
  liftIO env.saveSettings
  added    <- readTVarIO env.addedJsPlugins
  targetId <- firstTargetId sessionId
  oob      <- runUIPartialUpdate sessionId targetId [UpdatePlugins]
  let list = Template.addedJsList added Nothing
  pure $ case main of
    Nothing   -> list <> oob
    Just body -> body <> (list `with` [term "hx-swap-oob" "true"]) <> oob


-- | Why a JavaScript plugin can't be saved under this name, if it can't.
checkJsPlugin :: [JsPluginSource] -> Maybe Text -> Text -> Text -> Maybe Text
checkJsPlugin added oldName name source
  | txt_null name                                   = Just "Give it a name."
  | txt_length source > 1000000                     = Just "That's too long for a plugin (1 MB at most)."
  | txt_null (txt_strip source)                     = Just "It has no code."
  -- Same key, same plugin to pages: "My Plugin" and "my-plugin" both load as added/my-plugin.
  | any (\p -> Plugin.addedJsKey p.name == Plugin.addedJsKey name && Just p.name /= oldName) added
                                                    = Just [i|A plugin named "#{name}" (or close to it) already exists.|]
  | otherwise                                       = Nothing


------------------------------------
-- Target CRUD
------------------------------------


settingsAddTarget :: SessionId -> ConfirmLogin -> AddTargetForm -> NoodleOS (Html ())
settingsAddTarget sessionId _ form = do
  requireAdmin sessionId
  env <- ask
  -- The form has the backend and the settings it asks for (Backend.fields).
  let typ      = form.targetType
      settings = map_fromList [ (k, TString (txt_strip v)) | (k, v) <- form.targetSettings ]
  tgt <- case lookupBackend env.backendPlugins typ of
    Nothing -> throwIO (HTTPError (err400 { errBody = [i|Unknown target type: #{typ}|] }))
    Just _  ->
      openTarget env.backendPlugins typ settings >>= either
        (\e -> throwIO (HTTPError (err400 { errBody = [i|#{e}|] })))
        pure

  -- Look before adding: a wrong login, URL or bucket is said now, not on first use.
  reachable <- tryAny do
    storage <- targetStorageOf tgt
    storage.ls (coerce (targetRoot tgt))
  for_ (either Just (const Nothing) reachable) \e ->
    throwIO (HTTPError (err400 { errBody = [i|Can't reach that target: #{problem e}|] }))

  let tid = getTargetId tgt
  atomically do
    modifyTVar env.targets        ((tid, tgt) :)
    modifyTVar env.addedTargets (tgt :)

  addTargetToAllSessions env tid tgt
  liftIO env.saveSettings

  allTargets <- readTVarIO env.targets
  targetId <- firstTargetId sessionId
  sideBarOOB <- runUIPartialUpdate sessionId targetId [UpdateSideBar]
  pure (Template.settingsTargetsSection allTargets env.staticTargetIds <> sideBarOOB)


settingsDeleteTarget :: TargetId -> SessionId -> ConfirmLogin -> NoodleOS (Html ())
settingsDeleteTarget tid sessionId _ = do
  requireAdmin sessionId
  env <- ask
  atomically do
    modifyTVar env.targets        (filter ((/= tid) . fst))
    modifyTVar env.addedTargets (filter ((/= tid) . getTargetId))

  removeTargetFromAllSessions env tid
  liftIO env.saveSettings

  allTargets <- readTVarIO env.targets
  targetId <- firstTargetId sessionId
  sideBarOOB <- runUIPartialUpdate sessionId targetId [UpdateSideBar]
  pure (Template.settingsTargetsSection allTargets env.staticTargetIds <> sideBarOOB)


------------------------------------
-- Appearance
------------------------------------


type Refresh = Headers '[Header "HX-Refresh" Text] (Html ())

settingsUpdateAppearance
  :: SessionId -> ConfirmLogin -> AppearanceForm -> NoodleOS Refresh
settingsUpdateAppearance sessionId _ form = do
  requireAdmin sessionId
  env <- ask

  newTheme <- case form.appTheme of
    Just "dark"  -> pure Dark
    Just "light" -> pure Light
    Just other   ->
      throwIO (HTTPError (err400 { errBody = [i|Unknown theme: #{other}|] }))
    Nothing      -> readTVarIO env.theme

  newLocale <- case form.appLocale >>= parseLocale of
    Just l  -> pure l
    Nothing ->
      case form.appLocale of
        Nothing -> readTVarIO env.locale
        Just t  -> throwIO (HTTPError (err400 { errBody = [i|Unknown locale: #{t}|] }))

  atomically do
    writeTVar env.theme  newTheme
    writeTVar env.locale newLocale

  -- Also update current session so the user sees the change immediately
  -- (the theme is the browser's: js/theme.ts follows the new default).
  withSession_ sessionId \s ->
    pure (s { locale = newLocale }, ())

  liftIO env.saveSettings
  pure $ addHeader "true" (Template.settingsAppearanceSection newTheme newLocale)


------------------------------------
-- Target session helpers
------------------------------------


-- | What went wrong, in words: a NoodleOSError's message, else the exception.
problem :: SomeException -> String
problem e = case fromException e of
  Just (NoodleOSError _ msg) -> msg
  _                         -> displayException e


mkTargetSessionData :: AnyTarget -> IO TargetSessionData
mkTargetSessionData tgt = do
  currentDir   <- newTVarIO (coerce (targetRoot tgt))   -- it starts at the root
  sortedFileBy <- newTVarIO ByModifiedDown
  selected     <- newTVarIO NoSelection
  pure TargetSessionData { currentDir = currentDir, sortedFileBy = sortedFileBy, selected = selected, access = Only [] }


addTargetToAllSessions :: Env -> TargetId -> AnyTarget -> NoodleOS ()
addTargetToAllSessions env tid tgt = do
  let Pool { pool } = env.sessionPool
  sessions <- readTVarIO pool
  newTsds  <- liftIO $ traverse (\_ -> mkTargetSessionData tgt) sessions
  atomically $ modifyTVar pool \m ->
    map_intersectionWith (insertSessionTarget tid) m newTsds


removeTargetFromAllSessions :: Env -> TargetId -> NoodleOS ()
removeTargetFromAllSessions env tid = do
  let Pool { pool } = env.sessionPool
  atomically $ modifyTVar pool $ map_map (deleteSessionTarget tid)


insertSessionTarget :: TargetId -> Session -> TargetSessionData -> Session
insertSessionTarget tid s tsd = s { targets = map_insert tid tsd s.targets }

deleteSessionTarget :: TargetId -> Session -> Session
deleteSessionTarget tid s = s { targets = map_delete tid s.targets }


------------------------------------
-- Helpers
------------------------------------



parseLocale :: Text -> Maybe Locale
parseLocale = \case
  "en"    -> Just EN;   "zh_cn" -> Just ZH_CN; "zh_tw" -> Just ZH_TW
  "zh_hk" -> Just ZH_HK; "ja"  -> Just JA;    "es"    -> Just ES
  "fr"    -> Just FR;   "de"    -> Just DE;    "ko"    -> Just KO
  "ru"    -> Just RU;   "pt"    -> Just PT;    "it"    -> Just IT
  _       -> Nothing
