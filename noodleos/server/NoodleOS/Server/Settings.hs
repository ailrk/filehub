{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE LambdaCase #-}
module NoodleOS.Server.Settings
  ( settingsPanel
  , settingsExport
  , settingsAddJsPlugin
  , settingsUpdateJsPlugin
  , settingsDeleteJsPlugin
  , settingsJsPluginVersions
  , settingsRestoreJsPlugin
  , settingsJsPluginSource
  , settingsAddTarget
  , settingsDeleteTarget
  , settingsSetLanguage
  , settingsSetDefaultLanguage
  ) where

import NoodleOS.Prelude
import Control.Monad.Reader (ask)
import Data.ClientPath (Root(..))
import NoodleOS.Error (NoodleOSError(..), Error'(..))
import NoodleOS.Sidecar.Client (Plugin(..))
import NoodleOS.Store (Collection(..), Store(..), CollectionName(TargetCredentials))
import UnliftIO (tryAny, fromException, displayException)
import NoodleOS.Server.Handler (ConfirmLogin)
import NoodleOS.Locale (Locale)
import NoodleOS.Locale qualified as Locale
import NoodleOS.Monad (NoodleOS)
import NoodleOS.Plugin qualified as Plugin
import NoodleOS.Plugin (JsPluginSource(..))
import NoodleOS.Plugin.Versions (Version(..))
import NoodleOS.Plugin.Versions qualified as Versions
import NoodleOS.Server.UI.Render (index, runUIPartialUpdate, UIPartialUpdate(..))
import NoodleOS.Session (withSession, withSession_, Pool(..), Selected(..), firstTargetId, targetStorageOf, Storage(..), requireAdmin, sessionIsAdmin)
import NoodleOS.Access (Access(..))
import NoodleOS.Types
import Lucid (Html, with, term)
import Servant (err400, err404, err409, errBody)
import Data.Aeson (Value, object, withObject, (.:), (.=))
import Data.Aeson.Types (parseEither)
import NoodleOS.Server.Util (badRequest)
import NoodleOS.Backend (allBackends, lookupBackend, openTarget, openTargetAtStartup, targetRoot)
import NoodleOS.Target.Types (AnyTarget(..), TargetId, getTargetId, toText)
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
  defaultLocale <- readTVarIO env.locale
  ownLocale     <- withSession sessionId (pure . (.locale))
  addedJs    <- readTVarIO env.addedJsPlugins
  admin      <- sessionIsAdmin sessionId
  pure $ Template.settingsPanel admin profile (map (.file) env.pluginJsFiles) addedJs (allBackends env.backendPlugins)
    allTargets env.staticTargetIds ownLocale defaultLocale


------------------------------------
-- Export
------------------------------------


settingsExport :: SessionId -> ConfirmLogin -> NoodleOS Text
settingsExport sessionId _ = do
  requireAdmin sessionId
  env <- ask
  liftIO env.exportSettings


-- | Change what Settings keeps (the plugins and targets added here, the
-- language for new sign-ins), and keep it: the state file is written before
-- this returns. Every change to them is made through here, so none can be
-- made and then lost at the next start for want of a save.
changingSettings :: (Env -> STM a) -> NoodleOS a
changingSettings change = do
  env <- ask
  a   <- atomically (change env)
  liftIO env.saveSettings
  pure a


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
      let plugin = JsPluginSource { name = name, source = form.jsSource }
      changingSettings \e -> modifyTVar e.addedJsPlugins (++ [plugin])
      _ <- Versions.versionsOf plugin
      jsChanged sessionId (Just Template.addPluginClosed)


-- | New code for a plugin, from an editor. The editor says which code it
-- started from (`base`, its hash): if the plugin has other code by now,
-- someone else saved meanwhile, and this is refused instead of undoing that.
-- Answers with the new code's hash.
settingsUpdateJsPlugin :: Text -> SessionId -> ConfirmLogin -> Value -> NoodleOS Value
settingsUpdateJsPlugin name sessionId _ body = do
  requireAdmin sessionId
  env    <- ask
  plugin <- addedJsPlugin name
  (base, source) <- either (const (badRequest "Bad request")) pure
    (parseEither (withObject "code" \o -> (,) <$> o .: "base" <*> o .: "source") body)
  let current = Versions.hashOf plugin.source
  when (base /= current) do
    throwIO (HTTPError err409 { errBody = "It was saved by someone else since you opened it: open it again to see how it is now." })
  added <- readTVarIO env.addedJsPlugins
  for_ (checkJsPlugin added (Just name) name source) (badRequest . txt_unpack)
  setJsPlugin plugin { source }
  pure (object [ "hash" .= Versions.hashOf source ])


-- | A plugin with new code: in its place, and the code noted among its versions.
setJsPlugin :: JsPluginSource -> NoodleOS ()
setJsPlugin plugin = do
  changingSettings \env -> modifyTVar env.addedJsPlugins (map \p -> if p.name == plugin.name then plugin else p)
  void (Versions.versionsOf plugin)


-- | The codes a plugin has had, newest first: drawn when its card's
-- "Versions" is opened.
settingsJsPluginVersions :: Text -> SessionId -> ConfirmLogin -> NoodleOS (Html ())
settingsJsPluginVersions name sessionId _ = do
  requireAdmin sessionId
  plugin <- addedJsPlugin name
  Template.jsPluginVersions name <$> Versions.versionsOf plugin


-- | One version's code, by its hash.
settingsJsPluginSource :: Text -> Text -> SessionId -> ConfirmLogin -> NoodleOS Text
settingsJsPluginSource name hash sessionId _ = do
  requireAdmin sessionId
  (.source) <$> versionOf name hash


-- | Make an earlier version a plugin's code again. It becomes the newest;
-- what it replaces stays among the versions.
settingsRestoreJsPlugin :: Text -> Text -> SessionId -> ConfirmLogin -> NoodleOS (Html ())
settingsRestoreJsPlugin name hash sessionId _ = do
  requireAdmin sessionId
  plugin <- addedJsPlugin name
  v      <- versionOf name hash
  setJsPlugin plugin { source = v.source }
  jsChanged sessionId Nothing


versionOf :: Text -> Text -> NoodleOS Version
versionOf name hash = do
  versions <- addedJsPlugin name >>= Versions.versionsOf
  maybe (throwIO (HTTPError err404 { errBody = "No such version" })) pure (find ((== hash) . (.hash)) versions)


addedJsPlugin :: Text -> NoodleOS JsPluginSource
addedJsPlugin name = do
  env   <- ask
  added <- readTVarIO env.addedJsPlugins
  maybe (throwIO (HTTPError err404 { errBody = "No such plugin" })) pure (find ((== name) . (.name)) added)


settingsDeleteJsPlugin :: Text -> SessionId -> ConfirmLogin -> NoodleOS (Html ())
settingsDeleteJsPlugin name sessionId _ = do
  requireAdmin sessionId
  changingSettings \env -> modifyTVar env.addedJsPlugins (filter (\p -> p.name /= name))
  Versions.forget name
  jsChanged sessionId Nothing


-- | After a change: answer with the new list of added plugins (or with
-- `main`, the list then swapped in out of band), and have pages load the new scripts.
jsChanged :: SessionId -> Maybe (Html ()) -> NoodleOS (Html ())
jsChanged sessionId main = do
  env <- ask
  added    <- readTVarIO env.addedJsPlugins
  targetId <- firstTargetId sessionId
  oob      <- runUIPartialUpdate sessionId targetId [UpdatePlugins]
  let list = Template.addedJsList added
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


settingsAddTarget :: SessionId -> ConfirmLogin -> Maybe TargetId -> AddTargetForm -> NoodleOS (Html ())
settingsAddTarget sessionId _ shown form = do
  requireAdmin sessionId
  env <- ask
  -- The form has the backend and the settings it asks for (Backend.fields).
  let typ      = form.targetType
      settings = map_fromList [ (k, TString (txt_strip v)) | (k, v) <- form.targetSettings ]
  let open how = how env.backendPlugins typ settings >>= either
        (\e -> throwIO (HTTPError (err400 { errBody = [i|#{e}|] })))
        pure
      signedOut e = case fromException e of
        Just (NoodleOSError SignInNeeded _) -> True
        _                                   -> False
  tgt <- case lookupBackend env.backendPlugins typ of
    Nothing -> throwIO (HTTPError (err400 { errBody = [i|Unknown target type: #{typ}|] }))
    -- One whose files are behind a sign-in is added signed out: clicking it
    -- signs in (NoodleOS.Server.TargetSignIn).
    Just _  -> tryAny (open openTarget) >>= \case
      Right t -> pure t
      Left e | signedOut e -> open openTargetAtStartup
             | otherwise   -> throwIO e

  -- Look before adding: a wrong login, URL or bucket is said now, not on first use.
  reachable <- tryAny do
    storage <- targetStorageOf tgt
    storage.ls (coerce (targetRoot tgt))
  for_ (either Just (const Nothing) reachable) \e -> unless (signedOut e) do
    throwIO (HTTPError (err400 { errBody = [i|Can't reach that target: #{problem e}|] }))

  let tid = getTargetId tgt
  changingSettings \e -> do
    modifyTVar e.targets      ((tid, tgt) :)
    modifyTVar e.addedTargets (tgt :)
  addTargetToAllSessions env tid tgt

  targetsChanged sessionId shown


settingsDeleteTarget :: TargetId -> SessionId -> ConfirmLogin -> Maybe TargetId -> NoodleOS (Html ())
settingsDeleteTarget tid sessionId _ shown = do
  requireAdmin sessionId
  env <- ask
  changingSettings \e -> do
    modifyTVar e.targets      (filter ((/= tid) . fst))
    modifyTVar e.addedTargets (filter ((/= tid) . getTargetId))
    -- What signing in to it made goes too.
    for_ e.backendPlugins \p -> modifyTVar' p.credentials (map_delete (toText tid))
  liftIO ((env.store.collection TargetCredentials).delete (toText tid))
  removeTargetFromAllSessions env tid

  targetsChanged sessionId shown


------------------------------------
-- Appearance
------------------------------------


-- | After a target was added or removed: the list in Settings, and the sidebar besides.
targetsChanged :: SessionId -> Maybe TargetId -> NoodleOS (Html ())
targetsChanged sessionId shown = do
  env        <- ask
  allTargets <- readTVarIO env.targets
  targetId   <- shownTarget sessionId shown
  sideBarOOB <- runUIPartialUpdate sessionId targetId [UpdateSideBar]
  pure (Template.settingsTargetsSection allTargets env.staticTargetIds <> sideBarOOB)


-- | The target the page is showing (it says which), if the session still has
-- it; else where a page that names none lands.
shownTarget :: SessionId -> Maybe TargetId -> NoodleOS TargetId
shownTarget sessionId shown = do
  targets <- withSession sessionId (pure . (.targets))
  case shown of
    Just targetId | map_member targetId targets -> pure targetId
    _                                           -> firstTargetId sessionId


-- | One's own language, for this session. Answers with the page in it (#index),
-- so nothing reloads.
settingsSetLanguage :: SessionId -> ConfirmLogin -> Maybe TargetId -> LanguageForm -> NoodleOS (Html ())
settingsSetLanguage sessionId _ mTargetId form = do
  locale   <- chosenLocale form
  withSession_ sessionId \s -> pure (s { locale }, ())
  shownTarget sessionId mTargetId >>= index sessionId


-- | The language of sessions that begin from now on.
settingsSetDefaultLanguage :: SessionId -> ConfirmLogin -> LanguageForm -> NoodleOS (Html ())
settingsSetDefaultLanguage sessionId _ form = do
  requireAdmin sessionId
  locale <- chosenLocale form
  changingSettings \env -> writeTVar env.locale locale
  pure (Template.defaultLanguageSection locale)


chosenLocale :: LanguageForm -> NoodleOS Locale
chosenLocale form = maybe (throwIO (HTTPError err400 { errBody = "Unknown language" })) pure (Locale.fromCode form.locale)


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
