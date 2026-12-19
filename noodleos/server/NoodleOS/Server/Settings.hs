{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE LambdaCase #-}
module NoodleOS.Server.Settings
  ( settingsPanel
  , settingsExport
  , settingsAddJsPlugin
  , settingsUpdateJsPlugin
  , settingsDeleteJsPlugin
  , pluginScripts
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
import UnliftIO (tryAny, fromException, displayException)
import NoodleOS.Server.Handler (ConfirmLogin)
import NoodleOS.Locale (Locale)
import NoodleOS.Locale qualified as Locale
import NoodleOS.Monad (NoodleOS)
import NoodleOS.Plugin qualified as Plugin
import NoodleOS.Plugin (JsPluginSource(..))
import NoodleOS.Plugin.Versions (Version(..))
import NoodleOS.Plugin.Versions qualified as Versions
import NoodleOS.Plugin.Added qualified as Added
import NoodleOS.Server.UI.Render (index, runUIPartialUpdate, UIPartialUpdate(..))
import NoodleOS.Session (withSession, withSession_, firstTargetId, targetStorageOf, Storage(..), requireAdmin, sessionIsAdmin)
import NoodleOS.Types
import NoodleOS.Settings (changingSettings)
import NoodleOS.Targets qualified as Targets
import Lucid (Html, with, term)
import Servant (err400, err404, err409, errBody)
import Data.Aeson (Value, object, withObject, (.:), (.=))
import Data.Aeson.Types (parseEither)
import NoodleOS.Server.Util (badRequest, inLanguageOf, inDefaultLanguage)
import NoodleOS.Backend (allBackends, lookupBackend, openTarget, openTargetAtStartup, targetRoot)
import NoodleOS.Target.Types (TargetId)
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
  inLanguageOf sessionId $ Template.settingsPanel admin profile (map (.file) env.pluginJsFiles) addedJs (allBackends env.backendPlugins)
    allTargets env.staticTargetIds ownLocale defaultLocale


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
  added <- Added.added
  let name = txt_strip form.jsName
  case checkJsPlugin added Nothing name form.jsSource of
    Just err -> inLanguageOf sessionId (Template.addPluginForm (Just err) name form.jsSource)
    Nothing  -> do
      Added.add JsPluginSource { name = name, source = form.jsSource }
      inLanguageOf sessionId Template.addPluginClosed >>= addedList sessionId . Just


-- | New code for a plugin, from an editor. The editor says which code it
-- started from (`base`, its hash): if the plugin has other code by now,
-- someone else saved meanwhile, and this is refused instead of undoing that.
-- Answers with the new code's hash.
settingsUpdateJsPlugin :: Text -> SessionId -> ConfirmLogin -> Value -> NoodleOS Value
settingsUpdateJsPlugin name sessionId _ body = do
  requireAdmin sessionId
  plugin <- addedJsPlugin name
  (base, source) <- either (const (badRequest "Bad request")) pure
    (parseEither (withObject "code" \o -> (,) <$> o .: "base" <*> o .: "source") body)
  when (base /= Versions.hashOf plugin.source) do
    throwIO (HTTPError err409 { errBody = "It was saved by someone else since you opened it: open it again to see how it is now." })
  added <- Added.added
  for_ (checkJsPlugin added (Just name) name source) (badRequest . txt_unpack)
  Added.replace plugin { source }
  pure (object [ "hash" .= Versions.hashOf source ])


-- | The codes a plugin has had, newest first: drawn when its card's
-- "Versions" is opened.
settingsJsPluginVersions :: Text -> SessionId -> ConfirmLogin -> NoodleOS (Html ())
settingsJsPluginVersions name sessionId _ = do
  requireAdmin sessionId
  plugin <- addedJsPlugin name
  Versions.versionsOf plugin >>= \versions -> inLanguageOf sessionId (Template.jsPluginVersions name versions)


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
  Added.replace plugin { source = v.source }
  addedList sessionId Nothing


versionOf :: Text -> Text -> NoodleOS Version
versionOf name hash = do
  versions <- addedJsPlugin name >>= Versions.versionsOf
  maybe (throwIO (HTTPError err404 { errBody = "No such version" })) pure (find ((== hash) . (.hash)) versions)


addedJsPlugin :: Text -> NoodleOS JsPluginSource
addedJsPlugin name = Added.find name >>= maybe (throwIO (HTTPError err404 { errBody = "No such plugin" })) pure


settingsDeleteJsPlugin :: Text -> SessionId -> ConfirmLogin -> NoodleOS (Html ())
settingsDeleteJsPlugin name sessionId _ = do
  requireAdmin sessionId
  Added.remove name
  addedList sessionId Nothing


-- | The plugins pages run, as they are now, to swap in: a page asks when
-- it's told they changed.
pluginScripts :: SessionId -> ConfirmLogin -> NoodleOS (Html ())
pluginScripts sessionId _ = do
  targetId <- firstTargetId sessionId
  runUIPartialUpdate sessionId targetId [UpdatePlugins]


-- | After a change: the new list of added plugins (or `main`, the list then
-- swapped in out of band). Pages load the plugins again when told the list
-- changed (NoodleOS.Plugin.Added): this page too.
addedList :: SessionId -> Maybe (Html ()) -> NoodleOS (Html ())
addedList sessionId main = do
  list <- Added.added >>= \added -> inLanguageOf sessionId (Template.addedJsList added)
  pure $ case main of
    Nothing   -> list
    Just body -> body <> (list `with` [term "hx-swap-oob" "true"])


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
    Nothing -> throwIO (HTTPError (err400 { errBody = [i|Unknown kind of storage: #{typ}|] }))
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
    throwIO (HTTPError (err400 { errBody = [i|Can't reach that storage: #{problem e}|] }))

  added <- Targets.add tgt
  unless added do
    throwIO (HTTPError (err409 { errBody = "That storage is already here." }))
  targetsChanged sessionId shown


settingsDeleteTarget :: TargetId -> SessionId -> ConfirmLogin -> Maybe TargetId -> NoodleOS (Html ())
settingsDeleteTarget tid sessionId _ shown = do
  requireAdmin sessionId
  Targets.remove tid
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
  (<> sideBarOOB) <$> inLanguageOf sessionId (Template.settingsTargetsSection allTargets env.staticTargetIds)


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
  inLanguageOf sessionId (Template.defaultLanguageSection locale)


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



------------------------------------
-- Helpers
------------------------------------
