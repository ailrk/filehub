{-# LANGUAGE PartialTypeSignatures #-}
{-# LANGUAGE NamedFieldPuns #-}
module Filehub.Server.UI.Platform.Desktop
  ( editorModal
  , index
  , view
  , toolBar
  , pluginsDataEl
  )
  where

import Filehub.Prelude
import Data.ClientPath (AbsPath(..))
import Filehub.Locale (Phrase(..), phrase)
import Filehub.Monad (Filehub)
import Filehub.Types (Env(..))
import Control.Monad.Reader (MonadReader(..))
import Filehub.Plugin (StaticPlugin(..), ContextMenuEntry(..), ToolbarEntry(..), DesktopEntry(..), UrlTemplate(..), EntryAction(..), PluginJsFile(..))
import Data.Aeson qualified as Aeson
import Data.ByteString.Lazy (toStrict)
import Filehub.Session (makeStorageForTargetId, makeStorageForTarget, targetRoot, Storage(..), fromClientPathChecked, firstTargetId, withSession)
import Filehub.Server.UI.Platform.Common (sideBar)
import Filehub.Sort (sortFiles)
import Filehub.Server.Util (withQueryParam)
import Filehub.Session.Types (TargetView(..))
import Filehub.Template (TemplateContext(..), runTemplate, makeTemplateContext)
import Filehub.Template.Desktop qualified as Template.Desktop
import Filehub.Types ( SessionId(..), ClientPath)
import Lucid
import Prelude hiding (readFile)
import System.FilePath (takeFileName)
import Target.Types (TargetId, handleTarget, targetHandler, AnyTarget(..), Home)


editorModal :: SessionId -> Maybe TargetId -> Maybe ClientPath -> Maybe TargetId -> Filehub (Html ())
editorModal sessionId mTargetId mClientPath mFileTargetId = do
  env  <- ask
  -- mTargetId = nav target (for template context); mFileTargetId = file's storage target
  navTargetId <- case mTargetId of
    Just tid -> pure tid
    Nothing  -> withSession sessionId \s -> pure (firstTargetId s)
  ctx  <- makeTemplateContext sessionId navTargetId
  (root, storage) <- case mFileTargetId of
    Just tid -> do
      targets <- readTVarIO env.targets
      case lookup tid targets of
        Just anyTarget -> do
          s <- makeStorageForTarget sessionId anyTarget
          pure (targetRoot anyTarget, s)
        Nothing -> do
          s <- makeStorageForTargetId sessionId navTargetId
          pure (ctx.root, s)
    Nothing -> do
      s <- makeStorageForTargetId sessionId navTargetId
      pure (ctx.root, s)
  clientPath   <- withQueryParam mClientPath
  p            <- fromClientPathChecked root clientPath
  file         <- storage.get p
  content      <- storage.read file
  let filename =  coerce takeFileName p
  pure $ runTemplate ctx (Template.Desktop.editorModal (clientPath, filename) content)


index :: SessionId -> TargetId -> Filehub (Html ())
index sessionId targetId = do
  ctx           <- makeTemplateContext sessionId targetId
  sideBar'      <- sideBar sessionId targetId
  view'         <- view sessionId targetId
  toolBar'      <- toolBar sessionId targetId
  let controlPanel' = runTemplate ctx Template.Desktop.controlPanel
  let i18nScript = script_ [type_ "text/javascript"] $
        i18nPayload ctx.readOnly (phrase ctx.locale)
  pure $ runTemplate ctx (Template.Desktop.index (i18nScript <> pluginsDataEl ctx.plugins ctx.pluginJsFiles) sideBar' view' toolBar' controlPanel')


i18nPayload :: Bool -> Phrase -> Text
i18nPayload readOnly p = "window.filehubI18n=" <> obj <> ";"
  where
    obj = "{" <> txt_intercalate ","
      [ kv "delete"              p.contextmenu_delete
      , kv "rename"              p.contextmenu_rename
      , kv "copy"                p.contextmenu_copy
      , kv "cut"                 p.contextmenu_cut
      , kv "download"            p.contextmenu_download
      , kv "details"             p.contextmenu_details
      , kv "edit"                p.contextmenu_edit
      , kv "view"                p.contextmenu_view
      , kv "play"                p.contextmenu_play
      , kv "open"                p.contextmenu_open
      , kv "cancel"              p.contextmenu_cancel
      , kv "selected"            p.contextmenu_selected
      , kv "confirmDelete1"      p.confirm_delete1
      , kv "confirmDeleteLocal"  p.confirm_delete_local
      , kv "modal_file"          p.modal_file
      , kv "modal_folder"        p.modal_folder
      , kv "modal_create"        p.modal_create
      , kv "modal_confirm"       p.modal_confirm
      , kv "modal_readonly"      p.modal_readonly
      , kv "modal_detail"        p.modal_detail
      , kv "detail_filename"     p.detail_filename
      , kv "detail_modified"     p.detail_modified
      , kv "detail_accessed"     p.detail_accessed
      , kv "detail_size"         p.detail_size
      , kv "detail_content_type" p.detail_content_type
      , kv "placeholder_newfile"  p.placeholder_newfile
      , kv "placeholder_newfoler" p.placeholder_newfoler
      , kv "control_panel_dark"  p.control_panel_dark
      , kv "control_panel_light" p.control_panel_light
      , kv "new_file"            p.control_panel_new_file
      , kv "new_folder"          p.control_panel_new_folder
      , kv "upload"              p.control_panel_upload
      , kv "paste"               p.control_panel_paste
      , kv "share"               p.contextmenu_share
      , kv "share_link_indefinite" p.share_link_indefinite
      , kv "share_link_singleuse"  p.share_link_singleuse
      , kv "share_link_expiry"     p.share_link_expiry
      , kv "share_passcode"        p.share_passcode
      , kv "share_create"          p.share_create
      , kv "modal_readonly"        p.modal_readonly
      , "\"readOnly\":" <> if readOnly then "true" else "false"
      ] <> "}"
    kv key val = "\"" <> key <> "\":\"" <> escape val <> "\""
    escape = txt_replace "\t" "\\t" . txt_replace "\r" "\\r" . txt_replace "\n" "\\n" . txt_replace "\"" "\\\"" . txt_replace "\\" "\\\\"


pluginsPayload :: [StaticPlugin] -> Text
pluginsPayload ps = "window.filehubPlugins=" <> arr <> ";"
  where
    arr = "[" <> txt_intercalate "," (map encodePlugin ps) <> "]"
    encodePlugin p =
      "{\"name\":" <> str p.name <>
      ",\"contextMenu\":[" <> txt_intercalate "," (map encodeContextMenu p.contextMenu) <> "]" <>
      ",\"toolbar\":[" <> txt_intercalate "," (map encodeToolbar p.toolbar) <> "]" <>
      ",\"desktop\":[" <> txt_intercalate "," (map encodeDesktop p.desktop) <> "]" <>
      "}"
    encodeToolbar (ToolbarEntry { mime, label, action }) =
      "{\"mime\":" <> str mime <>
      ",\"label\":" <> str label <>
      ",\"action\":" <> encodeAction action <>
      "}"
    encodeDesktop (DesktopEntry { label, icon, action }) =
      "{\"label\":" <> str label <>
      ",\"icon\":" <> str icon <>
      ",\"action\":" <> encodeAction action <>
      "}"
    encodeContextMenu e =
      "{\"mime\":" <> str e.mime <>
      ",\"label\":" <> str e.label <>
      ",\"action\":" <> encodeAction e.action <>
      "}"
    encodeAction (UrlAction (UrlTemplate u)) =
      "{\"type\":\"url\",\"value\":" <> str u <> "}"
    encodeAction (ScriptAction s) =
      "{\"type\":\"script\",\"value\":" <> str s <> "}"
    str t = "\"" <> escape t <> "\""
    escape = txt_replace "\t" "\\t" . txt_replace "\r" "\\r" . txt_replace "\n" "\\n" . txt_replace "\"" "\\\"" . txt_replace "\\" "\\\\"


-- | The plugins for the page: the TOML plugins as data, then each JS plugin
-- file. A file's code is passed to a loader as a string, not inlined: then a
-- syntax error in one file is caught and reported with its name (see
-- js/pluginLog.ts) instead of the browser silently skipping the file.
pluginsDataEl :: [StaticPlugin] -> [PluginJsFile] -> Html ()
pluginsDataEl ps jsFiles =
  div_ [id_ "filehub-plugins"] $ do
    script_ [type_ "text/javascript"] (pluginsPayload ps <> "\n" <> pluginLoader)
    flip traverse_ jsFiles \PluginJsFile { file, source } ->
      script_ [type_ "text/javascript"] case source of
        Right src -> "window.filehub._loadPlugin(" <> jsString file <> "," <> jsString src <> ");"
        Left err  -> "window.filehub._reportPlugin({file:" <> jsString file <> ",phase:'load',message:" <> jsString ("couldn't read the file: " <> err) <> "});"
  where
    -- A JSON string, safe inside <script>: no '<' at all, so no "</script>".
    jsString :: Text -> Text
    jsString = txt_replace "<" "\\u003c" . txt_decode . toStrict . Aeson.encode

-- | Registers plugins, and loads plugin files, keeping their errors until the
-- app takes over reporting (window.filehub._reportPlugin is replaced then).
-- `//# sourceURL` names the file in stack traces, also for later errors.
pluginLoader :: Text
pluginLoader = txt_intercalate "\n"
  [ "(function(){"
  , "var f=window.filehub=window.filehub||{};"
  , "f._jsPlugins=[];f._pluginErrors=f._pluginErrors||[];f._currentPluginFile=null;"
  , "f._reportPlugin=f._reportPlugin||function(e){f._pluginErrors.push(e);};"
  , "f.registerPlugin=function(d){if(d&&typeof d==='object')d._file=f._currentPluginFile;f._jsPlugins.push(d);};"
  , "f._loadPlugin=function(file,src){"
  , "  f._currentPluginFile=file;"
  , "  try{(new Function(src+'\\n//# sourceURL=filehub-plugin/'+file))();}"
  , "  catch(e){f._reportPlugin({file:file,phase:'load',message:e instanceof Error?e.name+': '+e.message:String(e),stack:String(e&&e.stack||'')});}"
  , "  f._currentPluginFile=null;"
  , "};"
  , "})();"
  ]


view :: SessionId -> TargetId -> Filehub (Html ())
view sessionId targetId = do
  ctx@TemplateContext { sortedBy = order, currentTarget = TargetView (AnyTarget tgt) _ } <- makeTemplateContext sessionId targetId
  case handleTarget (AnyTarget tgt) [ targetHandler @Home \_ -> homeCanvas ] of
    Just canvas -> pure $ Template.Desktop.view canvas
    Nothing -> do
      storage <- makeStorageForTargetId sessionId targetId
      table <- do
        files <- sortFiles order <$> storage.lsCwd
        pure $ runTemplate ctx (Template.Desktop.table files)
      pure $ Template.Desktop.view table
  where
    homeCanvas :: Html ()
    homeCanvas = div_ [ id_ "home-canvas", class_ "home-canvas" ] mempty


toolBar :: SessionId -> TargetId -> Filehub (Html ())
toolBar sessionId targetId = do
  ctx@TemplateContext { currentTarget = TargetView (AnyTarget tgt) _ } <- makeTemplateContext sessionId targetId
  case handleTarget (AnyTarget tgt) [ targetHandler @Home \_ -> mempty ] of
    Just empty -> pure empty
    Nothing    -> pure $ runTemplate ctx Template.Desktop.toolBar
