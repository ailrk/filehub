{-# LANGUAGE PartialTypeSignatures #-}
{-# LANGUAGE NamedFieldPuns #-}
module NoodleOS.Server.UI.Platform.Desktop
  ( index
  , view
  , toolBar
  , pluginsDataEl
  )
  where

import NoodleOS.Prelude
import NoodleOS.Locale (Phrase(..), phrase)
import NoodleOS.Monad (NoodleOS)
import NoodleOS.Plugin (StaticPlugin(..), ContextMenuEntry(..), ToolbarEntry(..), DesktopEntry(..), UrlTemplate(..), EntryAction(..), PluginJsFile(..))
import Data.Aeson qualified as Aeson
import Data.ByteString.Lazy (toStrict)
import NoodleOS.Session (lsCurrentDir, withSession, Session(..))
import NoodleOS.Auth.Types (authIdKey)
import NoodleOS.Desktop (documentFor)
import NoodleOS.Server.UI.Platform.Common (sideBar)
import NoodleOS.Sort (sortFiles)
import NoodleOS.Session.Types (TargetView(..))
import NoodleOS.Template (TemplateContext(..), runTemplate, makeTemplateContext)
import NoodleOS.Template.Desktop qualified as Template.Desktop
import NoodleOS.Types (SessionId(..))
import Lucid
import Target.Types (TargetId, handleTarget, targetHandler, AnyTarget(..), Home)


index :: SessionId -> TargetId -> NoodleOS (Html ())
index sessionId targetId = do
  ctx           <- makeTemplateContext sessionId targetId
  sideBar'      <- sideBar sessionId targetId
  view'         <- view sessionId targetId
  toolBar'      <- toolBar sessionId targetId
  let controlPanel' = runTemplate ctx Template.Desktop.controlPanel
  -- Which workspace document this user's desktop is (their own, or a shared
  -- desktop's): the browser keeps each apart. Empty without a login.
  authId   <- withSession sessionId (pure . (.authId))
  document <- maybe (pure "") (fmap authIdKey . documentFor) authId
  let i18nScript = script_ [type_ "text/javascript"] $
        i18nPayload ctx.readOnly ctx.noLogin document (phrase ctx.locale)
  pure $ runTemplate ctx (Template.Desktop.index (i18nScript <> pluginsDataEl ctx.plugins ctx.pluginJsFiles) sideBar' view' toolBar' controlPanel')


i18nPayload :: Bool -> Bool -> Text -> Phrase -> Text
i18nPayload readOnly noLogin document p = "window.noodleosI18n=" <> obj <> ";"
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
      , kv "toggle_sidebar"      p.toggle_sidebar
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
      , kv "editor_save"           p.editor_save
      , kv "editor_saved"          p.editor_saved
      , kv "editor_unsaved"        p.editor_unsaved
      , kv "editor_not_text"       p.editor_not_text
      , kv "confirm_logout"        p.confirm_logout
      , "\"readOnly\":" <> if readOnly then "true" else "false"
      , "\"noLogin\":" <> if noLogin then "true" else "false"
      , kv "workspaceDoc"          document
      ] <> "}"
    kv key val = "\"" <> key <> "\":\"" <> escape val <> "\""
    escape = txt_replace "\t" "\\t" . txt_replace "\r" "\\r" . txt_replace "\n" "\\n" . txt_replace "\"" "\\\"" . txt_replace "\\" "\\\\"


pluginsPayload :: [StaticPlugin] -> Text
pluginsPayload ps = "window.noodleosPlugins=" <> arr <> ";"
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
  div_ [id_ "noodleos-plugins"] $ do
    script_ [type_ "text/javascript"] (pluginsPayload ps <> "\n" <> pluginLoader)
    flip traverse_ jsFiles \PluginJsFile { file, source } ->
      script_ [type_ "text/javascript"] case source of
        Right src -> "window.noodleos._loadPlugin(" <> jsString file <> "," <> jsString src <> ");"
        Left err  -> "window.noodleos._reportPlugin({file:" <> jsString file <> ",phase:'load',message:" <> jsString ("couldn't read the file: " <> err) <> "});"
  where
    -- A JSON string, safe inside <script>: no '<' at all, so no "</script>".
    jsString :: Text -> Text
    jsString = txt_replace "<" "\\u003c" . txt_decode . toStrict . Aeson.encode

-- | Registers plugins, and loads plugin files, keeping their errors until the
-- app takes over reporting (window.noodleos._reportPlugin is replaced then).
-- `//# sourceURL` names the file in stack traces, also for later errors.
pluginLoader :: Text
pluginLoader = txt_intercalate "\n"
  [ "(function(){"
  , "var f=window.noodleos=window.noodleos||{};"
  , "f._jsPlugins=[];f._pluginErrors=f._pluginErrors||[];f._currentPluginFile=null;"
  , "f._reportPlugin=f._reportPlugin||function(e){f._pluginErrors.push(e);};"
  , "f.registerPlugin=function(d){if(d&&typeof d==='object')d._file=f._currentPluginFile;f._jsPlugins.push(d);};"
  , "f._loadPlugin=function(file,src){"
  , "  f._currentPluginFile=file;"
  , "  try{(new Function(src+'\\n//# sourceURL=noodleos-plugin/'+file))();}"
  , "  catch(e){f._reportPlugin({file:file,phase:'load',message:e instanceof Error?e.name+': '+e.message:String(e),stack:String(e&&e.stack||'')});}"
  , "  f._currentPluginFile=null;"
  , "};"
  , "})();"
  ]


view :: SessionId -> TargetId -> NoodleOS (Html ())
view sessionId targetId = do
  ctx@TemplateContext { sortedBy = order, currentTarget = TargetView (AnyTarget tgt) _ } <- makeTemplateContext sessionId targetId
  case handleTarget (AnyTarget tgt) [ targetHandler @Home \_ -> homeCanvas ] of
    Just canvas -> pure $ Template.Desktop.view canvas
    Nothing -> do
      table <- do
        files <- sortFiles order <$> lsCurrentDir ctx.currentTarget
        pure $ runTemplate ctx (Template.Desktop.table files)
      pure $ Template.Desktop.view table
  where
    homeCanvas :: Html ()
    homeCanvas = div_ [ id_ "home-canvas", class_ "home-canvas" ] mempty


toolBar :: SessionId -> TargetId -> NoodleOS (Html ())
toolBar sessionId targetId = do
  ctx@TemplateContext { currentTarget = TargetView (AnyTarget tgt) _ } <- makeTemplateContext sessionId targetId
  case handleTarget (AnyTarget tgt) [ targetHandler @Home \_ -> mempty ] of
    Just empty -> pure empty
    Nothing    -> pure $ runTemplate ctx Template.Desktop.toolBar
