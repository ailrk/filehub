module NoodleOS.Plugin
  ( StaticPlugin(..)
  , ContextMenuEntry(..)
  , ViewerEntry(..)
  , ToolbarEntry(..)
  , DesktopEntry(..)
  , PluginJsFile(..)
  , JsPluginSource(..)
  , addedJsKey
  , addedJsFile
  , jsPluginToTable
  , decodeJsPlugin
  , jsPluginHint
  , UrlTemplate(..)
  , EntryAction(..)
  , StaticPlugins(..)
  , serializePlugins
  , parsePlugins
  , pluginHint
  , decodePlugin
  , pluginToTable
  ) where

import NoodleOS.Prelude
import Data.Char (isAlphaNum, toLower)
import Data.Map.Strict qualified as Map
import Text.Toml (TomlTable, TomlValue(..))
import Text.Toml qualified as Toml


newtype UrlTemplate = UrlTemplate { unUrlTemplate :: Text }
  deriving (Show, Eq)

data EntryAction
  = UrlAction  UrlTemplate
  | ScriptAction Text
  deriving (Show, Eq)

data ContextMenuEntry = ContextMenuEntry
  { mime   :: Text
  , label  :: Text
  , action :: EntryAction
  } deriving (Show, Eq)

data ViewerEntry = ViewerEntry
  { mime   :: Text
  , action :: EntryAction
  } deriving (Show, Eq)

data ToolbarEntry = ToolbarEntry
  { mime   :: Text
  , label  :: Text
  , action :: EntryAction
  } deriving (Show, Eq)

-- | A JS plugin file, read at startup. A file that couldn't be read keeps
-- the reason, so the page can report it instead of the server refusing to start.
data PluginJsFile = PluginJsFile
  { file   :: Text                 -- ^ its name, for messages
  , source :: Either Text Text     -- ^ the code, or why it couldn't be read
  } deriving (Show, Eq)

-- | JavaScript added in Settings (a plugin_js file's counterpart), kept in the
-- state file; in an export, a [[js_plugin]] with its name and source.
data JsPluginSource = JsPluginSource
  { name   :: Text
  , source :: Text
  } deriving (Show, Eq)

-- | How pages name it: "added/<name>", so its errors and plugins say where they come from.
addedJsKey :: Text -> Text
addedJsKey n = "added/" <> txt_map (\c -> if isAlphaNum c then toLower c else '-') n

-- | Loaded by pages like a plugin_js file.
addedJsFile :: JsPluginSource -> PluginJsFile
addedJsFile p = PluginJsFile { file = addedJsKey p.name, source = Right p.source }

-- | A starting point for a new JavaScript plugin.
jsPluginHint :: Text
jsPluginHint = txt_unlines
  [ "// A JavaScript plugin. It runs in the browser of everyone who opens noodleOS."
  , "// See \"JavaScript plugins\" in the README for what a plugin can add."
  , "window.noodleos.registerPlugin({"
  , "  name: 'Hello',"
  , "  description: 'Says hello from the menu of an empty spot.',"
  , "  contextMenu: [{"
  , "    mime: '',"
  , "    label: 'Say hello',"
  , "    script: (_params, ui) => ui.notify('Hello!'),"
  , "  }],"
  , "});"
  ]

jsPluginToTable :: JsPluginSource -> TomlTable
jsPluginToTable p = Map.fromList [ ("name", TString p.name), ("source", TString p.source) ]

decodeJsPlugin :: TomlTable -> Either Toml.TomlError JsPluginSource
decodeJsPlugin tbl = JsPluginSource <$> Toml.getText "name" tbl <*> Toml.getText "source" tbl


-- | A desktop tool: an icon on the Home desktop that launches the plugin.
data DesktopEntry = DesktopEntry
  { label  :: Text
  , icon   :: Text   -- ^ boxicons class, e.g. "bx-wrench"
  , action :: EntryAction
  } deriving (Show, Eq)

data StaticPlugin = StaticPlugin
  { name        :: Text
  , description :: Maybe Text      -- ^ what it is, shown in Settings → Plugins
  , contextMenu :: [ContextMenuEntry]
  , viewer      :: [ViewerEntry]
  , toolbar     :: [ToolbarEntry]
  , desktop     :: [DesktopEntry]
  } deriving (Show, Eq)

newtype StaticPlugins = StaticPlugins { unStaticPlugins :: [StaticPlugin] }
  deriving newtype (Semigroup, Monoid)
  deriving (Show, Eq)


serializePlugins :: [StaticPlugin] -> Text
serializePlugins [] = ""
serializePlugins ps = Toml.encode (Map.fromList [("plugin", TArrayOfTables (map pluginToTable ps))])


parsePlugins :: Text -> Either Text [StaticPlugin]
parsePlugins t
  | txt_null (txt_strip t) = Right []
  | otherwise = case Toml.parse t of
      Left (Toml.TomlError e) -> Left e
      Right root ->
        case Toml.getArrayOfTables "plugin" root of
          Left (Toml.TomlError e) -> Left e
          Right tbls ->
            case traverse decodePlugin tbls of
              Left (Toml.TomlError e) -> Left e
              Right ps               -> Right ps


pluginHint :: Text
pluginHint = txt_unlines
  [ "# Define plugins in TOML. Each plugin is a [[plugin]] table."
  , "#"
  , "# [[plugin]]"
  , "# name = \"My Plugin\""
  , "# description = \"What it is, shown in Settings → Plugins\""
  , "#"
  , "# [[plugin.context_menu]]"
  , "# mime  = \"image\""
  , "# label = \"Open in viewer\""
  , "# url   = \"https://example.com?path={file_path}\""
  , "#"
  , "# [[plugin.context_menu]]"
  , "# mime  = \"text\""
  , "# label = \"Copy path\""
  , "# script = \"\"\""
  , "#   function run({ filePath, fileName, mimeType }, ui) {"
  , "#     const win = ui.window({ title: fileName });"
  , "#     win.body.textContent = filePath;"
  , "#     win.show();"
  , "#   }"
  , "# \"\"\""
  , "#"
  , "# [[plugin.viewer]]"
  , "# mime  = \"text/plain\""
  , "# url   = \"https://example.com?file={file_path}\""
  , "#"
  , "# [[plugin.toolbar]]"
  , "# mime  = \"image\""
  , "# label = \"Edit in Photopea\""
  , "# url   = \"https://www.photopea.com#src={share_url}\""
  , "#"
  , "# An empty mime (mime = \"\") puts the entry in the menu of an empty spot, not of files."
  , "#"
  , "# [[plugin.desktop]]"
  , "# label  = \"My Tool\""
  , "# icon   = \"bx-wrench\""
  , "# script = \"function run(_, ui) { ui.window({ title: 'My Tool' }).show(); }\""
  , "#"
  , "# URL placeholders:  {file_path}  {file_name}  {mime_type}  {share_url}"
  , "# Script: define function run({ filePath, fileName, mimeType }, ui) { ... }"
  , "#   ui.window({ title })    →  { body: HTMLElement, show(), close() }"
  , "#   ui.notify(msg, kind)    →  balloon ('info' or 'error')"
  , "#   ui.fetch(path, opts)    →  fetch() scoped to this server"
  , "#   ui.selectedFiles()      →  string[] of currently selected paths"
  , "#   ui.refresh()            →  reload the file list"
  ]


------------------------------------------------------------
-- Encode

pluginToTable :: StaticPlugin -> TomlTable
pluginToTable p = Map.fromList $
  [ ("name", TString p.name) ]
  ++ [ ("description", TString d) | Just d <- [p.description] ] ++
  [ ("context_menu", TArrayOfTables (map contextMenuToTable p.contextMenu))
  , ("viewer",       TArrayOfTables (map viewerToTable p.viewer))
  , ("toolbar",      TArrayOfTables (map toolbarToTable p.toolbar))
  , ("desktop",      TArrayOfTables (map desktopToTable p.desktop))
  ]

contextMenuToTable :: ContextMenuEntry -> TomlTable
contextMenuToTable e = Map.fromList $
  [ ("mime",  TString e.mime)
  , ("label", TString e.label)
  ] ++ actionFields e.action

desktopToTable :: DesktopEntry -> TomlTable
desktopToTable e = Map.fromList $
  [ ("label", TString e.label)
  , ("icon",  TString e.icon)
  ] ++ actionFields e.action

viewerToTable :: ViewerEntry -> TomlTable
viewerToTable e = Map.fromList $
  ("mime", TString e.mime) : actionFields e.action

toolbarToTable :: ToolbarEntry -> TomlTable
toolbarToTable e = Map.fromList $
  [ ("mime",  TString e.mime)
  , ("label", TString e.label)
  ] ++ actionFields e.action

actionFields :: EntryAction -> [(Text, TomlValue)]
actionFields (UrlAction (UrlTemplate u)) = [("url",    TString u)]
actionFields (ScriptAction s)            = [("script", TString s)]


------------------------------------------------------------
-- Decode

decodePlugin :: TomlTable -> Either Toml.TomlError StaticPlugin
decodePlugin tbl = do
  name        <- Toml.getText "name" tbl
  description <- Toml.getOptText "description" tbl
  cmTbls      <- Toml.getArrayOfTables "context_menu" tbl
  viewerTbls  <- Toml.getArrayOfTables "viewer" tbl
  toolbarTbls <- Toml.getArrayOfTables "toolbar" tbl
  desktopTbls <- Toml.getArrayOfTables "desktop" tbl
  contextMenu <- traverse decodeContextMenu cmTbls
  viewer      <- traverse decodeViewer viewerTbls
  toolbar     <- traverse decodeToolbar toolbarTbls
  desktop     <- traverse decodeDesktop desktopTbls
  pure StaticPlugin { name = name, description = description, contextMenu = contextMenu, viewer = viewer, toolbar = toolbar, desktop = desktop }

decodeDesktop :: TomlTable -> Either Toml.TomlError DesktopEntry
decodeDesktop tbl = do
  label  <- Toml.getText "label" tbl
  icon   <- fromMaybe "bx-wrench" <$> Toml.getOptText "icon" tbl
  action <- decodeAction tbl
  pure DesktopEntry { label = label, icon = icon, action = action }

decodeContextMenu :: TomlTable -> Either Toml.TomlError ContextMenuEntry
decodeContextMenu tbl = do
  mime   <- Toml.getText "mime"  tbl
  label  <- Toml.getText "label" tbl
  action <- decodeAction tbl
  pure ContextMenuEntry { mime = mime, label = label, action = action }

decodeViewer :: TomlTable -> Either Toml.TomlError ViewerEntry
decodeViewer tbl = do
  mime   <- Toml.getText "mime" tbl
  action <- decodeAction tbl
  pure ViewerEntry { mime = mime, action = action }

decodeToolbar :: TomlTable -> Either Toml.TomlError ToolbarEntry
decodeToolbar tbl = do
  mime   <- Toml.getText "mime"  tbl
  label  <- Toml.getText "label" tbl
  action <- decodeAction tbl
  pure ToolbarEntry { mime = mime, label = label, action = action }

decodeAction :: TomlTable -> Either Toml.TomlError EntryAction
decodeAction tbl =
  case (Toml.getOptText "url" tbl, Toml.getOptText "script" tbl) of
    (Right (Just u), _)         -> Right (UrlAction (UrlTemplate u))
    (_, Right (Just s))         -> Right (ScriptAction s)
    (Left e, _)                 -> Left e
    (_, Left e)                 -> Left e
    (Right Nothing, Right Nothing) ->
      Left (Toml.TomlError "entry must have url or script")
