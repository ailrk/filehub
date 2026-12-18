-- | Plugins: JavaScript that pages run (README: "Plugins"). They come from
-- files named in the config (plugin_js), and from code added in Settings.
module NoodleOS.Plugin
  ( PluginJsFile(..)
  , JsPluginSource(..)
  , addedJsKey
  , addedJsFile
  , jsPluginToTable
  , decodeJsPlugin
  , jsPluginHint
  ) where

import NoodleOS.Prelude
import Data.Char (isAlphaNum, toLower)
import Data.Map.Strict qualified as Map
import Text.Toml (TomlTable, TomlValue(..))
import Text.Toml qualified as Toml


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
