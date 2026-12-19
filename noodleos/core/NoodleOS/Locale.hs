{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TemplateHaskell #-}
-- |
-- Maintainer  :  jimmy@ailrk.com
-- Copyright   :  (c) 2025-present Jinyang yao
--
-- The languages the interface comes in, and its text in each.
--
-- Text is written in English where it's used, and `say` gives it in a
-- language: the translations are in "data/messages", a file a language,
-- keyed by the English. The `Phrase` record names the phrases the older
-- templates use; it's made of the same translations.
module NoodleOS.Locale (Locale(..), code, fromCode, name, Phrase(..), phrase, say, messages) where

import NoodleOS.Prelude
import Data.Aeson qualified as Aeson
import Data.FileEmbed qualified as FileEmbed
import System.FilePath (takeBaseName)
import Web.HttpApiData (ToHttpApiData(..), FromHttpApiData(..))


data Locale = EN | ZH_CN | ZH_TW | ZH_HK | JA | ES | FR | DE | KO | RU | PT | IT
  deriving (Eq, Enum, Bounded)


-- | How a language is written down: in the config, in URLs, as its file in data/messages.
code :: Locale -> Text
code = \case
  EN    -> "en"
  ZH_CN -> "zh_cn"
  ZH_TW -> "zh_tw"
  ZH_HK -> "zh_hk"
  JA    -> "ja"
  ES    -> "es"
  FR    -> "fr"
  DE    -> "de"
  KO    -> "ko"
  RU    -> "ru"
  PT    -> "pt"
  IT    -> "it"


fromCode :: Text -> Maybe Locale
fromCode t = find ((== t) . code) [minBound .. maxBound]


-- | The language's name, in the language itself.
name :: Locale -> Text
name = \case
  EN    -> "English"
  ZH_CN -> "简体中文"
  ZH_TW -> "繁體中文 (TW)"
  ZH_HK -> "繁體中文 (HK)"
  JA    -> "日本語"
  ES    -> "Español"
  FR    -> "Français"
  DE    -> "Deutsch"
  KO    -> "한국어"
  RU    -> "Русский"
  PT    -> "Português"
  IT    -> "Italiano"


instance Show Locale where
  show = txt_unpack . code


-- | Anything unknown reads as English.
instance Read Locale where
  readsPrec _ s = [(fromMaybe EN (fromCode (txt_pack s)), "")]


data Phrase = Phrase
  { target_filesystem        :: Text
  , target_s3                :: Text
  , toggle_sidebar           :: Text
  , contextmenu_open         :: Text
  , contextmenu_play         :: Text
  , contextmenu_view         :: Text
  , contextmenu_edit         :: Text
  , contextmenu_rename       :: Text
  , contextmenu_download     :: Text
  , contextmenu_delete       :: Text
  , contextmenu_delete_local :: Text
  , contextmenu_details      :: Text
  , contextmenu_selected     :: Text
  , contextmenu_copy         :: Text
  , contextmenu_cut          :: Text
  , contextmenu_cancel       :: Text
  , search_as_you_type       :: Text
  , control_panel_list       :: Text
  , control_panel_grid       :: Text
  , control_panel_light      :: Text
  , control_panel_dark       :: Text
  , control_panel_new        :: Text
  , control_panel_new_folder :: Text
  , control_panel_new_file   :: Text
  , control_panel_upload     :: Text
  , control_panel_copy       :: Text
  , control_panel_cut        :: Text
  , control_panel_paste      :: Text
  , control_panel_delete     :: Text
  , control_panel_cancel     :: Text
  , control_panel_logout     :: Text
  , control_panel_scroll2top :: Text
  , control_panel_language   :: Text
  , sort_name                :: Text
  , sort_modified            :: Text
  , sort_size                :: Text
  , login_button             :: Text
  , login_or                 :: Text
  , login_username           :: Text
  , login_password           :: Text
  , login_error              :: Text
  , detail_filename          :: Text
  , detail_modified          :: Text
  , detail_accessed          :: Text
  , detail_size              :: Text
  , detail_content_type      :: Text
  , modal_detail             :: Text
  , modal_file               :: Text
  , modal_folder             :: Text
  , modal_create             :: Text
  , modal_edit               :: Text
  , modal_readonly           :: Text
  , modal_confirm            :: Text
  , placeholder_newfile      :: Text
  , placeholder_newfoler     :: Text
  , placeholder_empty_file   :: Text
  , placeholder_filename     :: Text
  , confirm_logout           :: Text
  , confirm_save_edit        :: Text
  , confirm_delete1          :: Text
  , confirm_delete_local     :: Text
  , confirm_delete_all       :: Text
  , contextmenu_share        :: Text
  , share_link_indefinite    :: Text
  , share_link_singleuse     :: Text
  , share_link_expiry        :: Text
  , share_passcode           :: Text
  , share_create             :: Text
  , control_panel_share_links :: Text
  , history_title            :: Text
  , history_empty            :: Text
  , history_col_time         :: Text
  , history_col_op           :: Text
  , history_col_target       :: Text
  , history_col_details      :: Text
  , history_col_status       :: Text
  , history_ok               :: Text
  , history_fail             :: Text
  , history_items            :: Text
  , history_op_rename        :: Text
  , history_op_new_file      :: Text
  , history_op_new_folder    :: Text
  , history_op_move          :: Text
  , history_op_delete        :: Text
  , history_op_upload        :: Text
  , history_op_save          :: Text
  , history_op_copy          :: Text
  , history_op_paste         :: Text
  , history_op_cut           :: Text
  , history_op_share         :: Text
  , history_op_revoke_link   :: Text
  , folder_empty             :: Text
  , editor_save              :: Text
  , editor_saved             :: Text
  , editor_unsaved           :: Text
  , editor_not_text          :: Text
  }
  deriving (Show)


instance ToHttpApiData Locale where
  toUrlPiece = code


instance FromHttpApiData Locale where
  parseUrlPiece = maybe (Left "unknown locale") pure . fromCode


-- | The phrases the templates name, in a language: each from its English (`say`).
phrase :: Locale -> Phrase
phrase locale = Phrase
  { target_filesystem         = s "FileSystem"
  , target_s3                 = s "S3"
  , toggle_sidebar            = s "Toggle Sidebar"
  , contextmenu_open          = s "Open"
  , contextmenu_play          = s "Play"
  , contextmenu_view          = s "View"
  , contextmenu_edit          = s "Edit"
  , contextmenu_rename        = s "Rename"
  , contextmenu_download      = s "Download"
  , contextmenu_delete        = s "Delete"
  , contextmenu_delete_local  = s "Delete (Only Current folder)"
  , contextmenu_details       = s "Details"
  , contextmenu_selected      = s "Selected"
  , contextmenu_copy          = s "Copy"
  , contextmenu_cut           = s "Cut"
  , contextmenu_cancel        = s "Cancel"
  , search_as_you_type        = s "Search as you type"
  , control_panel_list        = s "List"
  , control_panel_grid        = s "Grid"
  , control_panel_light       = s "Light"
  , control_panel_dark        = s "Dark"
  , control_panel_new         = s "New"
  , control_panel_new_folder  = s "New folder"
  , control_panel_new_file    = s "New file"
  , control_panel_upload      = s "Upload"
  , control_panel_copy        = s "Copy"
  , control_panel_cut         = s "Cut"
  , control_panel_paste       = s "Paste"
  , control_panel_delete      = s "Delete"
  , control_panel_cancel      = s "Cancel"
  , control_panel_logout      = s "Log out"
  , control_panel_scroll2top  = s "Scroll to top"
  , control_panel_language    = s "Language"
  , sort_name                 = s "Name"
  , sort_modified             = s "Modified"
  , sort_size                 = s "Size"
  , login_button              = s "Login"
  , login_or                  = s "or"
  , login_username            = s "Username"
  , login_password            = s "Password"
  , login_error               = s "Incorrect username or password"
  , detail_filename           = s "Filename"
  , detail_modified           = s "Modified"
  , detail_accessed           = s "Accessed"
  , detail_size               = s "Size"
  , detail_content_type       = s "Content Type"
  , modal_detail              = s "Detail"
  , modal_file                = s "File"
  , modal_folder              = s "Folder"
  , modal_create              = s "Create"
  , modal_edit                = s "Edit"
  , modal_readonly            = s "Read-only"
  , modal_confirm             = s "Confirm"
  , placeholder_newfile       = s "New file name"
  , placeholder_newfoler      = s "New folder name"
  , placeholder_empty_file    = s "Empty file"
  , placeholder_filename      = s "File name"
  , confirm_logout            = s "Logout?"
  , confirm_save_edit         = s "Save the edit of {}?"
  , confirm_delete1           = s "Are you sure about deleting {}?"
  , confirm_delete_local      = s "Are you sure about deleting {} files?\\n\\n (Only selected files in the current directory will be deleted)"
  , confirm_delete_all        = s "Are you sure about deleting selected files?\\n\\n  (All selected files will be deleted)"
  , contextmenu_share         = s "Share"
  , share_link_indefinite     = s "Indefinite"
  , share_link_singleuse      = s "Single use"
  , share_link_expiry         = s "Expires after"
  , share_passcode            = s "Passcode (optional)"
  , share_create              = s "Create link"
  , control_panel_share_links = s "Shared Links"
  , history_title             = s "History"
  , history_empty             = s "No operations recorded yet."
  , history_col_time          = s "Time"
  , history_col_op            = s "Operation"
  , history_col_target        = s "Storage"
  , history_col_details       = s "Details"
  , history_col_status        = s "Status"
  , history_ok                = s "ok"
  , history_fail              = s "fail"
  , history_items             = s "item(s)"
  , history_op_rename         = s "Rename"
  , history_op_new_file       = s "New file"
  , history_op_new_folder     = s "New folder"
  , history_op_move           = s "Move"
  , history_op_delete         = s "Delete"
  , history_op_upload         = s "Upload"
  , history_op_save           = s "Save"
  , history_op_copy           = s "Copy"
  , history_op_paste          = s "Paste"
  , history_op_cut            = s "Cut"
  , history_op_share          = s "Share"
  , history_op_revoke_link    = s "Revoke link"
  , folder_empty              = s "This folder is empty"
  , editor_save               = s "Save"
  , editor_saved              = s "Saved"
  , editor_unsaved            = s "Unsaved changes"
  , editor_not_text           = s "This file isn't text, so it can't be edited here."
  }
  where s = say locale


-- | A piece of the interface's text, in a language: the text is written in
-- English where it's used, and looked up here by what it says. A language
-- that doesn't have it shows the English.
--
-- The translations are data/messages/<language>.json: { "English": "…" }.
-- Text with something to fill in says where in braces ("Delete {name}?"):
-- whoever asks for it fills it in.
say :: Locale -> Text -> Text
say locale english = map_findWithDefault english english (messages locale)


-- | Every translation a language has (English has none: it's what's written).
messages :: Locale -> Map Text Text
messages locale = map_findWithDefault map_empty (code locale) catalogue


-- | The translations, read once.
catalogue :: Map Text (Map Text Text)
catalogue = map_fromList
  [ (txt_pack (takeBaseName file), table)
  | (file, bytes) <- $(FileEmbed.makeRelativeToProject "data/messages" >>= FileEmbed.embedDir)
  , Just table <- [Aeson.decodeStrict bytes]
  ]
