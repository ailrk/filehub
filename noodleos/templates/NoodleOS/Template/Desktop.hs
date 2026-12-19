{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE CPP #-}
{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}
module NoodleOS.Template.Desktop
  ( index
  , controlPanel
  , view
  , toolBar
  , entry
  , entries
  , thumbnail
  , table
  )
  where

import NoodleOS.Prelude
import NoodleOS.Location (Location)
import NoodleOS.Location qualified as Location
import Control.Monad.Reader (asks, MonadReader (..))
import Data.ClientPath (ClientPath(..), AbsPath (..))
import Data.ClientPath (ClientPathView(..), AsClientPathView (..))
import Data.File (File(..), FileType(..), FileInfo, IsLink (..))
import Data.File qualified as File
import NoodleOS.Locale (Phrase (..), phrase)
import NoodleOS.Routes (Api(..))
import NoodleOS.Session (TargetView(..), Layout(..), Selected(..), selectedElem)
import NoodleOS.Template (Template, TemplateContext(..), runTemplate)
import NoodleOS.Template.Htmx (asHtmx)
import NoodleOS.Template.Common
  ( viewId, searchBar, tableId
  , fileNameElement, sizeElement, modifiedDateElement
  , sortIconName, sortIconMTime, sortIconSize, sortByText
  )
import NoodleOS.Template.Common qualified as Template
import Lucid
import Lucid.Htmx (hxGet, hxEncoding, hxPost, hxTrigger, Trigger (..), hxDelete, hxConfirm)
import Network.Mime.Extended (isMime)
import System.FilePath (takeFileName)
import NoodleOS.Target.Types (TargetId, Home, handleTarget, targetHandler)
import NoodleOS.Target.Types qualified as Target


------------------------------------
-- helpers
------------------------------------


fileType :: FileInfo -> Text
fileType file = case file.content of
  Dir     -> "dir"
  Regular
    | file.mimetype `isMime` "image"           -> "image"
    | file.mimetype `isMime` "video"           -> "video"
    | file.mimetype `isMime` "audio"           -> "audio"
    | file.mimetype `isMime` "application/pdf" -> "pdf"
    | file.mimetype `isMime` "text"            -> "text"
    | otherwise                                -> "file"



------------------------------------
-- components
------------------------------------


index :: Html ()
      -> Html ()
      -> Html ()
      -> Html ()
      -> Html ()
      -> Template (Html ())
index i18nScript sideBar' view' toolBar' controlPanel' = do
  sidebarCollapsed <- asks (.sidebarCollapsed)
  pure do
    div_ [ id_ "index" ] do
      i18nScript
      sideBar'
      controlPanel'
      toolBar'
      view'
      `with`
      if sidebarCollapsed
         then [ class_ "sidebar-collapsed " ]
         else []


-- | `at`: the folder it shows (none on Home), for the page to know (js/liveFolder.ts).
view :: Maybe Location -> Html () -> Html ()
view at table' = do
  div_ ([ id_ viewId ] <> [ data_ "at" (Location.toText l) | Just l <- [at] ]) do
    table'


toolBar :: Template (Html ())
toolBar = do
  pathBreadcrumb' <- Template.pathBreadcrumb
  searchBar' <- searchBar
  pure do
    div_ [ id_ "tool-bar" ] do
      pathBreadcrumb'
      searchBar'


-- | The control panel: actions on files, so the Home desktop has none. The
-- sidebar and theme toggles, and logout, are on the taskbar (js/hdesktop/workspace.ts).
controlPanel :: Template (Html ())
controlPanel = do
  TargetView { target } <- asks (.currentTarget)
  case handleTarget target [ targetHandler @Home \_ -> () ] of
    Just () -> homeControlPanel
    Nothing -> fileControlPanel


homeControlPanel :: Template (Html ())
homeControlPanel = pure mempty


fileControlPanel :: Template (Html ())
fileControlPanel = join do
  Template.controlPanel
    <$> pure mempty
    <*> newBtn
    <*> uploadBtn
    <*> copyBtn
    <*> cutBtn
    <*> pasteBtn
    <*> deleteBtn
    <*> cancelBtn
    <*> pure mempty   -- theme: on the taskbar
    <*> pure mempty   -- logout: on the taskbar
    <*> (Just <$> sortBtn)
    <*> pure Nothing  -- sidebar: on the taskbar
    <*> (Just <$> layoutBtn)
    <*> pure Nothing
    <*> (Just <$> shareLinksBtn)
    <*> pure Nothing  -- history: a tab of Settings
    <*> pure Nothing
    <*> pure Nothing


-- | "New": a folder, a file, or files from this computer (the menu is
-- showNewMenu in js/hdesktop/contextmenu.ts; an empty spot's menu has the same).
-- The one control with its name on it: it's where making things starts.
newBtn :: Template (Html ())
newBtn = do
  Phrase { control_panel_new } <- phrase <$> asks (.locale)
  pure do
    button_ [ class_ "btn btn-control btn-new", type_ "button", data_ "action" "new-menu" ] do
      i_ [ class_ "bx bx-plus" ] mempty
      span_ (toHtml control_panel_new)


-- | The file picker behind "Upload" (in New's menu, and an empty spot's): it
-- has no button of its own.
uploadBtn :: Template (Html ())
uploadBtn = pure do
  input_ (asHtmx @"upload" hxPost ()
         [ type_ "file"
         , name_ "file"
         , id_ "file-input"
         , style_ "display:none"
         , multiple_ ""
         , hxEncoding "multipart/form-data"
         , hxTrigger Change
         ])


copyBtn :: Template (Html ())
copyBtn = do
  Phrase { control_panel_copy } <- phrase <$> asks (.locale)
  selected <- asks (.selected)
  let clientPaths = case selected of
        NoSelection   -> []
        Selected x xs -> x:xs
  pure do
    button_ (asHtmx @"copy" hxGet clientPaths
            [ class_ "btn btn-control tooltip"
            , type_ "submit"
            , term "data-cancel-hide" ""
            , term "data-tooltip" control_panel_copy
            ]) do
      span_ [ class_ "field " ] do
        i_ [ class_ "bx bxs-copy-alt" ] mempty


cutBtn :: Template (Html ())
cutBtn = do
  Phrase { control_panel_cut } <- phrase <$> asks (.locale)
  selected <- asks (.selected)
  let clientPaths = case selected of
        NoSelection   -> []
        Selected x xs -> x:xs
  pure do
    button_ (asHtmx @"cut" hxGet clientPaths
            [ class_ "btn btn-control tooltip"
            , type_ "submit"
            , term "data-cancel-hide" ""
            , term "data-tooltip" control_panel_cut
            ]) do
      span_ [ class_ "field " ] do
        i_ [ class_ "bx bx-cut" ] mempty


pasteBtn :: Template (Html ())
pasteBtn = do
  Phrase { control_panel_paste } <- phrase <$> asks (.locale)
  pure do
    button_ (asHtmx @"paste" hxPost ()
            [ class_ "btn btn-control tooltip"
            , type_ "submit"
            , term "data-cancel-hide" ""
            , term "data-tooltip" control_panel_paste
            ]) do
      span_ [ class_ "field " ] do
        i_ [ class_ "bx bxs-paste" ] mempty


deleteBtn :: Template (Html ())
deleteBtn = do
  Phrase
    { control_panel_delete
    , confirm_delete_all
    } <- phrase <$> asks (.locale)
  pure do
    button_ (asHtmx @"delete" hxDelete ([], True)
            [ class_ "btn btn-control urgent tooltip"
            , type_ "submit"
            , term "data-cancel-hide" ""
            , hxConfirm confirm_delete_all
            , term "data-tooltip" control_panel_delete
            ]) do
      span_ [ class_ "field " ] do
        i_ [ class_ "bx bxs-trash" ] mempty


cancelBtn :: Template (Html ())
cancelBtn = do
  Phrase { control_panel_cancel } <- phrase <$> asks (.locale)
  pure do
    button_ (asHtmx @"cancel" hxPost ()
            [ class_ "btn btn-control tooltip"
            , type_ "submit"
            , term "data-cancel-hide" ""
            , term "data-tooltip" control_panel_cancel
            ]) do
      span_ [ class_ "field " ] do
        i_ [ class_ "bx bxs-message-alt-x" ] mempty


layoutBtn :: Template (Html ())
layoutBtn =  do
  layout <- asks (.layout)
  Phrase { control_panel_grid, control_panel_list } <- phrase <$> asks (.locale)
  pure do
    case layout of
      ListLayout -> do
        button_ (asHtmx @"selectLayout" hxGet (Just ThumbnailLayout)
                [ class_ "btn btn-control tooltip"
                , type_ "submit"
                , term "data-tooltip" control_panel_grid
                ]) do
          i_ [ class_ "bx bxs-grid-alt" ] mempty
      ThumbnailLayout -> do
        button_ (asHtmx @"selectLayout" hxGet (Just ListLayout)
                [ class_ "btn btn-control tooltip"
                , type_ "submit"
                , term "data-tooltip" control_panel_list
                ]) do
          i_ [ class_ "bx bx-menu" ] mempty


shareLinksBtn :: Template (Html ())
shareLinksBtn = do
  Phrase { control_panel_share_links } <- phrase <$> asks (.locale)
  pure do
    button_ [ class_ "btn btn-control tooltip"
            , type_ "button"
            , term "hx-get" "/share/links"
            , term "hx-target" "#index"
            , term "hx-swap" "beforeend"
            , term "data-tooltip" control_panel_share_links
            ] do
      i_ [ class_ "bx bxs-share-alt" ] mempty





------------------------------------
-- modals
------------------------------------


table :: [FileInfo] ->  Template (Html ())
table files = do
  layout <- asks (.layout)
  case layout of
    ListLayout      -> listLayout files
    ThumbnailLayout -> thumbnailLayout files


listLayout :: [FileInfo]  -> Template (Html ())
listLayout files = do
  Phrase
    { detail_filename
    , detail_modified
    , detail_size
    } <- phrase <$> asks (.locale)
  order    <- asks (.sortedBy)
  readOnly <- asks (.readOnly)
  ctx      <- ask

  emptyHtml <- Template.emptyDir
  pure do
    if null files
      then emptyHtml
      else table_ ([ id_ tableId, class_ "list-view ", term "data-sort-by" (sortByText order) ] <> [ term "data-readonly" "" | readOnly ]) do
        thead_ do
          tr_ do
            th_ do
              span_ [ class_ "field ", term "data-sort-field" "name" ] do
                toHtml detail_filename
                sortIconName order
            th_ do
              span_ [ class_ "field ", term "data-sort-field" "mtime" ] do
                toHtml detail_modified
                sortIconMTime order
            th_ do
              span_ [ class_ "field ", term "data-sort-field" "size" ] do
                toHtml detail_size
                sortIconSize order
        tbody_ $ (runTemplate ctx (entries files))


entries :: [FileInfo] -> Template (Html ())
entries files = do
  layout <- asks (.layout)
  let et = case layout of
             ListLayout      -> entry
             ThumbnailLayout -> thumbnail
  mconcat <$> traverse et files


entry :: FileInfo -> Template (Html ())
entry file = do
  root                <- asks (.root)
  selected            <- asks (.selected)

  let ClientPathView { clientPath, hashPath } = asClientPathView root file.path
      fileName = txt_pack (coerce takeFileName file.path)
      mtimeStr = maybe "" (txt_pack . time_format "%Y-%m-%dT%H:%M:%S") file.mtime
      atimeStr = maybe "" (txt_pack . time_format "%Y-%m-%dT%H:%M:%S") file.atime
      sizeStr  = txt_pack (show (fromMaybe 0 file.size))
      mimeStr  = txt_decode file.mimetype

  pure do
    tr_ do
      td_ [ class_ "entry-preview " ] do
        fileNameElement file True
          `with` Template.open clientPath file
          `with`  [ class_ "field "]
      td_ $ modifiedDateElement file
      td_ $ sizeElement file
      `with`
        ( [ term "data-path" (txt_pack (coerce clientPath))
          , term "data-ftype" (fileType file)
          , term "data-name" fileName
          , term "data-mtime" mtimeStr
          , term "data-atime" atimeStr
          , term "data-size" sizeStr
          , term "data-mime" mimeStr
          , id_ [i|tr-#{hashPath}|]
          , class_ "table-item "
          , draggable_ "true"
          ]
        <> [ class_ "selected confirmed " | clientPath `selectedElem` selected ]
        <> case file.content of
             Dir     -> [ class_ "dir " ]
             Regular -> []
        <> case file.isLink of
             Link       -> [ class_ "symlink " ]
             BrokenLink -> [ class_ "broken-symlink " ]
             NotLink    -> []
        )


thumbnailLayout :: [FileInfo] -> Template (Html ())
thumbnailLayout files = do
  readOnly  <- asks (.readOnly)
  order     <- asks (.sortedBy)
  ctx       <- ask
  emptyHtml <- Template.emptyDir
  pure do
    if null files
      then emptyHtml
      else div_ ([ id_ tableId, class_ "thumbnail-view ", term "data-sort-by" (sortByText order) ] <> [ term "data-readonly" "" | readOnly ]) do
        runTemplate ctx (entries files)


thumbnail :: FileInfo -> Template (Html ())
thumbnail file = do
  TargetView target _ <- asks (.currentTarget)
  root                <- asks (.root)
  selected            <- asks (.selected)

  let ClientPathView { clientPath, hashPath } = asClientPathView root file.path
      fileName = txt_pack (coerce takeFileName file.path)
      mtimeStr = maybe "" (txt_pack . time_format "%Y-%m-%dT%H:%M:%S") file.mtime
      atimeStr = maybe "" (txt_pack . time_format "%Y-%m-%dT%H:%M:%S") file.atime
      sizeStr  = txt_pack (show (fromMaybe 0 file.size))
      mimeStr  = txt_decode file.mimetype
      targetId = Target.getTargetId target
  pure $
    (div_ do
      previewElement clientPath file targetId
      fileNameElement file False `with` [ class_ "thumbnail-name" ])
    `with`
      ( [ term "data-path" (txt_pack (coerce clientPath))
        , term "data-ftype" (fileType file)
        , term "data-name" fileName
        , term "data-mtime" mtimeStr
        , term "data-atime" atimeStr
        , term "data-size" sizeStr
        , term "data-mime" mimeStr
        , id_ [i|tr-#{hashPath}|]
        , class_ "thumbnail table-item "
        , title_ (txt_pack (Template.fileDisplayName file))   -- the full name on hover; the label may be cut short
        , draggable_ "true"
        ]
      <> [ class_ "selected confirmed " | clientPath `selectedElem` selected ]
      <> case file.content of
           Dir     -> [ class_ "dir " ]
           Regular -> []
      <> case file.isLink of
           Link       -> [ class_ "symlink " ]
           BrokenLink -> [ class_ "broken-symlink " ]
           NotLink    -> []
      )
    `with` Template.open clientPath file


-- | A file's picture in the grid: its icon (Template.fileArt), with images
-- shown as a thumbnail of themselves (a small one, made by the server), and
-- videos as themselves. The URL names the file's version, so the browser
-- keeps the picture until the file changes.
previewElement :: ClientPath -> FileInfo -> TargetId -> Html ()
previewElement (ClientPath cp) file targetId =
  div_ [ class_ "thumbnail-preview " ] do
    Template.fileArt (Just (from <> "?file=" <> txt_pack cp <> "&target=" <> Target.toText targetId <> "&v=" <> txt_pack (File.version file))) file
  where
    from = if "image/" `bs_isPrefixOf` file.mimetype then "/thumbnail" else "/serve"


sortBtn :: Template (Html ())
sortBtn = do
  order <- asks (.sortedBy)
  Phrase
    { detail_filename
    , detail_modified
    , detail_size
    } <- phrase <$> asks (.locale)
  pure do
    div_ [ class_ "control-panel-dropdown-btn" ] do
      button_ [ class_ "btn btn-control " ] do
        span_ [ class_ "field " ] do
          i_ [ class_ "bx bx-sort-alt-2" ] mempty
      div_ [ class_ "dropdown-content " ] do
        let item :: Html () -> Html () -> Text -> Html ()
            item label ico field = div_ [ class_ "dropdown-item ", term "data-sort-field" field ] do
              ico
              span_ label
        item (toHtml detail_filename) (sortIconName order)  "name"
        item (toHtml detail_modified) (sortIconMTime order) "mtime"
        item (toHtml detail_size)     (sortIconSize order)  "size"


------------------------------------
-- component ids
------------------------------------


