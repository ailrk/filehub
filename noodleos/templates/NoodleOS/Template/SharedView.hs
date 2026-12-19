{-# LANGUAGE NamedFieldPuns #-}
module NoodleOS.Template.SharedView
  ( sharedPage
  , sharedPreviewPage
  , sharedAuthPage
  , shareCreatedModal
  , shareLinksModal
  , linkRow
  , linkEditModal
  ) where

import NoodleOS.Prelude
import NoodleOS.Template.Say (Saying, saying, tr, say_, filled)
import Data.ClientPath (ClientPath(..), AbsPath(..))
import Data.ClientPath qualified as ClientPath
import Data.File (File(..), FileType(..), FileInfo, IsLink(..))
import Data.String.Interpolate (iii)
import NoodleOS.Session (targetRoot)
import NoodleOS.SharedLink (SharedLink(..), SharedLinkHash(..), SharedLinkType(..))
import NoodleOS.Template.Common (fileArtMini, sizeElement, modifiedDateElement, withDefault, fileDisplayName)
import NoodleOS.Types (Display(..))
import Lucid
import Network.Mime.Extended (isMime)
import System.FilePath (takeFileName)
import NoodleOS.Target.Types (AnyTarget)


-- | Full-page shared link viewer.
-- `mCurrentPath` is the directory currently being browsed (relative to shared root).
sharedPage :: Saying => SharedLink -> AnyTarget -> [FileInfo] -> Maybe ClientPath -> Html ()
sharedPage link target files mCurrentPath = do
  withDefault Desktop "#000000" do
    div_ [ id_ "shared-index" ] do
      header
      div_ [ id_ "shared-view" ] do
        table_ [ id_ "shared-table", class_ "list-view" ] do
          colgroup_ do
            col_ [ style_ "width:60%" ]
            col_ [ style_ "width:20%" ]
            col_ [ style_ "width:20%" ]
          thead_ do
            tr_ do
              th_ (say_ "Name")
              th_ (say_ "Size")
              th_ (say_ "Modified")
          tbody_ do
            case mCurrentPath of
              Just cp | cp /= sharedRootPath ->
                tr_ [ class_ "table-item dir"
                    , onclick_ [iii|window.location.href='/s/#{hashText}?file=#{parentPath cp}'|]
                    ] do
                  td_ do i_ [ class_ "bx bxs-folder" ] mempty >> span_ " .."
                  td_ mempty
                  td_ mempty
              _ -> mempty
            mapM_ (fileRow link target) files
  where
    SharedLinkHash hashText = link.hash
    sharedRootPath = ClientPath.toClientPath (targetRoot target) link.file.path
    header = div_ [ id_ "shared-header" ] do
      span_ [ class_ "field shared-title" ] do
        i_ [ class_ "bx bxs-share-alt" ] mempty
        span_ [ class_ "shared-link-name" ] do
          toHtml $ (txt_pack . takeFileName . coerce) link.file.path
      when link.readonly do
        span_ [ class_ "shared-readonly-badge" ] "read-only"
    parentPath (ClientPath cp) =
      txt_intercalate "/" . init . txt_splitOn "/" . txt_pack $ cp


fileRow :: SharedLink -> AnyTarget -> FileInfo -> Html ()
fileRow link target file = do
  tr_ (rowAttrs file) do
    td_ do
      span_ [ class_ "field" ] do
        fileArtMini file
        span_ (toHtml displayName)
          `with` [ title_ (txt_pack displayName) ]
      case file.isLink of
        BrokenLink -> mempty
        _ -> case file.content of
          Regular ->
            a_ [ class_ "shared-download-btn"
               , href_ downloadUrl
               , term "download" ""
               , onclick_ "event.stopPropagation()"
               ] (i_ [ class_ "bx bx-download" ] mempty)
          Dir -> mempty
    td_ (sizeElement file)
    td_ (modifiedDateElement file)
  where
    SharedLinkHash hashText = link.hash
    fileClientPath = ClientPath.toClientPath (targetRoot target) file.path
    ClientPath fileCP = fileClientPath
    downloadUrl = [iii|/s/#{hashText}/file?file=#{fileCP}|]
    displayName = fileDisplayName file
    rowAttrs f =
      let clientPath = ClientPath.toClientPath (targetRoot target) f.path
          ClientPath cp = clientPath
       in case f.isLink of
            BrokenLink -> [ class_ "table-item broken-symlink" ]
            _ -> case f.content of
              Dir     ->
                [ class_ "table-item dir"
                , onclick_ [iii|window.location.href='/s/#{hashText}?file=#{cp}'|]
                ]
              Regular ->
                [ class_ "table-item"
                , onclick_ [iii|window.location.href='/s/#{hashText}/preview?file=#{cp}'|]
                ]


-- | Preview page for a single file in a shared link.
-- `mTextContent` carries the file text (server-read) for text files; Nothing for binary.
sharedPreviewPage :: Saying => SharedLink -> FileInfo -> ClientPath -> Maybe Text -> Html ()
sharedPreviewPage link file clientPath mTextContent = do
  withDefault Desktop "#000000" do
    div_ [ id_ "shared-preview-index" ] do
      previewHeader
      div_ [ id_ "shared-preview-content" ] previewContent
  where
    SharedLinkHash hashText = link.hash
    ClientPath cp = clientPath
    fileUrl = [iii|/s/#{hashText}/file?file=#{cp}|] :: Text
    inlineUrl = [iii|/s/#{hashText}/file?inline&file=#{cp}|] :: Text
    backUrl  = [iii|/s/#{hashText}|] :: Text
    displayName = fileDisplayName file
    previewHeader = div_ [ id_ "shared-header" ] do
      a_ [ href_ backUrl, class_ "btn btn-control" ] do
        i_ [ class_ "bx bx-arrow-back" ] mempty
      span_ [ class_ "field shared-title" ] do
        fileArtMini file
        span_ [ class_ "shared-link-name" ] (toHtml displayName)
      a_ [ href_ fileUrl, class_ "btn btn-control", term "download" "" ] do
        i_ [ class_ "bx bx-download" ] mempty
        " "; say_ "Download"
    previewContent
      | file.mimetype `isMime` "image" =
          img_ [ src_ fileUrl, class_ "shared-preview-img", alt_ (txt_pack displayName) ]
      | file.mimetype `isMime` "video" =
          video_ [ src_ fileUrl, controls_ "", class_ "shared-preview-video" ] mempty
      | file.mimetype `isMime` "audio" =
          audio_ [ src_ fileUrl, controls_ "", class_ "shared-preview-audio" ] mempty
      | file.mimetype `isMime` "application/pdf" =
          iframe_ [ src_ inlineUrl, class_ "shared-preview-iframe" ] mempty
      | Just text <- mTextContent =
          pre_ [ class_ "shared-preview-text" ] (toHtml text)
      | otherwise =
          div_ [ class_ "shared-preview-unsupported" ] do
            i_ [ class_ "bx bxs-file-blank" ] mempty
            p_ (say_ "No preview available.")
            a_ [ href_ fileUrl, class_ "btn btn-control", term "download" "" ] (say_ "Download")


-- | Passcode authentication page for a shared link.
sharedAuthPage :: Saying => SharedLinkHash -> Bool -> Html ()
sharedAuthPage (SharedLinkHash hashText) hasError = do
  withDefault Desktop "#000000" do
    div_ [ class_ "shared-auth-container" ] do
      div_ [ class_ "shared-auth-card" ] do
        div_ [ class_ "shared-auth-title" ] do
          i_ [ class_ "bx bxs-lock-alt" ] mempty
          span_ (" " <> say_ "Protected link")
        when hasError do
          div_ [ class_ "shared-auth-error" ] (say_ "Incorrect passcode.")
        form_ [ action_ "/s/auth", method_ "post" ] do
          input_ [ type_ "hidden", name_ "hash", value_ hashText ]
          div_ [ class_ "shared-auth-field" ] do
            input_ [ class_ "form-control"
                   , type_ "password"
                   , name_ "passcode"
                   , placeholder_ (tr "Enter passcode")
                   , term "autofocus" ""
                   ]
          button_ [ class_ "btn btn-control shared-auth-submit", type_ "submit" ] (say_ "Access")


-- | Modal shown after a shared link is created — displays the URL to copy.
shareCreatedModal :: Saying => SharedLinkHash -> Html ()
shareCreatedModal (SharedLinkHash hashText) = do
  div_ [ id_ "share-created-modal", class_ "modal" ] do
    div_ [ class_ "modal-underlay", onclick_ "this.closest('.modal').remove()" ] mempty
    div_ [ class_ "modal-content", style_ "width:min(480px,calc(100vw - 1.5rem))" ] do
      div_ [ class_ "modal-title-bar" ] do
        span_ (say_ "Share link created")
        div_ [ class_ "modal-title-bar-control" ] do
          span_ [ class_ "btn-modal-close"
                , onclick_ "this.closest('.modal').remove()"
                ] do
            i_ [ class_ "bx bx-x" ] mempty
      div_ [ style_ "padding:16px; display:flex; flex-direction:column; gap:12px" ] do
        div_ [ style_ "display:flex; gap:8px; align-items:center" ] do
          input_ [ class_ "form-control"
                 , type_ "text"
                 , id_ "share-url-input"
                 , value_ [iii|/s/#{hashText}|]
                 , readonly_ ""
                 , style_ "flex:1; min-width:0"
                 ]
          button_ [ class_ "btn btn-control"
                  , style_ "flex-shrink:0"
                  , onclick_ "navigator.clipboard.writeText(document.getElementById('share-url-input').value); this.textContent='Copied!'; setTimeout(()=>this.textContent='Copy',1500)"
                  ] (say_ "Copy")
        script_ [iii|(function(){ var el = document.getElementById('share-url-input'); if(el) el.value = window.location.origin + el.value; })()|]


-- | Modal listing all active shared links.
shareLinksModal :: Saying => [SharedLink] -> Html ()
shareLinksModal links =
  div_ [ id_ "share-links-modal", class_ "modal" ] do
    div_ [ class_ "modal-underlay", onclick_ "this.closest('.modal').remove()" ] mempty
    div_ [ class_ "modal-content share-links-content" ] do
      div_ [ class_ "modal-title-bar" ] do
        span_ do
          i_ [ class_ "bx bxs-share-alt" ] mempty
          " "; say_ "Shared links"
        div_ [ class_ "modal-title-bar-control" ] do
          span_ [ class_ "btn-modal-close", onclick_ "this.closest('.modal').remove()" ] do
            i_ [ class_ "bx bx-x" ] mempty
      div_ [ class_ "share-links-body" ] do
        if null links
          then div_ [ class_ "share-links-empty" ] (say_ "No active shared links.")
          else div_ [ class_ "share-links-list" ] (mapM_ linkRow links)


-- | A single row in the links list.
linkRow :: Saying => SharedLink -> Html ()
linkRow link =
  div_ [ id_ rowId, class_ "share-link-item" ] do
    div_ [ class_ "share-link-info" ] do
      div_ [ class_ "share-link-name" ] do
        fileArtMini link.file
        span_ (toHtml displayName)
      div_ [ class_ "share-link-meta" ] do
        span_ [ class_ "share-link-type-label" ] (toHtml typeLabel)
        span_ (toHtml (show link.accessCount <> " reads"))
        when link.readonly do
          span_ [ class_ "shared-readonly-badge" ] "ro"
        when (isJust link.passcode) do
          i_ [ class_ "bx bxs-lock-alt", title_ (tr "password protected") ] mempty
        when (link.linkType == SingleUse && link.accessCount > 0) do
          span_ [ class_ "shared-readonly-badge" ] "used"
    div_ [ class_ "share-link-actions" ] do
      button_ [ class_ "btn btn-control"
              , title_ (tr "Copy link")
              , onclick_ [iii|navigator.clipboard.writeText(window.location.origin+'/s/#{hashText}');this.innerHTML='<i class=\\"bx bx-check\\"></i>';setTimeout(()=>this.innerHTML='<i class=\\"bx bxs-copy\\"></i>',1500)|]
              ] do
        i_ [ class_ "bx bxs-copy" ] mempty
      button_ [ class_ "btn btn-control"
              , title_ (tr "Edit")
              , term "hx-get" [iii|/share/links/edit?hash=#{hashText}|]
              , term "hx-target" "#share-links-modal"
              , term "hx-swap" "outerHTML"
              ] do
        i_ [ class_ "bx bxs-edit" ] mempty
      button_ [ class_ "btn btn-control urgent"
              , title_ (tr "Revoke")
              , term "hx-delete" [iii|/share/links/revoke?hash=#{hashText}|]
              , term "hx-target" "#share-links-modal"
              , term "hx-swap" "outerHTML"
              ] do
        i_ [ class_ "bx bxs-trash" ] mempty
  where
    SharedLinkHash hashText = link.hash
    rowId = "link-row-" <> hashText
    displayName = takeFileName (coerce link.file.path)
    typeLabel = case link.linkType of
      SingleUse  -> tr "Single-use"
      Indefinite -> tr "Indefinite"
      Expiry t   -> filled "Expires {when}" [("when", txt_pack (time_format "%Y-%m-%d %H:%M" t))]


-- | Full modal replacement showing the edit form for one link.
-- Cancel and Save both swap the whole modal back to the list.
linkEditModal :: Saying => SharedLink -> Html ()
linkEditModal link =
  div_ [ id_ "share-links-modal", class_ "modal" ] do
    div_ [ class_ "modal-underlay", onclick_ "this.closest('.modal').remove()" ] mempty
    div_ [ class_ "modal-content share-links-content" ] do
      div_ [ class_ "modal-title-bar" ] do
        span_ [ style_ "display:flex;align-items:center;gap:6px" ] do
          button_ [ class_ "btn btn-control"
                  , style_ "padding:2px 6px"
                  , term "hx-get" "/share/links"
                  , term "hx-target" "#share-links-modal"
                  , term "hx-swap" "outerHTML"
                  ] do
            i_ [ class_ "bx bx-chevron-left" ] mempty
          toHtml displayName
        div_ [ class_ "modal-title-bar-control" ] do
          span_ [ class_ "btn-modal-close", onclick_ "this.closest('.modal').remove()" ] do
            i_ [ class_ "bx bx-x" ] mempty
      div_ [ class_ "share-links-body" ] do
        form_ [ term "hx-post" "/share/links/update"
               , term "hx-target" "#share-links-modal"
               , term "hx-swap" "outerHTML"
               ] do
          input_ [ type_ "hidden", name_ "hash", value_ hashText ]
          div_ [ class_ "share-edit-form" ] do
            div_ [ class_ "share-link-type-group" ] do
              label_ [ class_ "share-radio-label" ] do
                input_ ([ type_ "radio", name_ "linkType", value_ "indefinite" ]
                        <> [ checked_ | link.linkType == Indefinite ])
                " "; say_ "Indefinite"
              label_ [ class_ "share-radio-label" ] do
                input_ ([ type_ "radio", name_ "linkType", value_ "singleuse" ]
                        <> [ checked_ | link.linkType == SingleUse ])
                " "; say_ "Single-use"
              label_ [ class_ "share-radio-label" ] do
                input_ ([ type_ "radio", name_ "linkType", value_ "expiry" ]
                        <> [ checked_ | isExpiry link.linkType ])
                " "; say_ "Expires after"; " "
                input_ [ class_ "share-expiry-input"
                       , type_ "number", name_ "expiryHours"
                       , value_ "24", min_ "1", max_ "8760"
                       ]
                " h"
            input_ [ class_ "form-control"
                   , type_ "password"
                   , name_ "passcode"
                   , placeholder_ (if isJust link.passcode
                                     then tr "New passcode (blank = clear existing)"
                                     else tr "Set passcode (optional)")
                   ]
            label_ [ style_ "display:flex;align-items:center;gap:6px;font-size:0.9rem" ] do
              input_ ([ type_ "checkbox", name_ "readonly", value_ "true" ]
                      <> [ checked_ | link.readonly ])
              " "; say_ "Read-only"
          div_ [ class_ "share-edit-actions" ] do
            button_ [ class_ "btn btn-control"
                    , type_ "button"
                    , term "hx-get" "/share/links"
                    , term "hx-target" "#share-links-modal"
                    , term "hx-swap" "outerHTML"
                    ] (say_ "Cancel")
            button_ [ class_ "btn btn-accent", type_ "submit" ] (say_ "Save")
  where
    SharedLinkHash hashText = link.hash
    displayName = takeFileName (coerce link.file.path)
    isExpiry (Expiry _) = True
    isExpiry _          = False
