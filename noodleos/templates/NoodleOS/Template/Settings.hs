module NoodleOS.Template.Settings
  ( settingsPanel
  , pluginsPanel
  , pluginsPanelWithNewForm
  , pluginItem
  , pluginItemError
  , newPluginButton
  , newPluginForm
  , newJsPluginForm
  , pluginsPanelWithNewJsForm
  , addedJsList
  , settingsAppearanceSection
  , settingsTargetsSection
  ) where

import NoodleOS.Prelude
import NoodleOS.Locale (Locale(..))
import NoodleOS.Plugin
import NoodleOS.Plugin qualified as Plugin
import NoodleOS.Theme (Theme(..))
import NoodleOS.Template.Profile (ProfileView, profileTab)
import Lucid
import NoodleOS.Backend (Backend(..), Field(..), SomeBackend(..), TargetDisplay(..), targetConfig, targetDisplay)
import Target.Types (AnyTarget, TargetId)
import Web.HttpApiData (toUrlPiece)
import NoodleOS.Routes (Api(..), apiLinks)
import Servant.Extended (linkToText)


------------------------------------
-- URL helpers
------------------------------------


settingsExportUrl :: Text
settingsExportUrl = "/settings/export"

settingsAddPluginUrl :: Text
settingsAddPluginUrl = "/settings/plugins"

settingsGetNewPluginUrl :: Text
settingsGetNewPluginUrl = "/settings/plugins/new"

settingsCancelNewPluginUrl :: Text
settingsCancelNewPluginUrl = "/settings/plugins/cancel"

-- Plugin names go in the path: typed links percent-encode them ("/", "?", "#", "%").
settingsUpdatePluginUrl :: Text -> Text
settingsUpdatePluginUrl = linkToText . apiLinks.settingsUpdatePlugin

settingsDeletePluginUrl :: Text -> Text
settingsDeletePluginUrl = linkToText . apiLinks.settingsDeletePlugin

settingsUpdateJsPluginUrl :: Text -> Text
settingsUpdateJsPluginUrl = linkToText . apiLinks.settingsUpdateJsPlugin

settingsDeleteJsPluginUrl :: Text -> Text
settingsDeleteJsPluginUrl = linkToText . apiLinks.settingsDeleteJsPlugin

settingsAddTargetUrl :: Text
settingsAddTargetUrl = "/settings/targets"

settingsDeleteTargetUrl :: TargetId -> Text
settingsDeleteTargetUrl tid = "/settings/targets/" <> toUrlPiece tid

settingsUpdateAppearanceUrl :: Text
settingsUpdateAppearanceUrl = "/settings/appearance"


------------------------------------
-- IDs
------------------------------------


pluginsPanelId :: Text
pluginsPanelId = "settings-plugins"

newPluginAreaId :: Text
newPluginAreaId = "plugin-new-area"

pluginItemId :: Text -> Text
pluginItemId name = "plugin-" <> txt_replace " " "-" (txt_toLower name)

targetsListId :: Text
targetsListId = "settings-targets"

appearanceSectionId :: Text
appearanceSectionId = "settings-appearance"


------------------------------------
-- Settings panel (shown in a window, see js/main.ts)
------------------------------------


settingsPanel
  :: Bool             -- ^ an admin's: with Plugins, Targets and the defaults for everyone
  -> ProfileView
  -> [Text]           -- ^ the JS plugin files (plugin_js), by name
  -> [JsPluginSource] -- ^ JavaScript added here
  -> [SomeBackend]    -- ^ every backend, the plugins' too: Add Target offers them
  -> [StaticPlugin]
  -> Set Text
  -> [(TargetId, AnyTarget)]
  -> Set TargetId
  -> Theme
  -> Locale
  -> Html ()
settingsPanel admin profile jsFiles addedJs allBackends' allPlugins addedNames allTargets staticTids theme locale =
  -- Tabs without script: a radio per tab, CSS shows the checked one's panel
  -- (see "Settings tabs" in style.css), so htmx swaps inside panels keep working.
  div_ [class_ "settings-panel settings-tabs"] do
    div_ [class_ "settings-tab-bar", role_ "tablist"] do
      tab "profile"    "bx-user"    "Profile"    True
      when admin do
        tab "plugins"    "bx-plug"    "Plugins"    False
        tab "targets"    "bx-data"    "Targets"    False
      tab "appearance" "bx-palette" "Appearance" False
    div_ [class_ "settings-body"] do
      panel "profile" do
        profileTab profile

      when admin $ panel "plugins" do
        p_ [class_ "settings-hint"] "Everything that adds to noodleOS: what each plugin adds, and where it comes from."
        div_ [class_ "plugin-legend"] do
          syncBadge Live;  span_ "live: shared state syncs across tabs and devices (CRDT)"
          span_ [class_ "noodleos-window-badge plugin-sync"] (i_ [class_ "bx bx-cloud"] mempty); span_ "windows sync"
          syncBadge Local; span_ "this tab only"
        pluginGroup "bx-cube" "Built in" builtinPlugins
        pluginGroup "bx-code-alt" "JavaScript" do
          addedJsList addedJs Nothing
          -- Filled in by js/hdesktop/pluginList.ts: JS plugins only exist once the browser runs them.
          div_ [ id_ "settings-js-plugins", class_ "plugin-cards"
               , data_ "files" (txt_intercalate "\n" jsFiles) ] do
            p_ [class_ "settings-hint"] "Loading…"
        pluginGroup "bx-file" "TOML" do
          pluginsPanel allPlugins addedNames

      when admin $ panel "targets" do
        settingsTargetsSection allTargets staticTids
        addTargetForm allBackends'

      panel "appearance" do
        when admin do
          section_ [class_ "settings-section"] do
            h3_ [class_ "settings-section-title"] do
              i_ [class_ "bx bx-server"] mempty; " Defaults for everyone"
            settingsAppearanceSection theme locale

          hr_ [class_ "settings-divider"]

        section_ [class_ "settings-section"] do
          h3_ [class_ "settings-section-title"] do
            i_ [class_ "bx bx-image"] mempty; " Wallpaper"
          wallpaperSection

        hr_ [class_ "settings-divider"]

        section_ [class_ "settings-section"] do
          h3_ [class_ "settings-section-title"] do
            i_ [class_ "bx bx-export"] mempty; " Export"
          p_ [class_ "settings-hint"]
            "Download what was changed here as a TOML config file."
          a_ [ href_ settingsExportUrl
             , class_ "btn btn-secondary"
             , term "download" "settings.toml"
             ] do
            i_ [class_ "bx bx-download"] mempty; " settings.toml"
  where
    tab :: Text -> Text -> Text -> Bool -> Html ()
    tab name icon label checked = do
      input_ ([ type_ "radio", name_ "settings-tab", id_ ("settings-tab-" <> name)
              , class_ "settings-tab-radio", value_ name ] <> [ checked_ | checked ])
      label_ [ term "for" ("settings-tab-" <> name), class_ "settings-tab", role_ "tab" ] do
        i_ [class_ ("bx " <> icon)] mempty
        toHtml label
    panel :: Text -> Html () -> Html ()
    panel name = div_ [ class_ "settings-tab-panel", data_ "tab" name, role_ "tabpanel" ]


------------------------------------
-- Plugins section
------------------------------------


pluginsPanel :: [StaticPlugin] -> Set Text -> Html ()
pluginsPanel ps addedNames =
  div_ [id_ pluginsPanelId, class_ "plugin-panel"] do
    traverse_ (pluginRow addedNames) ps
    newPluginButton


pluginsPanelWithNewForm :: [StaticPlugin] -> Set Text -> Maybe Text -> Text -> Html ()
pluginsPanelWithNewForm ps addedNames mErr tomlContent =
  div_ [id_ pluginsPanelId, class_ "plugin-panel"] do
    traverse_ (pluginRow addedNames) ps
    newPluginForm mErr tomlContent


pluginRow :: Set Text -> StaticPlugin -> Html ()
pluginRow addedNames p
  | set_member p.name addedNames = pluginItem p
  | otherwise                  = pluginItemStatic p


-- | A TOML plugin from the config file: read-only here.
pluginItemStatic :: StaticPlugin -> Html ()
pluginItemStatic p =
  div_ [class_ "plugin-item plugin-item-static"] do
    div_ [class_ "plugin-item-header"] do
      span_ [class_ "plugin-item-toggle", title_ "From the config file: edit it there"] $
        i_ [class_ "bx bx-lock-alt"] mempty
      span_ [class_ "plugin-item-name"] (toHtml p.name)
      syncBadge Local
      span_ [class_ "plugin-source", data_ "source" "config", title_ "Set in the config file"] "config file"
    pluginDescription p
    pluginChips p


-- | A TOML plugin added in Settings: click to edit its TOML.
pluginItem :: StaticPlugin -> Html ()
pluginItem p = pluginItemRaw False Nothing p.name (Plugin.serializePlugins [p]) (Just p)


pluginItemError :: Text -> Text -> Text -> Html ()
pluginItemError name rawToml err = pluginItemRaw True (Just err) name rawToml Nothing


pluginItemRaw :: Bool -> Maybe Text -> Text -> Text -> Maybe StaticPlugin -> Html ()
pluginItemRaw open mErr name tomlContent mPlugin =
  div_ [id_ (pluginItemId name), class_ cls] do
    div_ [class_ "plugin-item-header"] do
      span_ [class_ "plugin-item-toggle"] $
        i_ [class_ chevron] mempty
      span_ [class_ "plugin-item-name"] (toHtml name)
      syncBadge Local
      span_ [class_ "plugin-source", data_ "source" "added", title_ "Added in Settings"] "added here"
      button_ [ class_ "btn btn-icon btn-urgent btn-xs"
              , term "hx-delete" (settingsDeletePluginUrl name)
              , term "hx-target" ("#" <> pluginsPanelId)
              , term "hx-swap" "outerHTML"
              , term "hx-confirm" ("Delete plugin \"" <> name <> "\"?")
              ] (i_ [class_ "bx bx-trash"] mempty)
    traverse_ pluginDescription mPlugin
    traverse_ pluginChips mPlugin
    div_ [class_ "plugin-item-body"] do
      form_ [ term "hx-put" (settingsUpdatePluginUrl name)
            , term "hx-target" ("#" <> pluginItemId name)
            , term "hx-swap" "outerHTML"
            ] do
        tomlEditorWidget tomlContent
        div_ [class_ "plugin-editor-footer"] do
          case mErr of
            Nothing  -> mempty
            Just err -> div_ [class_ "plugin-editor-error"] do
              i_ [class_ "bx bx-error-circle"] mempty; " "; toHtml err
          button_ [type_ "submit", class_ "btn btn-accent btn-sm"] do
            i_ [class_ "bx bx-save"] mempty; " Save"
  where
    cls    = if open then "plugin-item expanded" else "plugin-item"
    chevron = if open then "bx bx-chevron-down"  else "bx bx-chevron-right"


-- | What a TOML plugin adds, as chips (js/hdesktop/pluginList.ts draws JS plugins' the same way).
pluginChips :: StaticPlugin -> Html ()
pluginChips p =
  div_ [class_ "plugin-chips"] do
    forM_ p.contextMenu \e -> chip "bx-menu" ("Menu: " <> e.label) (if txt_null e.mime then "on an empty spot" else "on " <> e.mime <> " files")
    forM_ p.toolbar     \e -> chip "bx-dock-top" ("Toolbar: " <> e.label) ("for " <> e.mime <> " files")
    forM_ p.viewer      \e -> chip "bx-show" ("Opens " <> e.mime) "replaces the viewer for these files"
    forM_ p.desktop     \e -> chip "bx-grid-alt" ("Desktop: " <> e.label) "an icon on the Home desktop"
    when (null p.contextMenu && null p.toolbar && null p.viewer && null p.desktop) do
      span_ [class_ "plugin-chip plugin-chip-empty"] "adds nothing yet"
  where
    chip :: Text -> Text -> Text -> Html ()
    chip icon label tip = span_ [class_ "plugin-chip", title_ tip] do
      i_ [class_ ("bx " <> icon)] mempty
      toHtml label


-- | How a plugin's windows sync, with the badge windows show in their titlebar
-- (syncLevelBadge in js/hdesktop/workspace.ts has the same icons and words).
data SyncLevel = Local | Live

syncBadge :: SyncLevel -> Html ()
syncBadge level =
  span_ [ class_ "noodleos-window-badge plugin-sync", data_ "tone" tone, title_ label, term "aria-label" label ] do
    i_ [class_ ("bx " <> icon)] mempty
  where
    (icon, tone, label) = case level of
      Local -> ("bx-desktop",   "normal", "Local to this tab: not synced" :: Text)
      Live  -> ("bx-git-merge", "live",   "Live: shared plugin state (CRDT), follows you across tabs and devices")


-- | What the plugin is, in its own words (`description`), if it says.
pluginDescription :: StaticPlugin -> Html ()
pluginDescription p = traverse_ (p_ [class_ "plugin-desc"] . toHtml) p.description


-- | A titled group of plugin cards.
pluginGroup :: Text -> Text -> Html () -> Html ()
pluginGroup icon title body =
  section_ [class_ "plugin-group"] do
    h3_ [class_ "settings-section-title"] do
      i_ [class_ ("bx " <> icon)] mempty
      " " <> toHtml title
    body


-- | The plugins that come with noodleOS.
builtinPlugins :: Html ()
builtinPlugins =
  div_ [class_ "plugin-cards"] do
    card "bx-image" "Viewer" "Opens images, videos and audio; its place follows you across tabs and devices."
      ["Images", "Videos", "Audio"]
    card "bx-edit" "Text editor" "Opens text files; several people can edit the same file at once."
      ["Text files"]
  where
    card :: Text -> Text -> Text -> [Text] -> Html ()
    card icon name desc opens =
      div_ [class_ "plugin-item plugin-item-static"] do
        div_ [class_ "plugin-item-header"] do
          span_ [class_ "plugin-item-toggle"] $ i_ [class_ ("bx " <> icon)] mempty
          span_ [class_ "plugin-item-name"] (toHtml name)
          syncBadge Live
          span_ [class_ "plugin-source", data_ "source" "builtin", title_ "Comes with noodleOS"] "built in"
        p_ [class_ "plugin-desc"] (toHtml desc)
        div_ [class_ "plugin-chips"] do
          forM_ opens \o -> span_ [class_ "plugin-chip"] do
            i_ [class_ "bx bx-show"] mempty
            toHtml ("Opens " <> txt_toLower o)


-- | Add a plugin: written in TOML (menu entries and such) or in JavaScript.
newPluginButton :: Html ()
newPluginButton =
  div_ [id_ newPluginAreaId, class_ "plugin-add"] do
    span_ [class_ "plugin-add-label"] do
      i_ [class_ "bx bx-plus"] mempty; " Add a plugin"
    button_ [ class_ "btn btn-accent"
            , term "hx-get" settingsGetNewPluginUrl
            , term "hx-target" ("#" <> newPluginAreaId)
            , term "hx-swap" "outerHTML"
            ] do
      i_ [class_ "bx bx-file"] mempty; " TOML"
    button_ [ class_ "btn btn-accent"
            , term "hx-get" "/settings/js-plugins/new"
            , term "hx-target" ("#" <> newPluginAreaId)
            , term "hx-swap" "outerHTML"
            ] do
      i_ [class_ "bx bx-code-alt"] mempty; " JavaScript"


newPluginForm :: Maybe Text -> Text -> Html ()
newPluginForm mErr tomlContent =
  div_ [id_ newPluginAreaId] do
    form_ [ term "hx-post" settingsAddPluginUrl
          , term "hx-target" ("#" <> pluginsPanelId)
          , term "hx-swap" "outerHTML"
          ] do
      tomlEditorWidget tomlContent
      div_ [class_ "plugin-editor-footer"] do
        case mErr of
          Nothing  -> mempty
          Just err -> div_ [class_ "plugin-editor-error"] do
            i_ [class_ "bx bx-error-circle"] mempty; " "; toHtml err
        button_ [ type_ "button", class_ "btn btn-sm"
                , term "hx-get" settingsCancelNewPluginUrl
                , term "hx-target" ("#" <> pluginsPanelId)
                , term "hx-swap" "outerHTML"
                ] "Cancel"
        button_ [type_ "submit", class_ "btn btn-accent btn-sm"] do
          i_ [class_ "bx bx-save"] mempty; " Save"


tomlEditorWidget :: Text -> Html ()
tomlEditorWidget content =
  div_ [class_ "toml-editor-wrapper"] do
    pre_ [class_ "toml-highlight", term "aria-hidden" "true"] mempty
    textarea_ [name_ "pluginsToml", class_ "toml-textarea", spellcheck_ "false"] (toHtml content)


------------------------------------
-- JavaScript plugins added here
------------------------------------


addedJsListId :: Text
addedJsListId = "settings-js-added"


-- | The JavaScript plugins added in Settings, each editable. `failed` is one
-- whose save failed: (its name, why, the code as typed), shown open.
-- js/hdesktop/pluginList.ts fills in what each adds, its badge and errors.
addedJsList :: [JsPluginSource] -> Maybe (Text, Text, Text) -> Html ()
addedJsList added failed =
  div_ [id_ addedJsListId, class_ "plugin-cards"] do
    forM_ added \p -> do
      let mFail = case failed of
            Just (n, err, src) | n == p.name -> Just (err, src)
            _                                -> Nothing
      div_ [ class_ (if isJust mFail then "plugin-item expanded" else "plugin-item")
           , data_ "js-file" (Plugin.addedJsKey p.name) ] do
        div_ [class_ "plugin-item-header"] do
          span_ [class_ "plugin-item-toggle"] $ i_ [class_ "bx bx-chevron-right"] mempty
          span_ [class_ "plugin-item-name"] (toHtml p.name)
          span_ [class_ "plugin-sync-slot"] mempty
          span_ [class_ "plugin-source", data_ "source" "added", title_ "Added in Settings"] "added here"
          button_ [ class_ "btn btn-icon btn-urgent btn-xs"
                  , term "hx-delete" (settingsDeleteJsPluginUrl p.name)
                  , term "hx-target" ("#" <> addedJsListId)
                  , term "hx-swap" "outerHTML"
                  , term "hx-confirm" ("Delete plugin \"" <> p.name <> "\"?")
                  ] (i_ [class_ "bx bx-trash"] mempty)
        div_ [class_ "plugin-desc plugin-js-desc"] mempty
        div_ [class_ "plugin-chips"] mempty
        div_ [class_ "plugin-item-body"] do
          jsPluginEditor
            [ term "hx-put" (settingsUpdateJsPluginUrl p.name)
            , term "hx-target" ("#" <> addedJsListId)
            , term "hx-swap" "outerHTML" ]
            (fst <$> mFail) p.name (maybe p.source snd mFail) "Save" Nothing


-- | The form for a new JavaScript plugin, in the add area.
newJsPluginForm :: Maybe Text -> Text -> Text -> Html ()
newJsPluginForm mErr name source =
  div_ [id_ newPluginAreaId] do
    jsPluginEditor
      [ term "hx-post" "/settings/js-plugins"
      , term "hx-target" ("#" <> pluginsPanelId)
      , term "hx-swap" "outerHTML" ]
      mErr name source "Add" (Just settingsCancelNewPluginUrl)


pluginsPanelWithNewJsForm :: [StaticPlugin] -> Set Text -> Maybe Text -> Text -> Text -> Html ()
pluginsPanelWithNewJsForm ps addedNames mErr name source =
  div_ [id_ pluginsPanelId, class_ "plugin-panel"] do
    traverse_ (pluginRow addedNames) ps
    newJsPluginForm mErr name source


-- | A name and the code, saved by the form's own request (`attrs`).
jsPluginEditor :: [Attribute] -> Maybe Text -> Text -> Text -> Text -> Maybe Text -> Html ()
jsPluginEditor attrs mErr name source submit mCancelUrl =
  form_ (class_ "js-plugin-editor" : attrs) do
    input_ [ type_ "text", name_ "name", value_ name, placeholder_ "Name", class_ "form-control"
           , required_ "", autocomplete_ "off" ]
    textarea_ [ name_ "source", class_ "code-textarea", spellcheck_ "false", rows_ "14" ] (toHtml source)
    p_ [class_ "settings-hint"] "Runs in the browser of everyone who opens noodleOS, like a plugin_js file."
    div_ [class_ "plugin-editor-footer"] do
      case mErr of
        Nothing  -> mempty
        Just err -> div_ [class_ "plugin-editor-error"] do
          i_ [class_ "bx bx-error-circle"] mempty; " "; toHtml err
      forM_ mCancelUrl \url ->
        button_ [ type_ "button", class_ "btn btn-sm"
                , term "hx-get" url
                , term "hx-target" ("#" <> pluginsPanelId)
                , term "hx-swap" "outerHTML"
                ] "Cancel"
      button_ [type_ "submit", class_ "btn btn-accent btn-sm"] do
        i_ [class_ "bx bx-save"] mempty; " " <> toHtml submit


------------------------------------
-- Targets section
------------------------------------


settingsTargetsSection :: [(TargetId, AnyTarget)] -> Set TargetId -> Html ()
settingsTargetsSection allTargets staticTids =
  div_ [id_ targetsListId, class_ "settings-targets-list"] do
    traverse_ (targetRow staticTids) (filter (not . isHome . snd) allTargets)
  where
    -- Home is built in (not a backend): nothing to configure or remove.
    isHome t = isNothing (targetDisplay t)


targetRow :: Set TargetId -> (TargetId, AnyTarget) -> Html ()
targetRow staticTids (tid, t) =
  div_ [class_ "target-row"] do
    div_ [class_ "target-row-info"] do
      icon
      span_ [class_ "target-row-name"] label
    if set_member tid staticTids
      then i_ [class_ "bx bx-lock-alt"] mempty
      else button_ [ class_ "btn btn-icon btn-urgent"
                   , term "hx-delete" (settingsDeleteTargetUrl tid)
                   , term "hx-target" ("#" <> targetsListId)
                   , term "hx-swap" "outerHTML"
                   , term "hx-confirm" "Remove this target?"
                   ] (i_ [class_ "bx bx-trash"] mempty)
  where
    -- "fs: projects": the backend, then the short name for configured
    -- targets and the full location for ones added here.
    (icon, label) = case (targetDisplay t, targetConfig t) of
      (Just d, Just (kind, _)) ->
        ( i_ [class_ ("bx " <> d.icon)] mempty
        , toHtml (kind <> ": " <> if set_member tid staticTids then d.name else d.location) )
      _ -> (mempty, mempty)


addTargetForm :: [SomeBackend] -> Html ()
addTargetForm backends =
  form_ [ class_ "add-target-form"
        , term "hx-post" settingsAddTargetUrl
        , term "hx-target" ("#" <> targetsListId)
        , term "hx-swap" "outerHTML"
        ] do
    -- One choice per backend, and its fields (Backend.fields). Only the chosen
    -- backend's are shown and sent: the others' fieldsets are disabled.
    select_ [ name_ "type", class_ "form-control form-select"
            , onchange_ "this.form.querySelectorAll('[data-backend]').forEach(f => { f.disabled = f.hidden = f.dataset.backend !== this.value; })"
            ] do
      traverse_ (\(SomeBackend b) -> option_ [value_ b.name] (toHtml b.label)) backends
    forM_ (zip [0 :: Int ..] backends) \(n, SomeBackend b) ->
      fieldset_ ([ class_ "add-target-fields", data_ "backend" b.name ] <> [ a | n > 0, a <- [disabled_ "", hidden_ ""] ]) do
        forM_ b.fields \f ->
          input_ ([ class_ "form-control", name_ f.key, placeholder_ f.placeholder, title_ f.label ]
                  <> [ required_ "" | f.required ])
    button_ [type_ "submit", class_ "btn btn-accent"] do
      i_ [class_ "bx bx-plus"] mempty; " Add Target"


------------------------------------
-- Appearance section
------------------------------------


-- | The wallpaper behind the Home desktop. It lives in this browser only
-- (js/wallpaper.ts keeps it in IndexedDB), so nothing here goes to the server.
wallpaperSection :: Html ()
wallpaperSection = do
  p_ [class_ "settings-hint"]
    "Shown behind the Home desktop. Kept in this browser only: other browsers and devices keep their own."
  div_ [class_ "wallpaper-settings"] do
    div_ [class_ "wallpaper-preview"] do
      span_ [class_ "wallpaper-preview-empty"] "No wallpaper"
    div_ [class_ "wallpaper-actions"] do
      label_ [class_ "btn btn-secondary"] do
        input_ [type_ "file", accept_ "image/*", id_ "wallpaper-input", hidden_ ""]
        i_ [class_ "bx bx-upload"] mempty
        " Choose image…"
      button_ [ type_ "button", class_ "btn btn-danger wallpaper-remove"
              , term "data-action" "wallpaper-remove" ] do
        i_ [class_ "bx bx-trash"] mempty
        " Remove"


settingsAppearanceSection :: Theme -> Locale -> Html ()
settingsAppearanceSection theme locale =
  div_ [id_ appearanceSectionId, class_ "settings-appearance", term "data-default-theme" (txt_pack (show theme))] do
    form_ [ term "hx-post" settingsUpdateAppearanceUrl
          , term "hx-target" ("#" <> appearanceSectionId)
          , term "hx-swap" "outerHTML"
          ] do
      div_ [class_ "appearance-row"] do
        label_ [class_ "appearance-label"] "Default Theme"
        div_ [class_ "appearance-options"] do
          label_ [class_ "radio-label"] do
            input_ $ [type_ "radio", name_ "theme", value_ "dark"]
                  <> [checked_ | theme == Dark]
            " Dark"
          label_ [class_ "radio-label"] do
            input_ $ [type_ "radio", name_ "theme", value_ "light"]
                  <> [checked_ | theme == Light]
            " Light"
      div_ [class_ "appearance-row"] do
        label_ [class_ "appearance-label"] "Default Language"
        select_ [name_ "locale", class_ "form-control form-select"] do
          opt EN    "English"
          opt ZH_CN "简体中文"
          opt ZH_TW "繁體中文 (TW)"
          opt ZH_HK "繁體中文 (HK)"
          opt JA    "日本語"
          opt ES    "Español"
          opt FR    "Français"
          opt DE    "Deutsch"
          opt KO    "한국어"
          opt RU    "Русский"
          opt PT    "Português"
          opt IT    "Italiano"
      button_ [type_ "submit", class_ "btn btn-accent"] "Apply"
  where
    opt l lbl =
      option_ ([value_ (localeVal l)] <> [selected_ "selected" | l == locale]) lbl
    localeVal EN    = "en"
    localeVal ZH_CN = "zh_cn"
    localeVal ZH_TW = "zh_tw"
    localeVal ZH_HK = "zh_hk"
    localeVal JA    = "ja"
    localeVal ES    = "es"
    localeVal FR    = "fr"
    localeVal DE    = "de"
    localeVal KO    = "ko"
    localeVal RU    = "ru"
    localeVal PT    = "pt"
    localeVal IT    = "it"
