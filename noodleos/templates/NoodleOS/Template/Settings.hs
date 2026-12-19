module NoodleOS.Template.Settings
  ( settingsPanel
  , addPluginForm
  , addPluginClosed
  , jsPluginVersions
  , addedJsList
  , defaultLanguageSection
  , settingsTargetsSection
  ) where

import NoodleOS.Prelude
import NoodleOS.Template.Say (Saying, saying, tr, say_, filled)
import NoodleOS.Locale (Locale)
import NoodleOS.Locale qualified as Locale
import NoodleOS.Plugin (JsPluginSource(..))
import NoodleOS.Plugin qualified as Plugin
import NoodleOS.Plugin.Versions (Version(..))
import NoodleOS.Plugin.Versions qualified as Versions
import NoodleOS.UsersPlugin qualified as UsersPlugin
import NoodleOS.Template.Profile (ProfileView, profileTab)
import Lucid
import NoodleOS.Backend (Backend(..), Field(..), SomeBackend(..), TargetDisplay(..), targetConfig, targetDisplay)
import NoodleOS.Target.Types (AnyTarget, TargetId)
import Web.HttpApiData (toUrlPiece)
import NoodleOS.Routes (Api(..), apiLinks)
import Servant.Extended (linkToText)


------------------------------------
-- URL helpers
------------------------------------


settingsExportUrl :: Text
settingsExportUrl = "/settings/export"

settingsAddJsPluginUrl :: Text
settingsAddJsPluginUrl = "/settings/js-plugins"

-- Plugin names go in the path: typed links percent-encode them ("/", "?", "#", "%").
settingsDeleteJsPluginUrl :: Text -> Text
settingsDeleteJsPluginUrl = linkToText . apiLinks.settingsDeleteJsPlugin

settingsJsPluginVersionsUrl :: Text -> Text
settingsJsPluginVersionsUrl = linkToText . apiLinks.settingsJsPluginVersions

settingsRestoreJsPluginUrl :: Text -> Text -> Text
settingsRestoreJsPluginUrl name = linkToText . apiLinks.settingsRestoreJsPlugin name

settingsAddTargetUrl :: Text
settingsAddTargetUrl = "/settings/targets"

settingsDeleteTargetUrl :: TargetId -> Text
settingsDeleteTargetUrl tid = "/settings/targets/" <> toUrlPiece tid



------------------------------------
-- IDs
------------------------------------


targetsListId :: Text
targetsListId = "settings-targets"

defaultLanguageId :: Text
defaultLanguageId = "settings-default-language"


------------------------------------
-- Settings panel (shown in a window, see js/main.ts)
------------------------------------


settingsPanel
  :: Saying
  => Bool             -- ^ an admin's: with Plugins, Targets and the defaults for everyone
  -> ProfileView
  -> [Text]           -- ^ the JS plugin files (plugin_js), by name
  -> [JsPluginSource] -- ^ JavaScript added here
  -> [SomeBackend]    -- ^ every backend, the plugins' too: Add Target offers them
  -> [(TargetId, AnyTarget)]
  -> Set TargetId
  -> Locale           -- ^ one's own language
  -> Locale           -- ^ that of those who haven't picked one
  -> Html ()
settingsPanel admin profile jsFiles addedJs allBackends' allTargets staticTids ownLocale defaultLocale =
  -- Tabs without script: a radio per tab, CSS shows the checked one's panel
  -- (see "Settings tabs" in style.css), so htmx swaps inside panels keep working.
  div_ [class_ "settings-panel settings-tabs"] do
    div_ [class_ "settings-tab-bar", role_ "tablist"] do
      tab "profile"    "bx-user"    (tr "Profile")    True
      when admin do
        tab "plugins"    "bx-plug"    (tr "Plugins")    False
        tab "targets"    "bx-data"    (tr "Storage")    False
      tab "appearance" "bx-palette" (tr "Appearance") False
      tab "history"    "bx-history" (tr "History")    False
      tab "debug"      "bx-bug-alt" (tr "Debug")      False
    div_ [class_ "settings-body"] do
      panel "profile" do
        profileTab profile

      when admin $ panel "plugins" do
        -- Files dropped anywhere on the tab are tried and added (js/hdesktop/pluginInstall.ts).
        div_ [class_ "plugin-tab", data_ "plugin-drop" ""] do
          -- Finding one among many, and adding one, come first. The add form
          -- opens without script: the checkbox shows it ("Plugins" in style.css).
          addPluginToggle
          div_ [class_ "plugin-bar"] do
            -- js/hdesktop/pluginList.ts hides the rows that don't match.
            input_ [ type_ "search", id_ "plugin-search", class_ "form-control"
                   , placeholder_ (tr "Search plugins"), term "aria-label" (tr "Search plugins"), autocomplete_ "off" ]
            label_ [ term "for" addPluginToggleId, class_ "btn btn-accent", role_ "button"
                   , title_ (tr "Type one in") ] do
              i_ [class_ "bx bx-plus"] mempty; " "; say_ "Add plugin"
          addPluginForm Nothing "" Plugin.jsPluginHint
          -- Where to drop them, to be seen; clicked, it asks for files.
          label_ [class_ "plugin-drop"] do
            i_ [class_ "bx bx-upload"] mempty
            span_ (say_ "Drop plugin files (.js) here to install them, or click to choose.")
            input_ [type_ "file", accept_ ".js,.mjs,text/javascript", multiple_ "", hidden_ ""]
          div_ [id_ "plugin-drop-result", class_ "plugin-drop-result"] mempty
          -- A plugin is a row that opens. Those from files only exist once the
          -- browser has run them: js/hdesktop/pluginList.ts draws them.
          pluginGroup (tr "Added") do
            addedJsList addedJs
          pluginGroup (tr "From files") do
            div_ [class_ "plugin-rows", data_ "plugin-files" (txt_intercalate "\n" jsFiles), data_ "takes-unfiled" ""] mempty
          pluginGroup (tr "Built in") do
            builtinPlugins
            -- The JavaScript that comes with noodleOS: a plugin file like the config's, where it's loaded.
            div_ [class_ "plugin-rows", data_ "plugin-files" UsersPlugin.usersPluginFile.file] mempty
          p_ [id_ "plugin-search-none", class_ "settings-hint", hidden_ ""] (say_ "No plugin matches.")
          -- Which editor "Edit" opens, when there's a choice (js/hdesktop/pluginList.ts knows the editors there are).
          div_ [id_ "plugin-editor-choice", class_ "plugin-editor-choice"] mempty

      when admin $ panel "targets" do
        settingsTargetsSection allTargets staticTids
        addTargetForm allBackends'

      panel "appearance" do
        section_ [class_ "settings-section"] do
          h3_ [class_ "settings-section-title"] do
            i_ [class_ "bx bx-palette"] mempty; " "; say_ "Theme"
          themeSection

        hr_ [class_ "settings-divider"]

        section_ [class_ "settings-section"] do
          h3_ [class_ "settings-section-title"] do
            i_ [class_ "bx bx-globe"] mempty; " "; say_ "Language"
          languageSection ownLocale
          when admin (defaultLanguageSection defaultLocale)

        hr_ [class_ "settings-divider"]

        section_ [class_ "settings-section"] do
          h3_ [class_ "settings-section-title"] do
            i_ [class_ "bx bx-image"] mempty; " "; say_ "Wallpaper"
          wallpaperSection

        -- The export is an admin's (the server refuses it to anyone else).
        when admin do
          hr_ [class_ "settings-divider"]

          section_ [class_ "settings-section"] do
            h3_ [class_ "settings-section-title"] do
              i_ [class_ "bx bx-export"] mempty; " "; say_ "Export"
            p_ [class_ "settings-hint"]
              (say_ "Download what was changed here as a TOML config file.")
            a_ [ href_ settingsExportUrl
               , class_ "btn btn-secondary"
               , term "download" "settings.toml"
               ] do
              i_ [class_ "bx bx-download"] mempty; " settings.toml"

      -- What was done to files (NoodleOS.Server.History): asked for each time the tab is chosen.
      panel "history" do
        div_ [ class_ "settings-history"
             , term "hx-get" "/settings/history"
             , term "hx-trigger" "change from:#settings-tab-history"
             , term "hx-swap" "innerHTML" ] mempty

      -- Drawn by the page (js/hdesktop/debugPanel.ts): most of it is the browser's own.
      panel "debug" (div_ [id_ "settings-debug"] mempty)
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


-- | How a plugin's windows sync, with the badge windows show in their titlebar
-- (syncLevelBadge in js/hdesktop/workspace.ts has the same icons and words).
data SyncLevel = Local | Live

syncBadge :: Saying => SyncLevel -> Html ()
syncBadge level =
  span_ [ class_ "noodleos-window-badge plugin-sync", data_ "tone" tone, title_ label, term "aria-label" label ] do
    i_ [class_ ("bx " <> icon)] mempty
  where
    (icon, tone, label) = case level of
      Local -> ("bx-desktop",   "normal", tr "Local to this tab: not synced")
      Live  -> ("bx-git-merge", "live",   tr "Live: shared plugin state (CRDT), follows you across tabs and devices")


-- | A titled group of plugin rows.
pluginGroup :: Text -> Html () -> Html ()
pluginGroup title body =
  section_ [class_ "plugin-group"] do
    h3_ [class_ "plugin-group-title"] (toHtml title)
    body


-- | One plugin: a row saying what it is, that opens (js/hdesktop/pluginList.ts)
-- to show the rest. `shown` follows the name in the row; js/hdesktop/pluginList.ts
-- draws the same rows for plugins from files.
pluginRow :: [Attribute] -> Text -> Html () -> Html () -> Html ()
pluginRow attrs name shown rest =
  div_ (class_ "plugin-item" : attrs) do
    div_ [class_ "plugin-item-header"] do
      span_ [class_ "plugin-item-toggle"] $ i_ [class_ "bx bx-chevron-right"] mempty
      span_ [class_ "plugin-item-name"] (toHtml name)
      shown
    div_ [class_ "plugin-item-body"] rest


-- | The plugins that come with noodleOS.
builtinPlugins :: Saying => Html ()
builtinPlugins =
  div_ [class_ "plugin-rows"] do
    row (tr "Viewer") "/static/viewer.js" (tr "Opens images, videos and audio; its place follows you across tabs and devices.")
      [tr "Images", tr "Videos", tr "Audio"]
    row (tr "Text editor") "/static/hdesktop/editor.js" (tr "Opens text files; several people can edit the same file at once.")
      [tr "Text files"]
  where
    -- `code`: where its code is, to be read (js/hdesktop/pluginScripts.ts).
    row :: Text -> Text -> Text -> [Text] -> Html ()
    row name code desc opens =
      pluginRow [] name
        do span_ [class_ "plugin-item-summary"] (toHtml desc)
           button_ [ class_ "btn btn-icon btn-xs", title_ (tr "Read its code"), term "aria-label" (tr "Read its code")
                   , data_ "view-url" code, data_ "name" name ] (i_ [class_ "bx bx-code-alt"] mempty)
           syncBadge Live
        do p_ [class_ "plugin-desc"] (toHtml desc)
           div_ [class_ "plugin-chips"] do
             forM_ opens \o -> span_ [class_ "plugin-chip"] do
               i_ [class_ "bx bx-show"] mempty
               toHtml (filled "Opens {what}" [("what", txt_toLower o)])


------------------------------------
-- Plugins added here
------------------------------------


addedJsListId :: Text
addedJsListId = "settings-js-added"


-- | The JavaScript plugins added in Settings. js/hdesktop/pluginList.ts fills
-- in what each adds, its badge and errors. "Edit" opens the code, named by
-- its hash, in the editor chosen (js/hdesktop/pluginScripts.ts).
addedJsList :: Saying => [JsPluginSource] -> Html ()
addedJsList added =
  div_ [id_ addedJsListId, class_ "plugin-rows"] do
    when (null added) do
      p_ [class_ "settings-hint"] (say_ "None yet. Add one above, or drop its file.")
    forM_ added \p -> do
      let hash = Versions.hashOf p.source
      pluginRow [data_ "js-file" (Plugin.addedJsKey p.name)] p.name
        do span_ [class_ "plugin-item-summary"] mempty
           span_ [class_ "plugin-sync-slot"] mempty
           code_ [class_ "plugin-hash", title_ (tr "The hash of its code: what this version is known by")] (toHtml (shortHash hash))
           button_ [ class_ "btn btn-icon btn-xs", title_ (tr "Edit its code"), term "aria-label" (tr "Edit its code")
                   , data_ "edit-plugin" p.name, data_ "hash" hash ] (i_ [class_ "bx bx-edit"] mempty)
           button_ [ class_ "btn btn-icon btn-urgent btn-xs", title_ (tr "Delete"), term "aria-label" (tr "Delete")
                   , term "hx-delete" (settingsDeleteJsPluginUrl p.name)
                   , term "hx-target" ("#" <> addedJsListId)
                   , term "hx-swap" "outerHTML"
                   , term "hx-confirm" (filled "Delete plugin \"{name}\"?" [("name", p.name)])
                   ] (i_ [class_ "bx bx-trash"] mempty)
        do p_ [class_ "plugin-desc"] mempty
           div_ [class_ "plugin-chips"] mempty
           -- Asked for each time it's opened (`jsPluginVersions`): they change with every save.
           details_ [ class_ "plugin-versions"
                    , term "hx-get" (settingsJsPluginVersionsUrl p.name)
                    , term "hx-trigger" "toggle[this.open]"
                    , term "hx-target" "find .plugin-versions-list" ] do
             summary_ (say_ "Versions")
             div_ [class_ "plugin-versions-list"] mempty


-- | As much of a hash as people read.
shortHash :: Text -> Text
shortHash = txt_take 10


-- | The codes a plugin has had, newest first: the first is its code now, any
-- other can be made its code again.
jsPluginVersions :: Saying => Text -> [Version] -> Html ()
jsPluginVersions name versions =
  forM_ (zip [0 :: Int ..] versions) \(n, v) ->
    div_ [class_ "plugin-version"] do
      code_ [class_ "plugin-hash", title_ v.hash] (toHtml (shortHash v.hash))
      span_ [class_ "plugin-version-at"] (toHtml (time_format "%Y-%m-%d %H:%M UTC" v.at))
      span_ [class_ "plugin-version-size"] (toHtml (show (length (txt_lines v.source)) <> " lines"))
      if n == 0
        then span_ [class_ "plugin-chip"] "current"
        else button_ [ class_ "btn btn-sm"
                     , term "hx-post" (settingsRestoreJsPluginUrl name v.hash)
                     , term "hx-target" ("#" <> addedJsListId)
                     , term "hx-swap" "outerHTML" ] (say_ "Restore")


addPluginToggleId, addPluginFormId :: Text
addPluginToggleId = "plugin-add-toggle"
addPluginFormId   = "plugin-add-form"


-- | Checked: the add form shows. The "Add plugin" button is its label.
addPluginToggle :: Saying => Html ()
addPluginToggle = input_ [ type_ "checkbox", id_ addPluginToggleId, class_ "plugin-add-toggle", term "aria-hidden" "true", tabindex_ "-1" ]


-- | The form for a new plugin, a name and its code: as typed, with why it
-- wasn't taken, if it wasn't. (One that's there is edited in an editor
-- window: `addedJsList`.)
addPluginForm :: Saying => Maybe Text -> Text -> Text -> Html ()
addPluginForm mErr name source =
  div_ [id_ addPluginFormId, class_ "plugin-add-form"] do
    form_ [ class_ "js-plugin-editor"
          , term "hx-post" settingsAddJsPluginUrl
          , term "hx-target" ("#" <> addPluginFormId)
          , term "hx-swap" "outerHTML" ] do
      input_ [ type_ "text", name_ "name", value_ name, placeholder_ (tr "Name"), class_ "form-control"
             , required_ "", autocomplete_ "off" ]
      textarea_ [ name_ "source", class_ "code-textarea", spellcheck_ "false", rows_ "14" ] (toHtml source)
      p_ [class_ "settings-hint"] (say_ "Runs in the browser of everyone who opens noodleOS, like a plugin_js file.")
      div_ [class_ "plugin-editor-footer"] do
        forM_ mErr \err -> div_ [class_ "plugin-editor-error"] do
          i_ [class_ "bx bx-error-circle"] mempty; " "; toHtml err
        button_ [type_ "submit", class_ "btn btn-accent btn-sm"] do
          i_ [class_ "bx bx-save"] mempty; " "; say_ "Add"


-- | After a plugin was added: the form empty again, and closed.
addPluginClosed :: Saying => Html ()
addPluginClosed = addPluginForm Nothing "" Plugin.jsPluginHint <> addPluginToggle `with` [term "hx-swap-oob" "true"]


------------------------------------
-- Targets section
------------------------------------


settingsTargetsSection :: Saying => [(TargetId, AnyTarget)] -> Set TargetId -> Html ()
settingsTargetsSection allTargets staticTids =
  div_ [id_ targetsListId, class_ "settings-targets-list"] do
    traverse_ (targetRow staticTids) (filter (not . isHome . snd) allTargets)
  where
    -- Home is built in (not a backend): nothing to configure or remove.
    isHome t = isNothing (targetDisplay t)


targetRow :: Saying => Set TargetId -> (TargetId, AnyTarget) -> Html ()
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
                   , term "hx-confirm" (tr "Remove this storage?")
                   ] (i_ [class_ "bx bx-trash"] mempty)
  where
    -- "fs: projects": the backend, then the short name for configured
    -- targets and the full location for ones added here.
    (icon, label) = case (targetDisplay t, targetConfig t) of
      (Just d, Just (kind, _)) ->
        ( i_ [class_ ("bx " <> d.icon)] mempty
        , toHtml (kind <> ": " <> if set_member tid staticTids then d.name else d.location) )
      _ -> (mempty, mempty)


addTargetForm :: Saying => [SomeBackend] -> Html ()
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
      traverse_ (\(SomeBackend b) -> option_ [value_ b.name] (say_ b.label)) backends
    forM_ (zip [0 :: Int ..] backends) \(n, SomeBackend b) ->
      fieldset_ ([ class_ "add-target-fields", data_ "backend" b.name ] <> [ a | n > 0, a <- [disabled_ "", hidden_ ""] ]) do
        forM_ b.fields \f ->
          input_ ([ class_ "form-control", name_ f.key, placeholder_ f.placeholder, title_ (tr f.label) ]
                  <> [ required_ "" | f.required ])
    button_ [type_ "submit", class_ "btn btn-accent"] do
      i_ [class_ "bx bx-plus"] mempty; " "; say_ "Add storage"


------------------------------------
-- Appearance section
------------------------------------


-- | The wallpaper behind the Home desktop. It lives in this browser only
-- (js/wallpaper.ts keeps it in IndexedDB), so nothing here goes to the server.
wallpaperSection :: Saying => Html ()
wallpaperSection = do
  p_ [class_ "settings-hint"]
    (say_ "Shown behind the Home desktop. Kept in this browser only: other browsers and devices keep their own.")
  div_ [class_ "wallpaper-settings"] do
    div_ [class_ "wallpaper-preview"] do
      span_ [class_ "wallpaper-preview-empty"] (say_ "No wallpaper")
    div_ [class_ "wallpaper-actions"] do
      label_ [class_ "btn btn-secondary"] do
        input_ [type_ "file", accept_ "image/*", id_ "wallpaper-input", hidden_ ""]
        i_ [class_ "bx bx-upload"] mempty
        " "; say_ "Choose image…"
      button_ [ type_ "button", class_ "btn btn-danger wallpaper-remove"
              , term "data-action" "wallpaper-remove" ] do
        i_ [class_ "bx bx-trash"] mempty
        " "; say_ "Remove"


-- | Light or dark, for this browser. The buttons are js/theme.ts's: nothing
-- is sent, and the one in use is marked by CSS from the page's data-theme.
themeSection :: Saying => Html ()
themeSection =
  div_ [class_ "appearance-options"] do
    themeChoice "light" "bxs-sun"  (tr "Light")
    themeChoice "dark"  "bxs-moon" (tr "Dark")
  where
    themeChoice :: Text -> Text -> Text -> Html ()
    themeChoice theme icon label =
      button_ [ type_ "button", class_ "btn btn-secondary theme-choice", data_ "set-theme" theme ] do
        i_ [class_ ("bx " <> icon)] mempty; " " <> toHtml label


-- | One's own language: picked, and the page comes back in it (#index), without a reload.
languageSection :: Saying => Locale -> Html ()
languageSection own =
  languageSelect own
    [ term "hx-post" "/settings/language", term "hx-trigger" "change"
    , term "hx-target" "#index", term "hx-swap" "outerHTML", term "aria-label" (tr "Language") ]


-- | The language of those who haven't picked one. An admin's.
defaultLanguageSection :: Saying => Locale -> Html ()
defaultLanguageSection locale =
  div_ [id_ defaultLanguageId, class_ "appearance-row"] do
    label_ [class_ "appearance-label"] (say_ "Language for new sign-ins")
    languageSelect locale
      [ term "hx-post" "/settings/default-language", term "hx-trigger" "change"
      , term "hx-target" ("#" <> defaultLanguageId), term "hx-swap" "outerHTML" ]


languageSelect :: Locale -> [Attribute] -> Html ()
languageSelect chosen attrs =
  select_ ([name_ "locale", class_ "form-control form-select"] <> attrs) do
    forM_ [minBound .. maxBound] \l ->
      option_ ([value_ (Locale.code l)] <> [selected_ "selected" | l == chosen]) (toHtml (Locale.name l))
