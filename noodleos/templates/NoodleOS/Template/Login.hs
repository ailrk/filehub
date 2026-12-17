{-# LANGUAGE NamedFieldPuns #-}
module NoodleOS.Template.Login (login, login', loginFailed) where

import NoodleOS.Prelude
import Control.Monad.Reader (asks)
import NoodleOS.Auth.Types (OIDCAuthProviders(..), Provider(..))
import NoodleOS.Locale (Phrase(..), phrase)
import NoodleOS.Routes (Api(..), apiLinks)
import NoodleOS.Template (Template, TemplateContext(..))
import NoodleOS.Theme (Theme(..))
import Lucid
import Lucid.Htmx (HxPost(..), hxTarget, HxSwap (..), Swap (..), hxGet)
import Servant.Extended (linkToText)
import NoodleOS.Template.Htmx (asHtmx)


login :: Template (Html ())
login = do
  html <- login'
  pure do
    script_ [ src_ "/static/htmx2.0.3.js" ] ("" :: Text)
    meta_   [ name_ "viewport", content_ "width=device-width, initial-scale=1.0, viewport-fit=cover" ]
    link_   [ rel_ "stylesheet", href_ "/static/login.css" ]
    link_   [ rel_ "stylesheet", href_ "/static/boxicons2.1.4.css" ]
    link_   [ rel_ "icon", type_ "image/png", href_ "/favicon-96x96.png", sizes_ "96x96"]
    link_   [ rel_ "shortcut icon", href_ "/favicon.ico"]
    link_   [ rel_ "stylesheet", href_ "/theme.css" ]
    html


-- | The login form; or, while there's no admin, the form that makes one.
login' :: Template (Html ())
login' = do
  needsSetup <- asks (.needsSetup)
  if needsSetup then setup' else signIn'


-- | Making the first admin (NoodleOS.Users): the setup secret from the config
-- proves who may, then a name and a password. Where OIDC is configured, an
-- email instead of a password makes an admin who signs in through it.
-- (In English only: it's seen once, by whoever installs noodleOS.)
setup' :: Template (Html ())
setup' = do
  OIDCAuthProviders providers <- asks (.oidcAuthProviders)
  themeBtn' <- themeBtn
  pure do
    div_ [ id_ "login" ] do
      div_ [ id_ "top-bar" ] themeBtn'
      div_ [ id_ "login-form" ] do
        div_ [ class_ "login-brand" ] do
          img_ [ src_ "/static/favicon-96x96.png", alt_ "", class_ "login-brand-logo" ]
          span_ "Set up noodleOS"
        form_ [ hxPost @Text "/setup"
              , hxTarget "#login-error"
              , hxSwap OuterHTML
              , class_ "panel "
              , autocomplete_ "off"
              ] do
          p_ [ class_ "login-hint" ] "Make the admin account. The setup secret is the one in noodleOS's config (setup_secret)."
          div_ $ input_ [ type_ "password", name_ "secret", placeholder_ "Setup secret", autocomplete_ "off", required_ "" ]
          div_ $ input_ [ type_ "text", name_ "name", placeholder_ "Your name", autocomplete_ "username", required_ "" ]
          div_ $ input_ [ type_ "password", name_ "password", placeholder_ "A password", autocomplete_ "new-password" ]
          unless (null providers) do
            div_ $ input_ [ type_ "email", name_ "email", placeholder_ "Or your email, to sign in with SSO instead" ]
          div_ [ id_ "login-error", hxTarget "this", hxSwap OuterHTML ] mempty
          div_ do
            button_ [ class_ "login-submit" ] "Create admin"


signIn' :: Template (Html ())
signIn' = do
  OIDCAuthProviders providers <- asks (.oidcAuthProviders)
  Phrase
    { login_button
    , login_or
    , login_password
    , login_username } <- phrase <$> asks (.locale)
  themeBtn' <- themeBtn
  pure do
    div_ [ id_ "login"  ] do
      div_ [ id_ "top-bar" ] do
        themeBtn'

      div_ [ id_ "login-form" ] do
        div_ [ class_ "login-brand" ] do
          img_ [ src_ "/static/favicon-96x96.png", alt_ "", class_ "login-brand-logo" ]
          span_ "noodleOS"
        form_ [ hxPost @Text "/login"
              , hxTarget "#login-error"
              , hxSwap OuterHTML
              , class_ "panel "
              , autocomplete_ "off"
              ] do
          div_ do
            input_ [ type_ "text"
                   , id_ "username"
                   , name_ "username"
                   , placeholder_ login_username
                   , autocomplete_ "new-password"
                   ]
          div_ do
            input_ [ type_ "password"
                   , id_ "password"
                   , name_ "password"
                   , placeholder_ login_password
                   , autocomplete_ "off"
                   ]
          div_ [ id_ "login-error"
               , hxTarget "this"
               , hxSwap OuterHTML
               ] mempty
          div_ do
            button_ [ class_ "login-submit" ] (toHtml login_button)
        when (not (null providers)) do
          div_ [ class_ "or-sep "] (toHtml login_or)
          div_ [ class_ "panel oidc " ] do
            forM_ providers \provider -> do
              button_ [ onclick_ (mconcat ["window.location.href='", (linkToText (apiLinks.loginAuthOIDCRedirect provider.name)), "'"]) ]
                (toHtml provider.name)





themeBtn :: Template (Html ())
themeBtn = do
  theme <- asks (.theme)
  pure do
    case theme of
      Light -> do
        button_ (asHtmx @"loginToggleTheme" hxGet ()
                [ class_ "btn btn-control"
                , type_ "submit"
                ]) do
          i_ [ class_ "bx bxs-moon" ] mempty
      Dark -> do
        button_ (asHtmx @"loginToggleTheme" hxGet ()
                [ class_ "btn btn-control"
                , type_ "submit"
                , hxGet apiLinks.loginToggleTheme
                , hxTarget "#login"
                , hxSwap OuterHTML
                ]) do
          i_ [ class_ "bx bxs-sun" ] mempty


loginFailed :: Maybe Text -> Template (Html ())
loginFailed mMsg = do
  Phrase
    { login_error } <- phrase <$> asks (.locale)
  pure do
    div_ [ id_ "login-error"
         , class_ "show fade-in "
         , hxTarget "this"
         , hxSwap OuterHTML
         ] do
      span_ (toHtml (fromMaybe login_error mMsg))
