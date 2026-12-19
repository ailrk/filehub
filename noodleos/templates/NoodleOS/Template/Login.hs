{-# LANGUAGE NamedFieldPuns #-}
module NoodleOS.Template.Login (login, login', loginFailed) where

import NoodleOS.Prelude
import NoodleOS.Template.Say (Saying, saying, tr, say_, filled)
import Control.Monad.Reader (asks)
import NoodleOS.Auth.Types (OIDCAuthProviders(..), Provider(..))
import NoodleOS.Locale (Phrase(..), phrase)
import NoodleOS.Routes (Api(..), apiLinks)
import NoodleOS.Template (Template, TemplateContext(..))
import NoodleOS.Template.Common (themeHead, themeToggleFace)
import Lucid
import Lucid.Htmx (HxPost(..), hxTarget, HxSwap (..), Swap (..))
import Servant.Extended (linkToText)


login :: Saying => Template (Html ())
login = do
  html <- login'
  pure do
    themeHead
    script_ [ src_ "/static/htmx2.0.3.js" ] ("" :: Text)
    script_ [ src_ "/static/theme.js", type_ "module" ] ("" :: Text)
    meta_   [ name_ "viewport", content_ "width=device-width, initial-scale=1.0, viewport-fit=cover" ]
    link_   [ rel_ "stylesheet", href_ "/static/login.css" ]
    link_   [ rel_ "stylesheet", href_ "/static/boxicons2.1.4.css" ]
    link_   [ rel_ "icon", type_ "image/png", href_ "/favicon-96x96.png", sizes_ "96x96"]
    link_   [ rel_ "shortcut icon", href_ "/favicon.ico"]
    html


-- | The login form; or, while there's no admin, the form that makes one.
login' :: Saying => Template (Html ())
login' = do
  needsSetup <- asks (.needsSetup)
  if needsSetup then setup' else signIn'


-- | Making the first admin (NoodleOS.Users): the setup secret from the config
-- proves who may, then a name and a password. Where OIDC is configured, an
-- email instead of a password makes an admin who signs in through it.
-- (In English only: it's seen once, by whoever installs noodleOS.)
setup' :: Saying => Template (Html ())
setup' = do
  OIDCAuthProviders providers <- asks (.oidcAuthProviders)
  themeBtn' <- themeBtn
  pure do
    div_ [ id_ "login" ] do
      div_ [ id_ "top-bar" ] themeBtn'
      div_ [ id_ "login-form" ] do
        div_ [ class_ "login-brand" ] do
          img_ [ src_ "/static/favicon-96x96.png", alt_ "", class_ "login-brand-logo" ]
          span_ (say_ "Set up noodleOS")
        form_ [ hxPost @Text "/setup"
              , hxTarget "#login-error"
              , hxSwap OuterHTML
              , class_ "panel "
              , autocomplete_ "off"
              ] do
          p_ [ class_ "login-hint" ] (say_ "Make the admin account. The setup secret is the one in noodleOS's config (setup_secret).")
          div_ $ input_ [ type_ "password", name_ "secret", placeholder_ (tr "Setup secret"), autocomplete_ "off", required_ "" ]
          div_ $ input_ [ type_ "text", name_ "name", placeholder_ (tr "Your name"), autocomplete_ "username", required_ "" ]
          div_ $ input_ [ type_ "password", name_ "password", placeholder_ (tr "A password"), autocomplete_ "new-password" ]
          unless (null providers) do
            div_ $ input_ [ type_ "email", name_ "email", placeholder_ (tr "Or your email, to sign in with SSO instead") ]
          div_ [ id_ "login-error", hxTarget "this", hxSwap OuterHTML ] mempty
          div_ do
            button_ [ class_ "login-submit" ] (say_ "Create admin")


signIn' :: Saying => Template (Html ())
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
themeBtn = pure do
  button_ [ class_ "btn btn-control", type_ "button", term "data-action" "toggle-theme" ] (themeToggleFace Nothing)


loginFailed :: Saying => Maybe Text -> Template (Html ())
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
