{-# LANGUAGE LambdaCase #-}
-- | The Profile tab of Settings: who you are, and your sessions.
--
-- Everything here is derived, nothing is stored: the name and picture come
-- from the login (the OIDC token's claims, or the login name), and the
-- sessions are the ones the server holds in memory. NoodleOS.Server.Profile
-- gathers the data.
module NoodleOS.Template.Profile
  ( ProfileView(..)
  , SessionView(..)
  , profileTab
  , sessionsList
  , sessionsListId
  , endSessionUrl
  , picture
  ) where

import NoodleOS.Prelude
import NoodleOS.Template.Say (Saying, saying, tr, say_, filled)
import Lucid


data ProfileView = ProfileView
  { displayName :: Text
  , detail      :: Maybe Text   -- ^ under the name: the email, or the login name
  , method      :: Text         -- ^ how you signed in
  , picture     :: Maybe Text   -- ^ their picture's URL: the one they uploaded, else the login's (OIDC "picture"); else initials
  , uploaded    :: Bool         -- ^ the picture is one they uploaded (so it can be removed)
  , signedIn    :: Bool         -- ^ someone is: a guest has no picture to set
  , readOnly    :: Bool
  , sessions    :: [SessionView]
  }


data SessionView = SessionView
  { key      :: Text            -- ^ the session's id, to end it
  , current  :: Bool            -- ^ this browser
  , browser  :: Text            -- ^ e.g. "Firefox on Linux"
  , device   :: Text            -- ^ desktop, mobile, …
  , address  :: Maybe Text
  , lastSeen :: Text            -- ^ e.g. "active 3 min ago"
  }


sessionsListId :: Text
sessionsListId = "profile-sessions"

endSessionUrl :: Text -> Text
endSessionUrl k = "/profile/sessions/end?session=" <> k


profileTab :: Saying => ProfileView -> Html ()
profileTab p = do
  div_ [class_ "profile-card"] do
    picture p
    div_ [class_ "profile-who"] do
      div_ [class_ "profile-name"] (toHtml p.displayName)
      traverse_ (div_ [class_ "profile-detail"] . toHtml) p.detail
      div_ [class_ "profile-tags"] do
        span_ [class_ "profile-tag"] do
          i_ [class_ "bx bx-key"] mempty
          toHtml p.method
        when p.readOnly do
          span_ [class_ "profile-tag"] do
            i_ [class_ "bx bx-lock-alt"] mempty
            say_ "Read-only"
  h4_ [class_ "profile-subtitle"] (say_ "Sessions")
  p_ [class_ "settings-hint"] (say_ "Where you're signed in right now. Ending a session signs that browser out.")
  sessionsList p.sessions


-- | The picture, with the ways to change it: choose one (js/avatar.ts cuts
-- it square and sends it), or remove the one uploaded. Both answer with this.
picture :: Saying => ProfileView -> Html ()
picture p =
  div_ [id_ "profile-picture", class_ "profile-picture"] do
    avatar p
    when p.signedIn do
      label_ [class_ "profile-picture-btn", title_ (tr "Choose a picture")] do
        input_ [type_ "file", accept_ "image/*", id_ "avatar-input", hidden_ ""]
        i_ [class_ "bx bx-camera"] mempty
      when p.uploaded do
        button_ [ type_ "button", class_ "profile-picture-btn profile-picture-remove", title_ (tr "Remove your picture")
                , term "hx-delete" "/avatar", term "hx-target" "#profile-picture", term "hx-swap" "outerHTML" ] do
          i_ [class_ "bx bx-x"] mempty


-- | The picture, or the initials on a colour picked from the name.
avatar :: ProfileView -> Html ()
avatar p = case p.picture of
  Just url -> img_ [class_ "profile-avatar", src_ url, alt_ "", term "referrerpolicy" "no-referrer"]
  Nothing  ->
    div_ [ class_ "profile-avatar profile-avatar-initials"
         , style_ ("--avatar-hue:" <> txt_pack (show hue))
         ] (toHtml (initials p.displayName))
  where
    hue = sum (map fromEnum (txt_unpack p.displayName)) * 47 `mod` 360 :: Int


initials :: Text -> Text
initials name = case txt_words name of
  (a : b : _) -> txt_toUpper (txt_take 1 a <> txt_take 1 b)
  [a]         -> txt_toUpper (txt_take 2 a)
  []          -> "?"


sessionsList :: Saying => [SessionView] -> Html ()
sessionsList ss =
  div_ [id_ sessionsListId, class_ "profile-sessions"] do
    forM_ ss \s ->
      div_ [class_ ("profile-session" <> if s.current then " current" else "")] do
        i_ [class_ ("bx " <> deviceIcon s.device)] mempty
        div_ [class_ "profile-session-info"] do
          div_ [class_ "profile-session-title"] do
            toHtml s.browser
            when s.current do
              span_ [class_ "profile-session-here"] (say_ "This browser")
          div_ [class_ "profile-session-meta"] do
            toHtml (txt_intercalate " · " (catMaybes [s.address, Just s.lastSeen]))
        unless s.current do
          button_ [ class_ "btn btn-danger btn-sm"
                  , term "hx-post" (endSessionUrl s.key)
                  , term "hx-target" ("#" <> sessionsListId)
                  , term "hx-swap" "outerHTML"
                  , term "hx-confirm" (filled "Sign out {browser}?" [("browser", s.browser)])
                  ] (say_ "Sign out")
  where
    deviceIcon = \case
      "mobile" -> "bx-mobile"
      "tablet" -> "bx-tab"
      _        -> "bx-desktop"
