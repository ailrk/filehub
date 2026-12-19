{-# LANGUAGE LambdaCase #-}
-- | The Profile tab of Settings (see NoodleOS.Template.Profile): who you are,
-- your picture (NoodleOS.Avatar) and your sessions. But for the picture
-- nothing is stored: it's read from the login and the in-memory session pool.
module NoodleOS.Server.Profile
  ( profileView
  , endSession
  , putAvatar
  , deleteAvatar
  , avatar
  , sessionsOf
  , browserOf
  , displayNameOf
  ) where

import NoodleOS.Prelude
import Control.Monad (mfilter)
import Control.Monad.Reader (ask)
import Data.Ord (Down(..))
import Data.UUID qualified as UUID
import NoodleOS.ActiveUser (ActiveUser(..))
import NoodleOS.ActiveUser qualified as ActiveUser
import NoodleOS.Auth.Method (Method(..))
import NoodleOS.Auth.Method qualified as Method
import NoodleOS.Auth.Types (AuthId, Auth(..), Username(..), authIdFromKey)
import NoodleOS.Avatar (Avatar(..))
import NoodleOS.Avatar qualified as Avatar
import NoodleOS.Error (NoodleOSError(..))
import NoodleOS.Display (DeviceType(..))
import NoodleOS.Env qualified as Env
import NoodleOS.Server.Handler (ConfirmLogin)
import NoodleOS.Monad (NoodleOS)
import NoodleOS.Session (SessionId(..), Session(..), requireUser, withSession)
import NoodleOS.Session.Types qualified as Session
import NoodleOS.Template.Profile (ProfileView(..), SessionView(..))
import NoodleOS.Template.Profile qualified as Template
import NoodleOS.Types (Env(..))
import Lucid (Html)
import NoodleOS.Server.Util (badRequest, inLanguageOf, inDefaultLanguage)
import NoodleOS.Template.Say (Saying, saying, tr, filled)
import Servant (Header, Headers, addHeader, err404, errBody)
import Network.URI (parseURI, uriAuthority, uriRegName)


profileView :: SessionId -> NoodleOS ProfileView
profileView sessionId = do
  env   <- ask
  me    <- withSession sessionId pure
  now   <- liftIO time_now
  all'  <- map_elems <$> readTVarIO env.sessionPool.pool
  mUser <- maybe (pure Nothing) ActiveUser.lookupUser me.authId
  let mine = case me.authId of
        Nothing  -> [me]
        Just aid -> filter (\s -> s.authId == Just aid && s.expireDate > now) all'
      -- This browser first, then the most recently active.
      ordered = sortOn (\s -> (s.sessionId /= sessionId, Down s.lastSeen)) mine
  -- A user made through an auth plugin: say which checks their password.
  users <- readTVarIO env.users
  known <- Method.methods
  let through = me.authId >>= (`map_lookup` users) >>= \u ->
        listToMaybe [ m.label | m <- known, m.name == Method.methodOf u, m.name /= Method.builtInName ]
  avatars <- readTVarIO env.avatars
  let uploaded = me.authId >>= Avatar.urlOf avatars
  -- (What it says in words is in the language of whose profile it is.)
  pure $ saying me.locale $
    let (name, detail, method, theirs) = who (Env.hasNoLogin env) through mUser
    in ProfileView
    { displayName = name
    , detail      = detail
    , method      = method
    , picture     = uploaded <|> theirs
    , uploaded    = isJust uploaded
    , signedIn    = isJust me.authId
    , readOnly    = env.readOnly
    , sessions    = map (sessionView now sessionId) ordered
    }


-- | One's own picture, set. Answers with the profile's picture, as it is now.
putAvatar :: SessionId -> ConfirmLogin -> ByteString -> NoodleOS (Html ())
putAvatar sessionId _ jpeg = do
  me <- requireUser sessionId
  Avatar.set me jpeg >>= either (badRequest . txt_unpack) pure
  profileView sessionId >>= \view -> inLanguageOf sessionId (Template.picture view)


deleteAvatar :: SessionId -> ConfirmLogin -> NoodleOS (Html ())
deleteAvatar sessionId _ = do
  me <- requireUser sessionId
  Avatar.remove me
  profileView sessionId >>= \view -> inLanguageOf sessionId (Template.picture view)


-- | Someone's picture. Its URL names the version (Avatar.urlOf), so a browser keeps it.
avatar :: Text -> SessionId -> ConfirmLogin
       -> NoodleOS (Headers '[Header "Cache-Control" Text, Header "X-Content-Type-Options" Text] ByteString)
avatar key _ _ = do
  env     <- ask
  avatars <- readTVarIO env.avatars
  case authIdFromKey key >>= (`map_lookup` avatars) of
    Just a  -> pure (addHeader "private, max-age=86400, immutable" (addHeader "nosniff" a.jpeg))
    Nothing -> throwIO (HTTPError err404 { errBody = "No picture" })


-- | Where a user is signed in right now, the most recently active first
-- (`viewer` marks the asking browser's own).
sessionsOf :: SessionId -> AuthId -> NoodleOS [SessionView]
sessionsOf viewer aid = do
  env  <- ask
  now  <- liftIO time_now
  all' <- map_elems <$> readTVarIO env.sessionPool.pool
  let theirs = filter (\s -> s.authId == Just aid && s.expireDate > now) all'
  inLanguageOf viewer (map (sessionView now viewer) (sortOn (Down . (.lastSeen)) theirs))


-- | What someone logged in is called.
displayNameOf :: AuthId -> NoodleOS Text
displayNameOf aid = do
  env   <- ask
  mUser <- ActiveUser.lookupUser aid
  inDefaultLanguage (let (name, _, _, _) = who (Env.hasNoLogin env) Nothing mUser in name)


-- | Name, detail, sign-in method and picture, from what the login knows.
-- `through`: the auth plugin that checks their password, if one does.
who :: Saying => Bool -> Maybe Text -> Maybe ActiveUser -> (Text, Maybe Text, Text, Maybe Text)
who noLogin through = \case
  Just ActiveUser { auth = Simple (Username u) } -> (u, Nothing, maybe (tr "Password login") (\by -> filled "Password, checked by {who}" [("who", by)]) through, Nothing)
  Just ActiveUser { auth = OIDC user } ->
    let name = fromMaybe (tr "Signed-in user") (user.name <|> user.preferredUsername <|> user.email <|> user.sub)
        issuer = user.iss >>= \i -> maybe (Just i) (Just . txt_pack . uriRegName) (parseURI (txt_unpack i) >>= uriAuthority)
    in ( name
       , mfilter (/= name) user.email
       , tr "Single sign-on" <> maybe "" (\i -> " (" <> i <> ")") issuer
       , user.picture
       )
  Nothing
    | noLogin   -> (tr "Guest", Nothing, tr "No login required", Nothing)
    | otherwise -> (tr "Signed-in user", Nothing, tr "Password login", Nothing)


sessionView :: Saying => UTCTime -> SessionId -> Session -> SessionView
sessionView now me s = SessionView
  { key      = case s.sessionId of SessionId u -> UUID.toText u
  , current  = s.sessionId == me
  , browser  = maybe (tr "Unknown browser") browserOf s.userAgent
  , device   = case s.deviceType of
                 DeviceMobile -> "mobile"
                 DeviceTablet -> "tablet"
                 _            -> "desktop"
  , address  = s.clientAddress
  , lastSeen = ago (now `time_diff` s.lastSeen)
  }


-- | "Firefox on Linux", from a User-Agent. Order matters: Edge and Opera say
-- Chrome too, Chrome says Safari too.
browserOf :: Saying => Text -> Text
browserOf ua = maybe app (\system -> filled "{browser} on {system}" [("browser", app), ("system", system)]) os
  where
    has k = k `txt_isInfixOf` ua
    app | has "Firefox/"            = "Firefox"
        | has "Edg/"                = "Edge"
        | has "OPR/"                = "Opera"
        | has "Chrome/"             = "Chrome"
        | has "Safari/"             = "Safari"
        | has "curl/"               = "curl"
        | otherwise                 = tr "A browser"
    os | has "Android"              = Just "Android"
       | has "iPhone" || has "iPad" = Just "iOS"
       | has "Windows"              = Just "Windows"
       | has "Mac OS X"             = Just "macOS"
       | has "CrOS"                 = Just "ChromeOS"
       | has "Linux"                = Just "Linux"
       | otherwise                  = Nothing


-- | When a session was last used, in words: "active 3 min ago".
ago :: Saying => NominalDiffTime -> Text
ago d
  | s < 60         = tr "active just now"
  | s < 3600       = filled "active {n} min ago" [("n", txt_show (s `div` 60))]
  | s < 86400      = filled "active {n} h ago" [("n", txt_show (s `div` 3600))]
  | otherwise      = filled "active {n} d ago" [("n", txt_show (s `div` 86400))]
  where s = floor d :: Int


-- | Sign out another of your sessions, like logging out there. Only your own,
-- and not this one (that's the logout button). Answers with the new list.
endSession :: SessionId -> ConfirmLogin -> Maybe Text -> NoodleOS (Html ())
endSession sessionId _ mKey = do
  env <- ask
  me  <- withSession sessionId pure
  case (me.authId, SessionId <$> (mKey >>= UUID.fromText)) of
    (Just aid, Just other) | other /= sessionId -> do
      ended <- atomically do
        sessions <- readTVar env.sessionPool.pool
        case map_lookup other sessions of
          Just s | s.authId == Just aid -> do
            writeTVar env.sessionPool.pool (map_insert other s { Session.authId = Nothing, Session.oidcFlow = Nothing } sessions)
            pure True
          _ -> pure False
      when ended (ActiveUser.removeSession aid other)
    _ -> pure ()
  p <- profileView sessionId
  inLanguageOf sessionId (Template.sessionsList p.sessions)
