{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE NamedFieldPuns #-}
-- | Sessions and active users in the state file (NoodleOS.Store), so a restart
-- doesn't log everyone out.
--
-- A session is kept under a hash of its id (Session.Types.sessionKey): the id
-- is the cookie, a secret, and the file never holds it. What's kept is what
-- a person would miss: who's logged in, where each target was, the layout,
-- theme and locale. Not kept: selections, copy and paste, an OIDC sign-in in
-- progress, notifications, share link permits (a passcode is asked again).
--
-- An active user is kept as who and since when; an OIDC user's provider
-- tokens aren't kept (noodleOS never uses them after login), only the claims
-- of their ID token, verified when they logged in.
module NoodleOS.Session.Persist
  ( StoredSession(..)
  , snapshot
  , restore
  , StoredUser(..)
  , storedUser
  , userAuth
  ) where

import NoodleOS.Prelude
import Data.Aeson (FromJSON(..), ToJSON(..), Value, object, withObject, (.:), (.:?), (.=))
import Data.Aeson qualified as Aeson
import Data.ClientPath (AbsPath(..))
import Data.Map.Strict qualified as Map
import Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import NoodleOS.Auth.Types (Auth(..), AuthId, Token(..), User(..), Username(..), authIdFromKey, authIdKey)
import NoodleOS.Display (DeviceType(..), Resolution(..))
import NoodleOS.Session.Types (Session(..), TargetSessionData(..), Layout(..))
import NoodleOS.Sort (SortFileBy)
import NoodleOS.Theme (Theme(..))
import Servant (FromHttpApiData(..), ToHttpApiData(..))
import Target.Types (TargetId, toText)
import Web.JWT qualified as JWT


------------------------------------------------------------
-- Sessions

-- | What lasts of a session.
data StoredSession = StoredSession
  { authId           :: Maybe AuthId
  , deviceType       :: DeviceType
  , resolution       :: Maybe Resolution
  , expireDate       :: UTCTime
  , lastSeen         :: UTCTime
  , sidebarCollapsed :: Bool
  , layout           :: Layout
  , theme            :: Theme
  , locale           :: Text            -- ^ as in URLs (Locale's ToHttpApiData)
  , userAgent        :: Maybe Text
  , clientAddress    :: Maybe Text
  , targets          :: [(TargetId, AbsPath, SortFileBy)]   -- ^ where each target was, how sorted
  }


-- | A session as it would be kept. Times are to the minute: a request that
-- only moves them on doesn't make the session worth writing again.
snapshot :: Session -> STM Value
snapshot s = do
  targets <- for (Map.toList s.targets) \(tid, td) ->
    (tid,,) <$> readTVar td.currentDir <*> readTVar td.sortedFileBy
  pure $ toJSON StoredSession
    { authId = s.authId, deviceType = s.deviceType, resolution = s.resolution
    , expireDate = minute s.expireDate, lastSeen = minute s.lastSeen
    , sidebarCollapsed = s.sidebarCollapsed, layout = s.layout, theme = s.theme
    , locale = toUrlPiece s.locale, userAgent = s.userAgent, clientAddress = s.clientAddress
    , targets }
  where minute t = posixSecondsToUTCTime (fromIntegral (floor (utcTimeToPOSIXSeconds t) `div` 60 * 60 :: Integer))


-- | A fresh session, made as the stored one was (for targets that still exist).
restore :: StoredSession -> Session -> STM Session
restore st s = do
  for_ st.targets \(tid, dir, sortBy) -> for_ (Map.lookup tid s.targets) \td -> do
    writeTVar td.currentDir dir
    writeTVar td.sortedFileBy sortBy
  -- Built whole: Session and StoredSession share field names.
  pure Session
    { sessionId = s.sessionId, sharedLinkPermit = s.sharedLinkPermit, targets = s.targets
    , copyState = s.copyState, oidcFlow = s.oidcFlow, notifications = s.notifications
    , pendingTasks = s.pendingTasks
    , authId = st.authId, deviceType = st.deviceType, resolution = st.resolution
    , expireDate = st.expireDate, lastSeen = st.lastSeen
    , sidebarCollapsed = st.sidebarCollapsed, layout = st.layout, theme = st.theme
    , locale = either (const s.locale) id (parseUrlPiece st.locale)
    , userAgent = st.userAgent, clientAddress = st.clientAddress }


instance ToJSON StoredSession where
  toJSON s = object
    [ "authId" .= fmap authIdKey s.authId
    , "device" .= deviceName s.deviceType
    , "resolution" .= fmap (\r -> [r.width, r.height]) s.resolution
    , "expires" .= s.expireDate, "lastSeen" .= s.lastSeen
    , "sidebarCollapsed" .= s.sidebarCollapsed
    , "layout" .= toUrlPiece s.layout
    , "theme" .= (case s.theme of { Dark -> "dark"; Light -> "light" } :: Text)
    , "locale" .= s.locale
    , "userAgent" .= s.userAgent, "address" .= s.clientAddress
    , "targets" .= [ object [ "id" .= toText tid, "dir" .= dir.unAbsPath, "sort" .= toUrlPiece sortBy ] | (tid, dir, sortBy) <- s.targets ]
    ]

instance FromJSON StoredSession where
  parseJSON = withObject "session" \o -> do
    authId           <- (>>= authIdFromKey) <$> o .:? "authId"
    deviceType       <- deviceFromName <$> o .: "device"
    resolution       <- fmap (\case { [w, h] -> Just Resolution { width = w, height = h }; _ -> Nothing }) <$> o .:? "resolution"
    expireDate       <- o .: "expires"
    lastSeen         <- o .: "lastSeen"
    sidebarCollapsed <- o .: "sidebarCollapsed"
    layout           <- o .: "layout" >>= either (fail . txt_unpack) pure . parseUrlPiece
    theme            <- o .: "theme" <&> \case { "light" -> Light; _ -> Dark :: Theme } . (id :: Text -> Text)
    locale           <- o .: "locale"
    userAgent        <- o .:? "userAgent"
    clientAddress    <- o .:? "address"
    targets          <- o .: "targets" >>= traverse (withObject "target" \t -> do
                          tid    <- t .: "id" >>= either (fail . txt_unpack) pure . parseUrlPiece
                          dir    <- AbsPath <$> t .: "dir"
                          sortBy <- t .: "sort" >>= either (fail . txt_unpack) pure . parseUrlPiece
                          pure (tid, dir, sortBy))
    pure StoredSession { authId, deviceType, resolution = join resolution, expireDate, lastSeen
                       , sidebarCollapsed, layout, theme, locale, userAgent, clientAddress, targets }


deviceName :: DeviceType -> Text
deviceName = \case
  DeviceMobile  -> "mobile"
  DeviceTablet  -> "tablet"
  DeviceBot     -> "bot"
  DeviceDesktop -> "desktop"
  DeviceUnknown -> "unknown"

deviceFromName :: Text -> DeviceType
deviceFromName = \case
  "mobile"  -> DeviceMobile
  "tablet"  -> DeviceTablet
  "bot"     -> DeviceBot
  "desktop" -> DeviceDesktop
  _         -> DeviceUnknown


------------------------------------------------------------
-- Active users

data StoredUser = StoredUser
  { loginAt :: UTCTime
  , auth    :: StoredAuth
  }

-- | Who: a username, or an OIDC user's claims.
data StoredAuth = StoredSimple Text | StoredOIDC (Map Text Value)


storedUser :: UTCTime -> Auth -> StoredUser
storedUser loginAt = \case
  Simple (Username u) -> StoredUser { loginAt, auth = StoredSimple u }
  OIDC (User token) ->
    let claims = JWT.claims token.idToken
        registered = Map.fromList $ catMaybes
          [ ("iss",) . toJSON . JWT.stringOrURIToText <$> claims.iss
          , ("sub",) . toJSON . JWT.stringOrURIToText <$> claims.sub
          , ("exp",) . toJSON . JWT.secondsSinceEpoch <$> claims.exp
          , ("iat",) . toJSON . JWT.secondsSinceEpoch <$> claims.iat
          ]
    in StoredUser { loginAt, auth = StoredOIDC (registered <> JWT.unClaimsMap claims.unregisteredClaims) }


-- | The Auth back: an OIDC user's token rebuilt from the claims it had.
userAuth :: StoredUser -> Auth
userAuth u = case u.auth of
  StoredSimple name -> Simple (Username name)
  StoredOIDC claimMap ->
    let text k = case Map.lookup k claimMap of { Just (Aeson.String t) -> Just t; _ -> Nothing }
        number k = case Map.lookup k claimMap of { Just (Aeson.Number n) -> JWT.numericDate (realToFrac n); _ -> Nothing }
        claims = mempty
          { JWT.iss = text "iss" >>= JWT.stringOrURI
          , JWT.sub = text "sub" >>= JWT.stringOrURI
          , JWT.exp = number "exp"
          , JWT.iat = number "iat"
          , JWT.unregisteredClaims = JWT.ClaimsMap (foldr Map.delete claimMap ["iss", "sub", "exp", "iat"])
          }
        -- It was verified at login; the library makes a verified token only by
        -- verifying one, so: sign the claims with a key of no other use, verify that.
        signer = JWT.hmacSecret "noodleos: a restored session's claims"
        token = JWT.encodeSigned signer mempty claims
    in case JWT.decodeAndVerifySignature (JWT.toVerify signer) token of
         Just verified -> OIDC (User Token
           { idToken = verified, accessToken = Nothing, refreshToken = Nothing, expiresIn = 0, tokenType = "Bearer" })
         Nothing -> Simple (Username (fromMaybe "?" (text "email" <|> text "sub")))


instance ToJSON StoredUser where
  toJSON u = object $ ("loginAt" .= u.loginAt) : case u.auth of
    StoredSimple name -> [ "username" .= name ]
    StoredOIDC claims -> [ "oidc" .= claims ]

instance FromJSON StoredUser where
  parseJSON = withObject "user" \o -> do
    loginAt <- o .: "loginAt"
    name    <- o .:? "username"
    claims  <- o .:? "oidc"
    auth <- case (name, claims) of
      (Just n, _) -> pure (StoredSimple n)
      (_, Just c) -> pure (StoredOIDC c)
      _           -> fail "neither a username nor OIDC claims"
    pure StoredUser { loginAt, auth }
