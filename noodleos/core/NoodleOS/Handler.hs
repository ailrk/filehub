{-# LANGUAGE LambdaCase #-}
module NoodleOS.Handler
  ( toServantHandler
  , readOnlyHandler
  , sessionHandler
  , desktopOnlyHandler
  , mobileOnlyHandler
  , displayOnlyHandler
  , loginHandler
  , sharedLinkPermitHandler
  , rateLimitLoginHandler
  , rateLimitUploadHandler
  , rateLimitDownloadHandler
  , rateLimitSearchHandler
  , rateLimitSharedLinkHandler
  , schemeHandler
  , RequestScheme(..)
  , requestScheme
  , ConfirmDesktopOnly(..)
  , ConfirmMobilOnly(..)
  , ConfirmReadOnly(..)
  , ConfirmLogin(..)
  , ConfirmRateLimitLogin(..)
  , ConfirmRateLimitUpload(..)
  , ConfirmRateLimitDownload(..)
  , ConfirmRateLimitSearch(..)
  , ConfirmRateLimitSharedLink(..)
  , clientIP
  )
  where

import NoodleOS.Prelude
import Data.Bifunctor (Bifunctor(..))
import Data.Text.Lazy qualified as TL
import Data.Text.Lazy.Encoding qualified as TL
import NoodleOS.RateLimit qualified as RateLimit
import NoodleOS.RateLimit (RateLimiter)
import Servant.Server.Experimental.Auth (AuthHandler, mkAuthHandler)
import NoodleOS.Types (SessionId, Display(..))
import NoodleOS.Cookie qualified as Cookie
import NoodleOS.Env (Env(..))
import NoodleOS.Env qualified as Env
import NoodleOS.Error (toServerError)
import Network.Wai
import Prelude hiding (readFile)
import Servant
import NoodleOS.Cookie qualified as Cookies
import NoodleOS.Monad (runNoodleOS, NoodleOS)
import Data.ByteString.Lazy qualified as LBS
import Control.Monad.Trans.Except (ExceptT(..), withExceptT)
import Network.HTTP.Types.Header (hLocation)
import Control.Monad.Trans.Maybe (MaybeT(..))
import NoodleOS.Cookie (FromCookies(..))
import NoodleOS.SharedLink (SharedLinkPermit)
import NoodleOS.Session qualified as Session
import NoodleOS.Session (withSession, getDisplay, getSession)
import Network.HTTP.Headers.Extended (parseHeader')


toServantHandler :: Env -> NoodleOS a -> Handler a
toServantHandler env eff
  = Handler
  . withExceptT toServerError
  . ExceptT
  . runNoodleOS env
  $ eff


-- | Withness
data ConfirmReadOnly = ConfirmReadOnly


readOnlyHandler :: Env -> AuthHandler Request ConfirmReadOnly
readOnlyHandler env =
  mkAuthHandler \_ ->
    if env.readOnly
      then throwError err400 { errBody = "Read-only mode is enabled" }
      else return ConfirmReadOnly


sessionHandler :: Env -> AuthHandler Request SessionId
sessionHandler env = mkAuthHandler handler
  where
    toEither msg Nothing = Left msg
    toEither _ (Just x) = Right x

    throw401 msg = throwError err401 { errBody = msg }

    handler :: Request -> Handler SessionId
    handler req = do
      sessionId <- either throw401 pure do
        header <- toEither "cookie not found" $ lookup "Cookie" (requestHeaders req)
        cookie <- first (TL.encodeUtf8 . TL.fromStrict) $ parseHeader header
        toEither "can't get sessionId" (Cookie.fromCookies cookie)
      _ <- toServantHandler env (getSession sessionId)
      pure sessionId


-- | Withness
data ConfirmDesktopOnly = ConfirmDesktopOnly
data ConfirmMobilOnly   = ConfirmMobilOnly


desktopOnlyHandler :: Env -> AuthHandler Request ConfirmDesktopOnly
desktopOnlyHandler =
  displayOnlyHandler
    ConfirmDesktopOnly
    (\case
      Desktop -> True
      _       -> False)
    "Only allowed for desktop view"


mobileOnlyHandler :: Env -> AuthHandler Request ConfirmMobilOnly
mobileOnlyHandler =
  displayOnlyHandler
    ConfirmMobilOnly
    (\case
      Mobile -> True
      _      -> False)
    "Only allowed for mobile view"


displayOnlyHandler :: witness -> (Display -> Bool) -> LBS.ByteString -> Env -> AuthHandler Request witness
displayOnlyHandler witness predicate msg env =
  mkAuthHandler \req -> do
    sessionId <- maybe (throwError err401 { errBody = "invalid session" }) pure do
      cookie <-  lookup "Cookie" (requestHeaders req)
      parseHeader' cookie >>= Cookies.fromCookies @SessionId
    display <- liftIO $ runNoodleOS env do
      withSession sessionId getDisplay
    case display of
      Right d | predicate d -> pure witness
      _                     -> throwError err400 { errBody = msg }


data ConfirmLogin = ConfirmLogin


-- | If we noLogin is True we simply by pass this auth check
--   otherwise we check the validity of the current auth Id from cookie.
loginHandler :: Env -> AuthHandler Request ConfirmLogin
loginHandler env
  | Env.hasNoLogin env = mkAuthHandler \_ -> pure ConfirmLogin
  | otherwise = mkAuthHandler \req -> do
      result <- runMaybeT do
        cookie    <- MaybeT . pure $ lookup "Cookie" (requestHeaders req)
        sessionId <- MaybeT . pure $ parseHeader' cookie >>= fromCookies
        authId    <- MaybeT . pure $ parseHeader' cookie >>= fromCookies
        eSession  <- liftIO $ runNoodleOS env (getSession sessionId >>= atomically)
        session   <- MaybeT . pure $ either (const Nothing) Just eSession
        guard (session.authId == Just authId)
        pure ConfirmLogin
      maybe (unauthorized req) pure result
  where
    -- Only a top-level page navigation should be redirected to /login.
    -- htmx / fetch / EventSource follow a 307 transparently: htmx would swap the
    -- login page into #index, fetch would see a 200 HTML body, EventSource would
    -- fail on the MIME type and reconnect forever. Give those a plain 401 so the
    -- client can tell the session is gone.
    unauthorized req
      | isNavigation req = throwError (err307 { errHeaders = [(hLocation, "/login")] })
      | otherwise        = throwError (err401 { errBody = "login required" })

    isNavigation req =
      let hs = requestHeaders req
       in case lookup "Sec-Fetch-Mode" hs of
            Just mode -> mode == "navigate"
            -- Clients without Fetch Metadata: treat as navigation unless htmx says otherwise.
            Nothing   -> isNothing (lookup "HX-Request" hs)


sharedLinkPermitHandler :: Env -> AuthHandler Request (Maybe SharedLinkPermit)
sharedLinkPermitHandler _env = mkAuthHandler \req ->
  pure $ lookup "Cookie" (requestHeaders req) >>= parseHeader' >>= fromCookies @SharedLinkPermit


-- | Whether the client reached us over HTTPS. Decides if cookies can carry
-- `Secure`: browsers drop a Secure cookie set over plain http (localhost is the
-- one exception), which made login loop forever on http://<lan-ip>.
data RequestScheme = Http | Https
  deriving (Show, Eq)


-- | HTTPS if Warp terminated TLS itself, or a reverse proxy in front of us
-- (Cloudflare, nginx, ...) says the original request was https.
requestScheme :: Request -> RequestScheme
requestScheme req
  | isSecure req = Https
  | Just proto <- lookup "X-Forwarded-Proto" (requestHeaders req)
  , firstHop proto == "https" = Https
  | otherwise = Http
  where
    -- Proxies may append: "https, http". The first entry is the client's.
    firstHop = txt_toLower . txt_strip . txt_takeWhile (/= ',') . txt_decode


schemeHandler :: Env -> AuthHandler Request RequestScheme
schemeHandler _ = mkAuthHandler (pure . requestScheme)


-- ---------------------------------------------------------------------------
-- Rate-limit guards
-- Each corresponds to one AuthProtect tag in Routes.hs.
-- Distinct types are required so Servant's Context lookup stays unambiguous.
-- ---------------------------------------------------------------------------

data ConfirmRateLimitLogin      = ConfirmRateLimitLogin
data ConfirmRateLimitUpload     = ConfirmRateLimitUpload
data ConfirmRateLimitDownload   = ConfirmRateLimitDownload
data ConfirmRateLimitSearch     = ConfirmRateLimitSearch
data ConfirmRateLimitSharedLink = ConfirmRateLimitSharedLink


-- | Extract client IP, honouring X-Forwarded-For for reverse-proxy
-- deployments.  Strips the port from the WAI remoteHost fallback.
-- IPv4 show format: "1.2.3.4:5678"  IPv6: "[::1]:5678"
-- | Who a request is from. X-Forwarded-For is anyone's to send, so it's
-- believed only behind a reverse proxy (`trust_proxy`), and then its last
-- entry: the one the proxy added.
clientIP :: Bool -> Request -> Text
clientIP trustProxy req =
  case lookup "X-Forwarded-For" (requestHeaders req) of
    Just xff | trustProxy, Just addr <- lastEntry (txt_decode xff) -> addr
    _ -> stripPort . txt_pack . show $ remoteHost req
  where
    lastEntry t = case filter (not . txt_null) (map txt_strip (txt_splitOn "," t)) of
      [] -> Nothing
      xs -> Just (last xs)

    stripPort t
      | Just inner <- txt_stripPrefix "[" t = txt_takeWhile (/= ']') inner
      | otherwise                          = txt_takeWhile (/= ':') t


checkRL :: Env -> RateLimiter -> Request -> Handler ()
checkRL env rl req = do
  ok <- liftIO $ RateLimit.check rl (clientIP env.trustProxy req)
  if ok then pure () else throwError err429 { errBody = "Too many requests" }


rateLimitLoginHandler :: Env -> AuthHandler Request ConfirmRateLimitLogin
rateLimitLoginHandler env = mkAuthHandler \req ->
  checkRL env env.rateLimiters.login req >> pure ConfirmRateLimitLogin

rateLimitUploadHandler :: Env -> AuthHandler Request ConfirmRateLimitUpload
rateLimitUploadHandler env = mkAuthHandler \req ->
  checkRL env env.rateLimiters.upload req >> pure ConfirmRateLimitUpload

rateLimitDownloadHandler :: Env -> AuthHandler Request ConfirmRateLimitDownload
rateLimitDownloadHandler env = mkAuthHandler \req ->
  checkRL env env.rateLimiters.download req >> pure ConfirmRateLimitDownload

rateLimitSearchHandler :: Env -> AuthHandler Request ConfirmRateLimitSearch
rateLimitSearchHandler env = mkAuthHandler \req ->
  checkRL env env.rateLimiters.search req >> pure ConfirmRateLimitSearch

rateLimitSharedLinkHandler :: Env -> AuthHandler Request ConfirmRateLimitSharedLink
rateLimitSharedLinkHandler env = mkAuthHandler \req ->
  checkRL env env.rateLimiters.sharedLink req >> pure ConfirmRateLimitSharedLink
