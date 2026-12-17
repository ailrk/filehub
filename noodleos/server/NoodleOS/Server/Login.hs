{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE CPP #-}
module NoodleOS.Server.Login where

import NoodleOS.Prelude
import Data.Time (UTCTime (..))
import Data.UUID qualified as UUID
import NoodleOS.ActiveUser qualified as ActiveUser
import NoodleOS.Auth.OIDC qualified as Auth.OIDC
import NoodleOS.Auth.Simple qualified as Auth.Simple
import NoodleOS.Auth.Types (AuthId(..), AuthUrl (..), SomeOIDCFlow (..), OIDCFlow (..))
import NoodleOS.Cookie qualified as Cookies
import NoodleOS.Error ( NoodleOSError(..) )
import NoodleOS.Handler (ConfirmLogin, ConfirmRateLimitLogin(..), RequestScheme(..))
import NoodleOS.Monad
import NoodleOS.Session (SessionId(..), Session(..), withSession, modifySession, firstTargetId, getSession)
import NoodleOS.Template (runTemplate, TemplateContext(..), makeTemplateContext)
import NoodleOS.Template.Login qualified as Template.Login
import NoodleOS.Theme qualified as Theme
import NoodleOS.Types (LoginForm(..), SetupForm(..), NoodleOSEvent (..))
import NoodleOS.Access (User(..))
import NoodleOS.Users qualified as Users
import Log (logInfo_, logAttention_)
import Lucid hiding (for_)
import Network.HTTP.Types.Header (hLocation)
import Network.URI qualified as URI
import Prelude hiding (init, readFile)
import Servant (Header , Headers , NoContent (..) , addHeader , err301 , err303    , errHeaders , noHeader, FromHttpApiData (..)  )
import Web.Cookie (SetCookie (..), defaultSetCookie, sameSiteStrict)


-- | Return the login page
loginPage :: SessionId -> Maybe Text -> Maybe Text -> NoodleOS (Html ())
loginPage sessionId cookie Nothing = do
  targetId <- withSession sessionId \s -> pure (firstTargetId s)
  ctx@TemplateContext { noLogin } <- makeTemplateContext sessionId targetId
  if noLogin
     then go
     else do
       case fmap txt_encode cookie >>= parseHeader' >>= Cookies.fromCookies of
         Just authId' -> do
           authId <- withSession sessionId (pure . (.authId))
           if authId == Just authId'
              then go
              else pure $ runTemplate ctx Template.Login.login
         Nothing -> pure $ runTemplate ctx Template.Login.login
  where
    go = throwIO do HTTPError (err301 { errHeaders = [(hLocation, "/")] })
    parseHeader' x = either (const Nothing) Just (parseHeader x)

loginPage sessionId _ (Just _) = do
  targetId <- withSession sessionId \s -> pure (firstTargetId s)
  ctx <- makeTemplateContext sessionId targetId
  pure $ runTemplate ctx Template.Login.login


loginToggleTheme :: SessionId -> NoodleOS (Headers '[ Header "HX-Trigger-After-Settle" NoodleOSEvent ] (Html ()))
loginToggleTheme sessionId = do
  theme <- withSession sessionId (pure . (.theme))
  case theme of
    Theme.Light -> modifySession sessionId \s -> pure $ s { theme = Theme.Dark }
    Theme.Dark  -> modifySession sessionId \s -> pure $ s { theme = Theme.Light }
  targetId <- withSession sessionId \s -> pure (firstTargetId s)
  ctx <- makeTemplateContext sessionId targetId
  let html = runTemplate ctx Template.Login.login'
  pure $ addHeader ThemeChanged html


-- | Handle the simple authetication login.
loginAuthSimple :: SessionId -> ConfirmRateLimitLogin -> RequestScheme -> LoginForm
                -> NoodleOS (Headers '[ Header "Set-Cookie" SetCookie
                                     , Header "HX-Redirect" Text
                                     ] (Html ()))
loginAuthSimple sessionId _ scheme form@(LoginForm username _) =  do
  targetId <- withSession sessionId \s -> pure (firstTargetId s)
  ctx <- makeTemplateContext sessionId targetId
  let failed = runTemplate ctx (Template.Login.loginFailed Nothing)
  mSession <- Auth.Simple.authenticateSession sessionId form
  case mSession of
    Just session -> do
      case session.authId of
        Just authId -> do
          let setCookie = authIdCookie scheme session.expireDate authId
          logInfo_ [i|[2445sz] User #{username} logged in|]
          addHeader setCookie . addHeader "/" <$> pure mempty
        Nothing -> noHeader . noHeader <$> (pure failed)

    Nothing -> do
      noHeader . noHeader <$> (pure failed)


-- | The setup page's form: make the first admin (or one more, when
-- recovering), and log them in if they have a password. An admin who signs
-- in through OIDC is sent to the login page to do that.
setup :: SessionId -> ConfirmRateLimitLogin -> RequestScheme -> SetupForm
      -> NoodleOS (Headers '[ Header "Set-Cookie" SetCookie, Header "HX-Redirect" Text ] (Html ()))
setup sessionId confirm scheme form = do
  targetId <- withSession sessionId \s -> pure (firstTargetId s)
  ctx      <- makeTemplateContext sessionId targetId
  let refused why = noHeader . noHeader <$> pure (runTemplate ctx (Template.Login.loginFailed (Just (txt_pack why))))
      name = txt_strip form.name
  -- An email makes an admin who signs in through OIDC; else a password one.
  password <- if isJust form.email then pure Nothing else traverse Users.hashPassword form.password
  made <- Users.setUp form.secret User
    { name, email = txt_toLower . txt_strip <$> form.email, provider = Nothing, password, admin = True, grants = [] }
  case (made, form.password) of
    (Left why, _) -> refused why
    (Right _, Just p) | isNothing form.email -> do
      logInfo_ [i|[st7up1] Admin #{name} made with the setup secret|]
      loginAuthSimple sessionId confirm scheme (LoginForm name p)
    (Right _, _) -> do
      logInfo_ [i|[st7up1] Admin #{name} made with the setup secret|]
      noHeader . addHeader "/login" <$> pure mempty


loginAuthOIDCRedirect :: SessionId -> ConfirmRateLimitLogin -> Text -> NoodleOS NoContent
loginAuthOIDCRedirect sessionId _ providerName = do
  stage <- Auth.OIDC.initialize providerName >>= Auth.OIDC.authorize
  modifySession sessionId \s -> pure $ s { oidcFlow = (Just (SomeOIDCFlow stage)) }
  case stage of
    AuthRequestPrepared _ _ _ _ (AuthUrl url) ->
      throwIO do
        HTTPError err303
          { errHeaders =
              [( "Location"
               , bs_packChars (URI.uriToString id url "")
               )]
          }


loginAuthOIDCCallback :: SessionId
                      -> ConfirmRateLimitLogin
                      -> RequestScheme
                      -> Maybe Text
                      -> Maybe Text
                      -> Maybe Text
                      -> Maybe Text
                      -> Maybe Text
                      -> Maybe Text
                      -> NoodleOS NoContent
loginAuthOIDCCallback sessionId _ scheme (Just code) (Just state) _ _ _ _ = do

  withSession sessionId (pure . (.oidcFlow)) >>= \case
    Just (SomeOIDCFlow (stage@AuthRequestPrepared {})) -> do
      stg <- Auth.OIDC.callback stage code state
        >>= Auth.OIDC.exchangeToken
        >>= Auth.OIDC.verifyToken
        >>= Auth.OIDC.authenticateSession sessionId
      modifySession sessionId \s -> pure $ s { oidcFlow = Just (SomeOIDCFlow stg)}
    _ -> do
      logAttention_ "[s9vf9d] OIDC Error: invalid stage"
      pure ()
  session <- getSession sessionId >>= atomically
  case session.authId of
    Just authId -> do
      let setCookie = authIdCookie scheme session.expireDate authId
      throwIO do
        HTTPError err303
          { errHeaders = [( "Location" , "/"), ("Set-Cookie", Cookies.renderSetCookie setCookie)]
          }
    Nothing -> do
      throwIO do
        HTTPError err303
          { errHeaders = [( "Location" , "/login")]
          }


loginAuthOIDCCallback _ _ _ _ _ mErr mErrDescription _ _ = do
  let message = fromMaybe "" mErr <> ", " <> fromMaybe "" mErrDescription
  throwIO do
    HTTPError err303
      { errHeaders = [( "Location" , "/login?error=\"" <> txt_encode message <> "\"" )]
      }


logout :: SessionId -> ConfirmLogin -> RequestScheme -> NoodleOS (Headers '[ Header "Set-Cookie" SetCookie
                                                         , Header "HX-Redirect" Text
                                                         ] NoContent)
logout sessionId _ scheme = do
  session <- getSession sessionId >>= atomically
  let mSetCookie = authIdCookie scheme session.expireDate <$> session.authId

  case (,) <$> mSetCookie  <*> session.authId of
    Just (setCookie, authId) -> do
      modifySession sessionId \s -> pure do
        s { authId = Nothing
          , oidcFlow = Nothing
          }
      ActiveUser.removeSession authId sessionId
      addHeader
        (setCookie
          { setCookieExpires = Just (UTCTime (time_fromGregorian 1970 1 1) 0) })
        . addHeader "/login"
        <$> pure NoContent
    Nothing -> noHeader . noHeader <$> pure NoContent


-- | The `authId` cookie, used both to log in and (with a past expiry) to log out.
-- `Secure` only over HTTPS: browsers refuse a Secure cookie set over plain http
-- (except on localhost), so on http://<lan-ip> the login would never stick.
authIdCookie :: RequestScheme -> UTCTime -> AuthId -> SetCookie
authIdCookie scheme expires (AuthId authId) = defaultSetCookie
  { setCookieName     = "authId"
  , setCookieValue    = UUID.toASCIIBytes authId
  , setCookieExpires  = Just expires
#ifdef DEBUG
  , setCookieHttpOnly = False
#else
  , setCookieHttpOnly = True
#endif
  , setCookiePath     = Just "/"
  , setCookieSecure   = scheme == Https
  , setCookieSameSite = Just sameSiteStrict
  }
