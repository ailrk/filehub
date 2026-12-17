{-# LANGUAGE PartialTypeSignatures #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE CPP #-}
{-# LANGUAGE MultiWayIf #-}

-- [Debug Note]
-- When using Debug.Breakpoint we need to compile with the plugin on all
-- modules that spawns threads. It's too slow to add it to every modules.
-- Luckily, most threads are created here by servant handlers.
#ifdef DEBUG
{-# OPTIONS_GHC -fplugin Debug.Breakpoint #-}
#endif

-- |
-- Maintainer  :  jimmy@ailrk.com
-- Copyright   :  (c) 2025-present Jinyang yao
--
-- This module implements the filehub server. Most of the server is implemented with servant handlers.
-- Some features that are hard to implement with servant are provided through wai middleware.
module Filehub.Server (application) where

import Filehub.Prelude
import Data.Aeson ((.:), withObject)
import Data.Aeson.Types (parseMaybe)
import Data.ByteString.Char8 qualified as BC
import Data.Char qualified as Char
import Data.FileEmbed qualified as FileEmbed
import Data.UUID qualified as UUID
import Filehub.Cookie qualified as Cookies
import Filehub.Env (Env (..))
import Filehub.Error ( FilehubError(..), Error' (..) )
import Filehub.Handler (ConfirmLogin, RequestScheme(..), clientIP, requestScheme)
import Filehub.Handler qualified
import Filehub.Monad
import Filehub.QQ qualified
import Filehub.Routes (Api (..))
import Filehub.Routes qualified as Routes
import Filehub.Server.Admin qualified
import Filehub.Server.File qualified
import Filehub.Server.Login qualified
import Filehub.Server.Notification qualified
import Filehub.Server.Search qualified
import Filehub.Server.History qualified
import Filehub.Server.Settings qualified
import Filehub.Server.Profile qualified
import Filehub.Server.Workspace qualified
import Filehub.Server.Presence qualified
import Filehub.Server.SharedLink qualified
import Filehub.Server.Static qualified
import Filehub.Server.UI (index, clear)
import Filehub.Server.UI qualified
import Filehub.Server.UI.Platform.Common (sidebarUsage)
import Filehub.Server.UI.Platform.Desktop qualified as Server.Desktop
import Filehub.Server.UI.Platform.Mobile qualified as Server.Mobile
import Filehub.Server.Util (withQueryParam)
import Filehub.Session (SessionId(..), getDisplay, firstTargetId, withSession_, withSession, extendSession, newSession, restoreSession)
import Filehub.Template.Common qualified as Template
import Filehub.Types (Display (..), Resolution, FilehubEvent (..))
import Filehub.Types (Session(..))
import Filehub.RateLimit qualified as RateLimit
import Filehub.Display qualified as Display

import Data.Aeson.Types (emptyObject)
import Log (LogLevel(..), logAttention, logMessage, logTrace_, runLogT)
import Lucid hiding (for_)
import Network.HTTP.Types (hUserAgent, status500, status429, statusCode)
import Network.HTTP.Types.Header (hSetCookie)
import Network.Wai
import Network.Wai.Middleware.Extended qualified as Wai.Middleware
import Network.Wai.Middleware.Gzip qualified as Wai.Middleware
import Prelude hiding (init, readFile)
import Prelude hiding (readFile)
import Servant (Context (..), Header, Headers, addHeader, err400, err500, serveWithContextT, errBody)
import Servant.Server.Generic (AsServerT)
import Target.Types (TargetId)
import Web.Cookie (SetCookie (..), defaultSetCookie, sameSiteLax)
import Network.HTTP.Headers.Extended (parseHeader')


------------------------------------
-- Sever endpoints
------------------------------------


server :: Env -> Api (AsServerT Filehub)
server env = Api
  { initialize            = initialize
  , home                  = home
  , listen                = Filehub.Server.Notification.listen
  , loginPage             = Filehub.Server.Login.loginPage
  , loginToggleTheme      = Filehub.Server.Login.loginToggleTheme
  , setup                 = Filehub.Server.Login.setup
  , loginAuthSimple       = Filehub.Server.Login.loginAuthSimple
  , loginAuthOIDCRedirect = Filehub.Server.Login.loginAuthOIDCRedirect
  , loginAuthOIDCCallback = Filehub.Server.Login.loginAuthOIDCCallback
  , logout                = Filehub.Server.Login.logout
  , cd                    = Filehub.Server.File.cd
  , newFile               = Filehub.Server.File.newFile
  , updateFile            = Filehub.Server.File.updateFile
  , rename                = Filehub.Server.File.rename
  , delete                = Filehub.Server.File.delete
  , newFolder             = Filehub.Server.File.newFolder
  , editorModal           = Filehub.Server.UI.editorModal
  , search                = Filehub.Server.Search.search
  , sortTable             = Filehub.Server.UI.sortTable
  , selectLayout          = Filehub.Server.UI.selectLayout
  , selectRows            = Filehub.Server.UI.selectRows
  , upload                = Filehub.Server.File.upload
  , download              = Filehub.Server.File.download
  , copy                  = Filehub.Server.File.copy
  , copy1                 = Filehub.Server.File.copy1
  , cut                   = Filehub.Server.File.cut
  , cut1                  = Filehub.Server.File.cut1
  , paste                 = Filehub.Server.File.paste
  , move                  = Filehub.Server.File.move
  , cancel                = Filehub.Server.UI.cancel
  , changeTarget          = changeTarget
  , shared                = Filehub.Server.SharedLink.shared
  , sharedFile            = Filehub.Server.SharedLink.sharedFile
  , sharedPreview         = Filehub.Server.SharedLink.sharedPreview
  , sharedAuth            = Filehub.Server.SharedLink.sharedAuth
  , sharedAuthPost        = Filehub.Server.SharedLink.sharedAuthPost
  , share                 = Filehub.Server.SharedLink.share
  , shareForFile          = Filehub.Server.SharedLink.shareForFile
  , shareAuto             = Filehub.Server.SharedLink.shareAuto
  , shareLinks            = Filehub.Server.SharedLink.shareLinks
  , revokeLink            = Filehub.Server.SharedLink.revokeLink
  , editLinkForm          = Filehub.Server.SharedLink.editLinkForm
  , shareLinkRow          = Filehub.Server.SharedLink.shareLinkRow
  , updateLink            = Filehub.Server.SharedLink.updateLink
  , themeCss              = Filehub.Server.Static.themeCss
  , toggleTheme           = Filehub.Server.UI.toggleTheme
  , serve                 = Filehub.Server.File.serve env
  , toggleSidebar         = Filehub.Server.UI.toggleSidebar
  , sidebarUsage          = \sessionId _ mTargetId ->
                              withQueryParam mTargetId >>= sidebarUsage sessionId
  , manifest              = Filehub.Server.Static.manifest
  , favicon               = pure $(FileEmbed.makeRelativeToProject "data/filehub/favicon.ico" >>= FileEmbed.embedFile)
  , static                = Filehub.Server.Static.static
  , offline               = pure Template.offline
  , history                   = Filehub.Server.History.history
  , workspaceStateGet         = Filehub.Server.Workspace.getWorkspaceState
  , workspaceStatePut         = Filehub.Server.Workspace.putWorkspaceState
  , workspacePresence         = Filehub.Server.Presence.putPresence
  , adminState                = Filehub.Server.Admin.adminState
  , adminPutUser              = Filehub.Server.Admin.adminPutUser
  , adminLogoutUser           = Filehub.Server.Admin.adminLogoutUser
  , adminSetDesktop           = Filehub.Server.Admin.adminSetDesktop
  , adminDeleteUser           = Filehub.Server.Admin.adminDeleteUser
  , healthz                   = healthz
  , settingsPanel             = Filehub.Server.Settings.settingsPanel
  , endSession                = Filehub.Server.Profile.endSession
  , settingsExport            = Filehub.Server.Settings.settingsExport
  , settingsGetNewPlugin      = Filehub.Server.Settings.settingsGetNewPlugin
  , settingsCancelNewPlugin   = Filehub.Server.Settings.settingsCancelNewPlugin
  , settingsNewJsPlugin       = Filehub.Server.Settings.settingsNewJsPlugin
  , settingsAddJsPlugin       = Filehub.Server.Settings.settingsAddJsPlugin
  , settingsUpdateJsPlugin    = Filehub.Server.Settings.settingsUpdateJsPlugin
  , settingsDeleteJsPlugin    = Filehub.Server.Settings.settingsDeleteJsPlugin
  , settingsAddPlugin         = Filehub.Server.Settings.settingsAddPlugin
  , settingsUpdatePlugin      = Filehub.Server.Settings.settingsUpdatePlugin
  , settingsDeletePlugin      = Filehub.Server.Settings.settingsDeletePlugin
  , settingsAddTarget         = Filehub.Server.Settings.settingsAddTarget
  , settingsDeleteTarget      = Filehub.Server.Settings.settingsDeleteTarget
  , settingsUpdateAppearance  = Filehub.Server.Settings.settingsUpdateAppearance
  }


healthz :: SessionId -> Filehub Text
healthz _ = do
  let gitRev = txt_dropAround Char.isSpace
             $ txt_decode $(Filehub.QQ.getGitRev)
  pure $ txt_concat [ gitRev, ", ok." ]


initialize :: SessionId -> Resolution -> Filehub (Html ())
initialize sessionId res = do
  withSession_ sessionId \s -> pure
    ( s { resolution = (Just res)}
    , ()
    )
  clear sessionId
  targetId <- withSession sessionId \s -> pure (firstTargetId s)
  index sessionId targetId


-- | The main entrance of the application.
-- Home reloads static resources (js, css, etc).
-- Whenver you need to re-render the index page, call the `index` free function instead,
-- which only render the element #index.
--
-- `bootstrap` is used to query the device resolution before rendering anything. Once
-- the session is bootstrapped, display information will be available for all subsequent
-- requests.
--
-- The frontend js deletes the `display` cookie on `pageunload`, so the backend can
-- start a full reload from the bootstrap stage.
home :: SessionId -> ConfirmLogin -> Maybe TargetId -> Filehub (Html ())
home sessionId _ mTargetId = do
  display <- withSession sessionId getDisplay
  m <- Filehub.Server.Static.manifest
  let background
        = fromMaybe "#000000"
        . flip parseMaybe m
        . withObject "manifest"
        $ (.: "theme_color")
  targetId <- case mTargetId of
    Just tid -> pure tid
    Nothing  -> withSession sessionId \s -> pure (firstTargetId s)
  clear sessionId
  case display of
    NoDisplay -> pure Template.bootstrap
    Desktop -> do
      html <- Server.Desktop.index sessionId targetId
      pure $ Template.withDefault display background do
        html
    Mobile -> do
      html <- Server.Mobile.index sessionId targetId
      pure $ Template.withDefault display background do
        html


changeTarget :: SessionId -> ConfirmLogin -> Maybe TargetId
             -> Filehub (Headers '[Header "HX-Trigger-After-Swap" FilehubEvent] (Html ()))
changeTarget sessionId _ mTargetId = do
  clear sessionId
  targetId <- withQueryParam mTargetId
  html <- withRunInIO \unlift -> do
    unlift (index sessionId targetId)
      `catch` \(e :: SomeException) -> unlift do
        logAttention "[5ngtzx] Change target failed" (show e)
        throwIO (HTTPError (err500 { errBody = [i|Invalid target|]}))
  pure $ addHeader TargetChanged html


------------------------------------
-- Middleware
------------------------------------


displayMiddleware :: Env -> Middleware
displayMiddleware  env app req respond = toIO onErr env do
  let mCookie = lookup "Cookie" (requestHeaders req)
  sessionId <- case mCookie >>= parseHeader' >>= Cookies.fromCookies of
                 Just sessionId -> pure sessionId
                 Nothing        -> throwIO (HTTPError (err400 { errBody = [i|Invalid session id|]}))

  do
    let mUserAgent = lookup hUserAgent (requestHeaders req)
        deviceType =
          case mUserAgent of
            Just userAgent -> Display.detectDeviceType userAgent
            Nothing        -> Display.DeviceUnknown
        userAgent = txt_decode <$> mUserAgent
        address   = Just (clientIP env.trustProxy req)

    withSession_ sessionId \s -> pure
      if s.deviceType /= deviceType || s.userAgent /= userAgent || s.clientAddress /= address
         then ( s { deviceType = deviceType, userAgent = userAgent, clientAddress = address }
              , ()
              )
         else (s, ())

  -- set display cookie
  -- Note only the server set the cookie.
  setCookieHeader <- do
    currentDisplay <- withSession sessionId getDisplay
    let displaySetCookie = defaultSetCookie
          { setCookieName     = "display"
          , setCookieValue    = bs_packChars (show currentDisplay)
          , setCookieExpires  = Nothing
          , setCookieHttpOnly = False
          , setCookiePath     = Just "/"
          , setCookieSecure   = False
          }
    let header = ("Set-Cookie", Cookies.renderSetCookie displaySetCookie)
    pure (header :)

  liftIO $ app req \res ->
    let res' = mapResponseHeaders setCookieHeader res
     in respond res'

  where
    onErr err = do
      respond $ responseLBS (status500) [] (err.errBody)


-- | If session is not present, create a new session
-- If session exists, extend it by adding `env.sessionDuration` to the current
-- UTCTime.
sessionMiddleware :: Env -> Middleware
sessionMiddleware env app req respond = toIO onErr env do
  let mCookie    = lookup "Cookie" (requestHeaders req)
  let mSessionId = mCookie >>= parseHeader' >>= Cookies.fromCookies
  case mSessionId of
    Just sessionId -> do
      eSession <- try $ withSession sessionId pure
      case eSession of
        -- Not in memory: maybe a session from before a restart, in the state file.
        Left (FilehubError InvalidSession _) -> do
          restored <- restoreSession sessionId
          if restored
            then extendSession sessionId >> liftIO (app req respond)
            else respondWithNewSession
        Left err                             -> throwIO err
        Right _                              -> do extendSession sessionId
                                                   liftIO $ app req respond

    Nothing -> do
      logTrace_ [i|[0vz333] No session found.|]
      respondWithNewSession
  where
    respondWithNewSession = do
      session <- newSession
      let sessionIdSetCookie = defaultSetCookie
            { setCookieName     = "sessionId"
            , setCookieValue    = let SessionId sid = session.sessionId in UUID.toASCIIBytes sid
            , setCookieExpires  = Just session.expireDate
#ifdef DEBUG
            , setCookieHttpOnly = False
#else
            , setCookieHttpOnly = True
#endif
            , setCookiePath     = Just "/"
              -- Over HTTPS, only ever sent over HTTPS. Lax: other sites' requests
              -- don't carry it, but a link to Filehub (a shared one) still does.
            , setCookieSecure   = requestScheme req == Https
            , setCookieSameSite = Just sameSiteLax
            }
      let sessionId@(SessionId sid) = session.sessionId
      let setCookieHeader           = ("Set-Cookie", Cookies.renderSetCookie sessionIdSetCookie)
      let injectedCookieHeader      = ("Cookie", "sessionId=" <> UUID.toASCIIBytes sid)
      let req'                      = req { requestHeaders = injectedCookieHeader : requestHeaders req }
      logTrace_ [i|[vzs0e1] New session: #{sessionId}|]
      liftIO $ app req' \res ->
        let res' = mapResponseHeaders (setCookieHeader :) res
         in respond res'
    onErr _ = respond $ responseLBS status500 [] "server error"


-- | One line per request through the app logger, so request lines never interleave
-- with application logs. Assets are logged only when they fail or are slow.
requestLogMiddleware :: Env -> Middleware
requestLogMiddleware env app req respond = do
  start <- time_now
  app req \res -> do
    received <- respond res
    end <- time_now
    let code    = statusCode (responseStatus res)
        elapsed = time_diff end start
        msg     = txt_concat
          [ txt_decode (requestMethod req), " "
          , txt_decode (rawPathInfo req <> rawQueryString req), " "
          , txt_pack (show code), " "
          , txt_pack (show (round (elapsed * 1000) :: Int)), "ms"
          ]
    for_ (requestLogLevel code elapsed) \level ->
      runLogT "http" env.logger env.logLevel (logMessage level msg emptyObject)
    pure received
  where
    isAsset = any (`BC.isPrefixOf` rawPathInfo req) ["/static", "/serve"]
    requestLogLevel code elapsed
      | code >= 500              = Just LogAttention
      | code >= 400 || elapsed > 1 = Just LogInfo
      | isAsset                  = Nothing
      | otherwise                = Just LogTrace


-- | We want to strict all cookies on responds to static files, otherwise CDN will not cache these
--   content.
stripCookiesForStatic :: Middleware
stripCookiesForStatic app req respond
  | not (null path), "static":_ <- path = app req \res -> do respond $ mapResponseHeaders (filter (\(h,_) -> h /= hSetCookie)) res
  | otherwise = app req respond
  where path = pathInfo req


-- | Global per-IP rate limiter.  Per-category limits (login, upload, download,
-- search, shared links) are enforced by AuthProtect combinators in the route
-- types — no stringly-typed path matching needed here.
-- Static assets are exempt so CDN / browser pre-fetching is unaffected.
rateLimitMiddleware :: Env -> Middleware
rateLimitMiddleware env app req respond
  | "/static" `BC.isPrefixOf` rawPathInfo req = app req respond
  | otherwise = do
      ok <- RateLimit.check env.rateLimiters.global (clientIP env.trustProxy req)
      if ok
        then app req respond
        else respond $ responseLBS status429
               [("Content-Type", "text/plain; charset=utf-8")]
               "Too many requests"


------------------------------------
-- Application
------------------------------------


application :: Env -> Application
application env
  = Wai.Middleware.gzip Wai.Middleware.defaultGzipSettings
  . (if env.enableWAILog then requestLogMiddleware env else id)
  . stripCookiesForStatic
  . Wai.Middleware.exposeHeaders
  . rateLimitMiddleware env
  . sessionMiddleware env
  . Wai.Middleware.dedupHeadersKeepLast
  . displayMiddleware env
  . serveWithContextT Routes.api ctx (Filehub.Handler.toServantHandler env)
  $ server env
  where
    ctx = Filehub.Handler.sessionHandler env
        :. Filehub.Handler.readOnlyHandler env
        :. Filehub.Handler.desktopOnlyHandler env
        :. Filehub.Handler.mobileOnlyHandler env
        :. Filehub.Handler.loginHandler env
        :. Filehub.Handler.sharedLinkPermitHandler env
        :. Filehub.Handler.rateLimitLoginHandler env
        :. Filehub.Handler.rateLimitUploadHandler env
        :. Filehub.Handler.rateLimitDownloadHandler env
        :. Filehub.Handler.rateLimitSearchHandler env
        :. Filehub.Handler.rateLimitSharedLinkHandler env
        :. Filehub.Handler.schemeHandler env
        :. EmptyContext
