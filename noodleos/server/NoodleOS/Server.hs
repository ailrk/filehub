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
-- This module implements the noodleos server. Most of the server is implemented with servant handlers.
-- Some features that are hard to implement with servant are provided through wai middleware.
module NoodleOS.Server (application) where

import NoodleOS.Prelude
import Data.Aeson ((.:), withObject)
import Data.Aeson.Types (parseMaybe)
import Data.ByteString.Char8 qualified as BC
import Data.Char qualified as Char
import Data.FileEmbed qualified as FileEmbed
import Data.UUID qualified as UUID
import NoodleOS.Server.Cookie qualified as Cookies
import NoodleOS.Env (Env (..))
import NoodleOS.Error ( NoodleOSError(..), Error' (..) )
import NoodleOS.Server.Handler (ConfirmLogin, RequestScheme(..), clientIP, requestScheme)
import NoodleOS.Server.Handler qualified
import NoodleOS.Monad
import NoodleOS.Server.QQ qualified
import NoodleOS.Routes (Api (..))
import NoodleOS.Routes qualified as Routes
import NoodleOS.Server.Admin qualified
import NoodleOS.Server.People qualified
import NoodleOS.Server.File qualified
import NoodleOS.Server.Login qualified
import NoodleOS.Server.Notification qualified
import NoodleOS.Server.Search qualified
import NoodleOS.Server.History qualified
import NoodleOS.Server.Settings qualified
import NoodleOS.Server.TargetSignIn qualified
import NoodleOS.Server.TargetSignIn (signInPath)
import NoodleOS.Server.Profile qualified
import NoodleOS.Server.Workspace qualified
import NoodleOS.Server.Presence qualified
import NoodleOS.Server.SharedLink qualified
import NoodleOS.Server.Static qualified
import NoodleOS.Server.UI (index, clear)
import NoodleOS.Server.UI qualified
import NoodleOS.Server.UI.Platform.Common (sidebarUsage)
import NoodleOS.Server.UI.Platform.Desktop qualified as Server.Desktop
import NoodleOS.Server.UI.Platform.Mobile qualified as Server.Mobile
import NoodleOS.Server.Util (withQueryParam)
import NoodleOS.Session (SessionId(..), getDisplay, firstTargetId, withSession_, withSession, extendSession, newSession, restoreSession, sessionIsAdmin)
import Control.Exception (fromException)
import NoodleOS.Template.Common qualified as Template
import NoodleOS.Types (Display (..), Resolution, NoodleOSEvent (..))
import NoodleOS.Types (Session(..))
import NoodleOS.RateLimit qualified as RateLimit
import NoodleOS.Display qualified as Display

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
import Servant (Context (..), Header, Headers, addHeader, err400, err403, err500, serveWithContextT, errBody, errHeaders)
import Servant.Server.Generic (AsServerT)
import NoodleOS.Target.Types (TargetId)
import Web.Cookie (SetCookie (..), defaultSetCookie, sameSiteLax)
import Network.HTTP.Headers.Extended (parseHeader')


------------------------------------
-- Sever endpoints
------------------------------------


server :: Env -> Api (AsServerT NoodleOS)
server env = Api
  { initialize                 = initialize
  , home                       = home
  , listen                     = NoodleOS.Server.Notification.listen
  , loginPage                  = NoodleOS.Server.Login.loginPage
  , setup                      = NoodleOS.Server.Login.setup
  , loginAuthSimple            = NoodleOS.Server.Login.loginAuthSimple
  , loginAuthOIDCRedirect      = NoodleOS.Server.Login.loginAuthOIDCRedirect
  , loginAuthOIDCCallback      = NoodleOS.Server.Login.loginAuthOIDCCallback
  , logout                     = NoodleOS.Server.Login.logout
  , cd                         = NoodleOS.Server.File.cd
  , newFile                    = NoodleOS.Server.File.newFile
  , updateFile                 = NoodleOS.Server.File.updateFile
  , rename                     = NoodleOS.Server.File.rename
  , delete                     = NoodleOS.Server.File.delete
  , newFolder                  = NoodleOS.Server.File.newFolder
  , editorModal                = NoodleOS.Server.UI.editorModal
  , search                     = NoodleOS.Server.Search.search
  , sortTable                  = NoodleOS.Server.UI.sortTable
  , refreshView                = NoodleOS.Server.UI.refreshView
  , selectLayout               = NoodleOS.Server.UI.selectLayout
  , selectRows                 = NoodleOS.Server.UI.selectRows
  , upload                     = NoodleOS.Server.File.upload
  , download                   = NoodleOS.Server.File.download
  , copy                       = NoodleOS.Server.File.copy
  , copy1                      = NoodleOS.Server.File.copy1
  , cut                        = NoodleOS.Server.File.cut
  , cut1                       = NoodleOS.Server.File.cut1
  , paste                      = NoodleOS.Server.File.paste
  , move                       = NoodleOS.Server.File.move
  , cancel                     = NoodleOS.Server.UI.cancel
  , changeTarget               = changeTarget
  , shared                     = NoodleOS.Server.SharedLink.shared
  , sharedFile                 = NoodleOS.Server.SharedLink.sharedFile
  , sharedPreview              = NoodleOS.Server.SharedLink.sharedPreview
  , sharedAuth                 = NoodleOS.Server.SharedLink.sharedAuth
  , sharedAuthPost             = NoodleOS.Server.SharedLink.sharedAuthPost
  , share                      = NoodleOS.Server.SharedLink.share
  , shareForFile               = NoodleOS.Server.SharedLink.shareForFile
  , shareAuto                  = NoodleOS.Server.SharedLink.shareAuto
  , shareLinks                 = NoodleOS.Server.SharedLink.shareLinks
  , revokeLink                 = NoodleOS.Server.SharedLink.revokeLink
  , editLinkForm               = NoodleOS.Server.SharedLink.editLinkForm
  , shareLinkRow               = NoodleOS.Server.SharedLink.shareLinkRow
  , updateLink                 = NoodleOS.Server.SharedLink.updateLink
  , themeCss                   = NoodleOS.Server.Static.themeCss
  , themeBoot                  = NoodleOS.Server.Static.themeBoot
  , serve                      = NoodleOS.Server.File.serve env
  , thumbnail                  = NoodleOS.Server.File.thumbnail env
  , toggleSidebar              = NoodleOS.Server.UI.toggleSidebar
  , sidebarUsage               = \sessionId _ mTargetId ->
                                   withQueryParam mTargetId >>= sidebarUsage sessionId
  , manifest                   = NoodleOS.Server.Static.manifest
  , favicon                    = pure $(FileEmbed.makeRelativeToProject "data/noodleos/favicon.ico" >>= FileEmbed.embedFile)
  , static                     = NoodleOS.Server.Static.static
  , offline                    = pure Template.offline
  , history                    = NoodleOS.Server.History.history
  , workspaceStateGet          = NoodleOS.Server.Workspace.getWorkspaceState
  , workspaceStatePut          = NoodleOS.Server.Workspace.putWorkspaceState
  , workspacePresence          = NoodleOS.Server.Presence.putPresence
  , adminState                 = NoodleOS.Server.Admin.adminState
  , adminPutUser               = NoodleOS.Server.Admin.adminPutUser
  , adminLogoutUser            = NoodleOS.Server.Admin.adminLogoutUser
  , adminAddToRoom             = NoodleOS.Server.Admin.adminAddToRoom
  , peopleState                = NoodleOS.Server.People.peopleState
  , putRoom                    = NoodleOS.Server.People.putRoom
  , adminPlugins               = NoodleOS.Server.Admin.adminPlugins
  , adminPutRoom               = NoodleOS.Server.Admin.adminPutRoom
  , adminDeleteRoom            = NoodleOS.Server.Admin.adminDeleteRoom
  , adminRemoveFromRoom        = NoodleOS.Server.Admin.adminRemoveFromRoom
  , adminDeleteUser            = NoodleOS.Server.Admin.adminDeleteUser
  , healthz                    = healthz
  , settingsPanel              = NoodleOS.Server.Settings.settingsPanel
  , endSession                 = NoodleOS.Server.Profile.endSession
  , putAvatar                  = NoodleOS.Server.Profile.putAvatar
  , deleteAvatar               = NoodleOS.Server.Profile.deleteAvatar
  , avatar                     = NoodleOS.Server.Profile.avatar
  , settingsExport             = NoodleOS.Server.Settings.settingsExport
  , settingsAddJsPlugin        = NoodleOS.Server.Settings.settingsAddJsPlugin
  , settingsUpdateJsPlugin     = NoodleOS.Server.Settings.settingsUpdateJsPlugin
  , settingsDeleteJsPlugin     = NoodleOS.Server.Settings.settingsDeleteJsPlugin
  , pluginScripts              = NoodleOS.Server.Settings.pluginScripts
  , settingsHistory            = NoodleOS.Server.History.settingsHistory
  , targetSignIn               = NoodleOS.Server.TargetSignIn.targetSignIn
  , targetsHealth              = NoodleOS.Server.TargetSignIn.targetsHealth
  , targetWebhook              = NoodleOS.Server.TargetSignIn.targetWebhook
  , searchEverywhere           = NoodleOS.Server.Search.searchEverywhere
  , targetSignedIn             = NoodleOS.Server.TargetSignIn.targetSignedIn
  , settingsJsPluginVersions   = NoodleOS.Server.Settings.settingsJsPluginVersions
  , settingsRestoreJsPlugin    = NoodleOS.Server.Settings.settingsRestoreJsPlugin
  , settingsJsPluginSource     = NoodleOS.Server.Settings.settingsJsPluginSource
  , settingsAddTarget          = NoodleOS.Server.Settings.settingsAddTarget
  , settingsDeleteTarget       = NoodleOS.Server.Settings.settingsDeleteTarget
  , settingsSetLanguage        = NoodleOS.Server.Settings.settingsSetLanguage
  , settingsSetDefaultLanguage = NoodleOS.Server.Settings.settingsSetDefaultLanguage
  }


healthz :: SessionId -> NoodleOS Text
healthz _ = do
  let gitRev = txt_dropAround Char.isSpace
             $ txt_decode $(NoodleOS.Server.QQ.getGitRev)
  pure $ txt_concat [ gitRev, ", ok." ]


initialize :: SessionId -> Resolution -> NoodleOS (Html ())
initialize sessionId res = do
  withSession_ sessionId \s -> pure
    ( s { resolution = (Just res)}
    , ()
    )
  clear sessionId
  targetId <- firstTargetId sessionId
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
home :: SessionId -> ConfirmLogin -> Maybe TargetId -> NoodleOS (Html ())
home sessionId _ mTargetId = do
  display <- withSession sessionId getDisplay
  m <- NoodleOS.Server.Static.manifest
  let background
        = fromMaybe "#000000"
        . flip parseMaybe m
        . withObject "manifest"
        $ (.: "theme_color")
  targetId <- case mTargetId of
    Just tid -> pure tid
    Nothing  -> firstTargetId sessionId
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
             -> NoodleOS (Headers '[Header "HX-Trigger-After-Swap" NoodleOSEvent] (Html ()))
changeTarget sessionId _ mTargetId = do
  clear sessionId
  targetId <- withQueryParam mTargetId
  html <- withRunInIO \unlift -> do
    unlift (index sessionId targetId)
      `catch` \(e :: SomeException) -> unlift case fromException e of
        -- Nobody is signed in to where its files are: an admin is sent to sign in
        -- (htmx follows HX-Redirect whatever the status); anyone else is told.
        Just (NoodleOSError SignInNeeded why) -> do
          admin <- sessionIsAdmin sessionId
          throwIO $ HTTPError if admin
            then err403 { errHeaders = [ ("HX-Redirect", txt_encode (signInPath targetId)) ] }
            else err403 { errBody = lBS_fromStrict (txt_encode (txt_pack why <> ": an admin has to, before this storage can be used")) }
        _ -> do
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
        Left (NoodleOSError InvalidSession _) -> do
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
              -- don't carry it, but a link to noodleOS (a shared one) still does.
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
  . serveWithContextT Routes.api ctx (NoodleOS.Server.Handler.toServantHandler env)
  $ server env
  where
    ctx = NoodleOS.Server.Handler.sessionHandler env
        :. NoodleOS.Server.Handler.readOnlyHandler env
        :. NoodleOS.Server.Handler.desktopOnlyHandler env
        :. NoodleOS.Server.Handler.mobileOnlyHandler env
        :. NoodleOS.Server.Handler.loginHandler env
        :. NoodleOS.Server.Handler.sharedLinkPermitHandler env
        :. NoodleOS.Server.Handler.rateLimitLoginHandler env
        :. NoodleOS.Server.Handler.rateLimitUploadHandler env
        :. NoodleOS.Server.Handler.rateLimitDownloadHandler env
        :. NoodleOS.Server.Handler.rateLimitSearchHandler env
        :. NoodleOS.Server.Handler.rateLimitSharedLinkHandler env
        :. NoodleOS.Server.Handler.schemeHandler env
        :. EmptyContext
