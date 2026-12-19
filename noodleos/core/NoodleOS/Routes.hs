{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE CPP #-}
{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-type-patterns #-}
-- |
-- Maintainer  :  jimmy@ailrk.com
-- Copyright   :  (c) 2025-present Jinyang yao
--
-- This module defines the Api type, thethe single Servant named routes for the
-- entire application.
--
-- == HTMX ==
-- Endpoints that return headers starting with `HX-` use HTMX’s HX-Trigger Response Headers feature.
-- These headers can instruct HTMX to perform actions such as redirecting the current page or firing
-- custom event handlers with a payload. For these endpoints to work correctly, HTMX must already be
-- loaded on the page.
--
-- == AuthProtect ==
-- Some endpoints are protected by the `AuthProtect` combinator. Most of the rules are implemented in
-- `NoodleOS.Server.Handler`.
module NoodleOS.Routes
  ( Api(..)
  , API
  , api
  , apiLinks
  , apiLinksConf
  , LinkConf(..)
  , AsLinkConf
  )
  where

import NoodleOS.Prelude
import Data.Data (Proxy(..))
import GHC.Generics (M1(..), K1(..), (:*:)(..), to)
import Lucid.Htmx (Swap(..))
import Servant
    ( (:>),
      Get,
      PlainText,
      NamedRoutes,
      Get,
      (:-),
      QueryParam,
      Post,
      ReqBody,
      FormUrlEncoded,
      JSON,
      OctetStream,
      Delete,
      Put,
      QueryFlag,
      Header,
      Headers,
      StreamGet,
      NoFraming,
      NoContent,
      CaptureAll,
      QueryParams,
      Capture,
      Raw,
      GenericMode(..),
      Link,
    )
import Servant.Links (AsLink, allFieldLinks)
import Lucid
import Servant.Multipart (Mem, MultipartForm, MultipartData(..))
import Servant.HTML.Lucid (HTML)
import Servant.API.Experimental.Auth (AuthProtect)
import Servant.API.EventStream (ServerSentEvents, RecommendedEventSourceHeaders)
import Servant.Server.Experimental.Auth (AuthServerData)
import Prelude hiding (readFile)
import NoodleOS.Types
    ( ClientPath(..)
    , NewFile(..)
    , NewFolder(..)
    , SearchWord(..)
    , SortFileBy(..)
    , UpdatedFile(..)
    , NoodleOSEvent(..)
    , SessionId
    , Resolution(..)
    , Manifest
    , Css
    , Jpeg
    , JavaScript
    , LoginForm
    , SetupForm
    , MoveFile
    , RenameFile
    , JsPluginForm
    , AddTargetForm
    , LanguageForm
    )
import NoodleOS.Routes.Guard
import Conduit (ConduitT, ResourceT)
import Data.Aeson (Value)
import Data.Aeson qualified as Aeson
import Web.Cookie (SetCookie)
import NoodleOS.Target.Types (TargetId)
import NoodleOS.Notification.Types (Notification)
import NoodleOS.SharedLink (SharedLinkHash, SharedLinkPermit)
import NoodleOS.Types (SharedLinkAuth, ShareRequest, SharedLinkUpdate)
import NoodleOS.Session (Selected, Layout)


type instance AuthServerData (AuthProtect "session")              = SessionId
type instance AuthServerData (AuthProtect "readonly")             = ConfirmReadOnly
type instance AuthServerData (AuthProtect "desktop-only")         = ConfirmDesktopOnly
type instance AuthServerData (AuthProtect "mobile-only")          = ConfirmMobilOnly
type instance AuthServerData (AuthProtect "login")                = ConfirmLogin
type instance AuthServerData (AuthProtect "sharedlink")           = Maybe SharedLinkPermit
type instance AuthServerData (AuthProtect "rate-limit-login")     = ConfirmRateLimitLogin
type instance AuthServerData (AuthProtect "rate-limit-upload")    = ConfirmRateLimitUpload
type instance AuthServerData (AuthProtect "rate-limit-download")  = ConfirmRateLimitDownload
type instance AuthServerData (AuthProtect "rate-limit-search")    = ConfirmRateLimitSearch
type instance AuthServerData (AuthProtect "rate-limit-sharedlink") = ConfirmRateLimitSharedLink
type instance AuthServerData (AuthProtect "scheme")               = RequestScheme


-- | noodleOS custom headers are in format `X-NoodleOS-*`. They are usually used to report the server state
--   change to the frontend. E.g when /cancel is called, the server will clear the selection and copy state.
--   the new state like the total number of selected items is reported via `X-NoodleOS-Selected-Count`.


data Api mode = Api
  { initialize            :: mode
                          :- "init"
                          :> AuthProtect "session"
                          :> ReqBody '[FormUrlEncoded] Resolution
                          :> Post '[HTML] (Html ())


  , home                  :: mode
                          :- AuthProtect "session"
                          :> AuthProtect "login"
                          :> QueryParam "target" TargetId
                          :> Get '[HTML] (Html ())


  , listen                :: mode
                          :- "listen"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> ServerSentEvents
                              (RecommendedEventSourceHeaders (ConduitT () Notification IO ()))


  , loginPage             :: mode
                          :- "login"
                          :> AuthProtect "session"
                          :> Header "Cookie" Text
                          :> QueryParam "error" Text
                          :> Get '[HTML] (Html ())


  -- Make the first admin, with the setup secret.
  , setup                 :: mode
                          :- "setup"
                          :> AuthProtect "session"
                          :> AuthProtect "rate-limit-login"
                          :> AuthProtect "scheme"
                          :> ReqBody '[FormUrlEncoded] SetupForm
                          :> Post '[HTML] (Headers '[ Header "Set-Cookie" SetCookie
                                                    , Header "HX-Redirect" Text
                                                    ] (Html ()))


  , loginAuthSimple       :: mode
                          :- "login"
                          :> AuthProtect "session"
                          :> AuthProtect "rate-limit-login"
                          :> AuthProtect "scheme"
                          :> ReqBody '[FormUrlEncoded] LoginForm
                          :> Post '[HTML] (Headers '[ Header "Set-Cookie" SetCookie
                                                    , Header "HX-Redirect" Text
                                                    ] (Html ()))


  -- Signing in to a target whose files are behind a sign-in (an admin's):
  -- to where they are, and back with what it gave (NoodleOS.Server.TargetSignIn).
  , targetSignIn          :: mode
                          :- "targets" :> Capture "id" TargetId :> "sign-in"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> AuthProtect "scheme"
                          :> Header "Host" Text
                          :> Get '[HTML] NoContent

  -- What a target's service sends when something happens there (a bucket's
  -- events, say): handed to the target's plugin, which knows whether it's
  -- really from the service (NoodleOS.Server.TargetSignIn.targetWebhook).
  -- Not behind a login: it's the service that calls, not a person.
  , targetWebhook         :: mode
                          :- "targets" :> Capture "id" TargetId :> "webhook"
                          :> Header "Authorization" Text
                          :> ReqBody '[JSON] Aeson.Value
                          :> Post '[JSON] NoContent

  , targetSignedIn        :: mode
                          :- "targets" :> Capture "id" TargetId :> "signed-in"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> QueryParam "code" Text
                          :> QueryParam "state" Text
                          :> QueryParam "error" Text
                          :> Get '[HTML] NoContent


  , loginAuthOIDCRedirect :: mode
                          :- "login" :> "oidc" :> "redirect"
                          :> AuthProtect "session"
                          :> AuthProtect "rate-limit-login"
                          :> Capture "provider_name" Text
                          :> Get '[HTML] NoContent


  , loginAuthOIDCCallback :: mode
                          :- "login" :> "oidc" :> "callback"
                          :> AuthProtect "session"
                          :> AuthProtect "rate-limit-login"
                          :> AuthProtect "scheme"
                          -- on success
                          :> QueryParam "code"  Text
                          :> QueryParam "state" Text
                          -- on error
                          :> QueryParam "error" Text
                          :> QueryParam "error_description" Text
                          -- shared
                          :> QueryParam "iss"   Text
                          :> QueryParam "state" Text
                          :> Get '[HTML]  NoContent

  , logout                :: mode
                          :- "logout"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> AuthProtect "scheme"
                          :> Post '[HTML] (Headers '[ Header "Set-Cookie" SetCookie
                                                    , Header "HX-Redirect" Text
                                                    ] NoContent)


  , cd                    :: mode
                          :- "cd"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> Header "X-NoodleOS-TargetId" TargetId
                          :> QueryParam "dir" ClientPath
                          :> Get '[HTML] (Headers '[ Header "HX-Trigger-After-Swap" NoodleOSEvent ] (Html ()))


  , newFile               :: mode
                          :- "files" :> "new"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> AuthProtect "readonly"
                          :> Header "X-NoodleOS-TargetId" TargetId
                          :> ReqBody '[FormUrlEncoded] NewFile
                          :> Post '[HTML] (Html ())


  , updateFile            :: mode
                          :- "files" :> "update"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> AuthProtect "readonly"
                          :> Header "X-NoodleOS-TargetId" TargetId
                          :> ReqBody '[FormUrlEncoded] UpdatedFile
                          :> Post '[HTML] (Html ())


  , rename                :: mode
                          :- "files" :> "rename"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> AuthProtect "readonly"
                          :> Header "X-NoodleOS-TargetId" TargetId
                          :> ReqBody '[FormUrlEncoded] RenameFile
                          :> Post '[HTML] (Headers ' [ Header "HX-Trigger" NoodleOSEvent ] (Html ()))


  , delete                :: mode
                          :- "files" :> "delete"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> AuthProtect "readonly"
                          :> Header "X-NoodleOS-TargetId" TargetId
                          :> QueryParams "file" ClientPath
                          :> QueryFlag "selected"
                          :> Delete '[HTML] (Headers '[ Header "X-NoodleOS-Selected-Count" Int ] (Html ()))


  , copy                  :: mode
                          :- "files" :> "copy"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> AuthProtect "readonly"
                          :> Header "X-NoodleOS-TargetId" TargetId
                          :> QueryParams "file" ClientPath
                          :> Get '[HTML] (Html ())


  , copy1                 :: mode
                          :- "files" :> "copy1"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> AuthProtect "readonly"
                          :> Header "X-NoodleOS-TargetId" TargetId
                          :> QueryParam "file" ClientPath
                          :> Get '[HTML] (Html ())


  , cut                   :: mode
                          :- "files" :> "cut"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> AuthProtect "readonly"
                          :> Header "X-NoodleOS-TargetId" TargetId
                          :> QueryParams "file" ClientPath
                          :> Get '[HTML] (Html ())


  , cut1                  :: mode
                          :- "files" :> "cut1"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> AuthProtect "readonly"
                          :> Header "X-NoodleOS-TargetId" TargetId
                          :> QueryParam "file" ClientPath
                          :> Get '[HTML] (Html ())


  , paste                 :: mode
                          :- "files" :> "paste"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> AuthProtect "readonly"
                          :> Header "X-NoodleOS-TargetId" TargetId
                          :> Post '[HTML] (Headers '[ Header "X-NoodleOS-Selected-Count" Int ] (Html ()))


  , move                  :: mode
                          :- "files" :> "move"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> AuthProtect "readonly"
                          :> Header "X-NoodleOS-TargetId" TargetId
                          :> ReqBody '[FormUrlEncoded] MoveFile
                          :> Post '[HTML] (Headers '[ Header "HX-Trigger" NoodleOSEvent ] (Html ()))


  , newFolder             :: mode
                          :- "folders" :> "new"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> AuthProtect "readonly"
                          :> Header "X-NoodleOS-TargetId" TargetId
                          :> ReqBody '[FormUrlEncoded] NewFolder
                          :> Post '[HTML] (Html ())


  , editorModal           :: mode
                          :- "modal" :> "editor"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> Header "X-NoodleOS-TargetId" TargetId
                          :> QueryParam "file" ClientPath
                          :> QueryParam "ft" TargetId
                          :> Get '[HTML] (Html ())


  , search                :: mode
                          :- "search"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> AuthProtect "rate-limit-search"
                          :> Header "X-NoodleOS-TargetId" TargetId
                          :> ReqBody '[FormUrlEncoded] SearchWord
                          :> Post '[HTML] (Html ())


  -- Files by name, in every target the session may see (NoodleOS.FileIndex): the search palette.
  , searchEverywhere      :: mode
                          :- "search" :> "everywhere"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> AuthProtect "rate-limit-search"
                          :> QueryParam "q" Text
                          :> Get '[JSON] Aeson.Value


  -- The folder the session is in, as it is now (after a FolderChanged notice).
  , refreshView           :: mode
                          :- "view"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> Header "X-NoodleOS-TargetId" TargetId
                          :> Get '[HTML] (Html ())


  , sortTable             :: mode
                          :- "table" :> "sort"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> Header "X-NoodleOS-TargetId" TargetId
                          :> QueryParam "by" SortFileBy
                          :> Get '[HTML] NoContent


  , selectLayout          :: mode
                          :- "layout"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> Header "X-NoodleOS-TargetId" TargetId
                          :> QueryParam "as" Layout
                          :> Get '[HTML] (Headers '[ Header "HX-Trigger" NoodleOSEvent ] (Html ()))


  , selectRows            :: mode
                          :- "table" :> "select"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> Header "X-NoodleOS-TargetId" TargetId
                          :> ReqBody '[FormUrlEncoded] Selected
                          :> Post '[HTML] (Headers '[ Header "X-NoodleOS-Selected-Count" Int ] (Html ()))


  , upload                :: mode
                          :- "upload"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> AuthProtect "readonly"
                          :> AuthProtect "rate-limit-upload"
                          :> Header "X-NoodleOS-TargetId" TargetId
                          :> MultipartForm Mem (MultipartData Mem)
                          :> Post '[HTML] (Html ())


  , download              :: mode
                          :- "download"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> AuthProtect "rate-limit-download"
                          :> QueryParam "target" TargetId
                          :> QueryParams "file" ClientPath
                          :> StreamGet NoFraming OctetStream (Headers '[ Header "Content-Disposition" String ] (ConduitT () ByteString (ResourceT IO) ()))


  , cancel                :: mode
                          :- "cancel"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> Header "X-NoodleOS-TargetId" TargetId
                          :> Post '[HTML] (Headers '[ Header "X-NoodleOS-Selected-Count" Int ] (Html ()))


  , changeTarget          :: mode
                          :- "target" :> "change"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> QueryParam "target" TargetId
                          :> Get '[HTML] (Headers '[ Header "HX-Trigger-After-Swap" NoodleOSEvent ] (Html ()))


  , sharedAuth            :: mode
                          :- "s" :> "auth"
                          :> AuthProtect "session"
                          :> AuthProtect "rate-limit-sharedlink"
                          :> QueryParam "hash" SharedLinkHash
                          :> Get '[HTML] (Html ())


  , sharedAuthPost        :: mode
                          :- "s" :> "auth"
                          :> AuthProtect "session"
                          :> AuthProtect "rate-limit-sharedlink"
                          :> ReqBody '[FormUrlEncoded] SharedLinkAuth
                          :> Post '[HTML] (Html ())


  , shared                :: mode
                          :- "s"
                          :> AuthProtect "session"
                          :> AuthProtect "sharedlink"
                          :> AuthProtect "rate-limit-sharedlink"
                          :> Capture "hash" SharedLinkHash
                          :> QueryParam "file" ClientPath
                          :> Get '[HTML] (Html ())


  , sharedFile            :: mode
                          :- "s"
                          :> AuthProtect "session"
                          :> AuthProtect "sharedlink"
                          :> AuthProtect "rate-limit-sharedlink"
                          :> Capture "hash" SharedLinkHash
                          :> "file"
                          :> QueryFlag "inline"
                          :> QueryParam "file" ClientPath
                          :> StreamGet NoFraming OctetStream
                               (Headers '[ Header "Content-Disposition" String ]
                                         (ConduitT () ByteString (ResourceT IO) ()))


  , sharedPreview         :: mode
                          :- "s"
                          :> AuthProtect "session"
                          :> AuthProtect "sharedlink"
                          :> AuthProtect "rate-limit-sharedlink"
                          :> Capture "hash" SharedLinkHash
                          :> "preview"
                          :> QueryParam "file" ClientPath
                          :> Get '[HTML] (Html ())


  , share                 :: mode
                          :- "share"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> Header "X-NoodleOS-TargetId" TargetId
                          :> ReqBody '[FormUrlEncoded] ShareRequest
                          :> Post '[HTML] (Html ())


  , shareLinks            :: mode
                          :- "share" :> "links"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> Get '[HTML] (Html ())


  , revokeLink            :: mode
                          :- "share" :> "links" :> "revoke"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> QueryParam "hash" SharedLinkHash
                          :> Delete '[HTML] (Html ())


  , editLinkForm          :: mode
                          :- "share" :> "links" :> "edit"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> QueryParam "hash" SharedLinkHash
                          :> Get '[HTML] (Html ())


  , shareLinkRow          :: mode
                          :- "share" :> "links" :> "row"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> QueryParam "hash" SharedLinkHash
                          :> Get '[HTML] (Html ())


  , updateLink            :: mode
                          :- "share" :> "links" :> "update"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> ReqBody '[FormUrlEncoded] SharedLinkUpdate
                          :> Post '[HTML] (Html ())

  -- Look up an active no-passcode share link for a file; returns the hash as plain text or 404.
  , shareForFile          :: mode
                          :- "share" :> "for-file"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> Header "X-NoodleOS-TargetId" TargetId
                          :> QueryParam "file" ClientPath
                          :> Get '[PlainText] Text

  -- Create (or return existing) no-passcode indefinite readonly share link; returns hash as plain text.
  , shareAuto             :: mode
                          :- "share" :> "auto"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> Header "X-NoodleOS-TargetId" TargetId
                          :> QueryParam "file" ClientPath
                          :> Post '[PlainText] Text

  -- The Raw handler is a wai-static-app, the endpoint has the following format:
  -- /serve?file=<clientpath>
  , serve                 :: mode
                          :- "serve"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> AuthProtect "rate-limit-download"
                          :> Raw


  -- A small picture of an image, for the grid (NoodleOS.Server.File.thumbnail).
  , thumbnail             :: mode
                          :- "thumbnail"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> AuthProtect "rate-limit-download"
                          :> Raw


  , toggleSidebar         :: mode
                          :- "sidebar"
                          :> "toggle"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> Get '[HTML] NoContent


  , sidebarUsage          :: mode
                          :- "sidebar"
                          :> "usage"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> QueryParam "target" TargetId
                          :> Get '[HTML] (Html ())



  -- Light or dark is the browser's choice (js/theme.ts): the server gives
  -- both themes, and a script that picks one before the page paints.
  , themeCss              :: mode :- "theme.css" :> Get '[Css] ByteString
  , themeBoot             :: mode :- "theme.js"  :> Get '[JavaScript] Text


  , manifest              :: mode :- "manifest.json" :> Get '[Manifest] Value


  , favicon               :: mode :- "favicon.ico" :> Get '[OctetStream] ByteString


  -- /static serves       static files, it faces the same problem /serve has.
  , static                :: mode :- "static"
                          :> CaptureAll "file" FilePath
                          :> Get '[OctetStream]  (Headers '[ Header "Content-Type" String
                                                           , Header "Cache-Control" String
                                                           , Header "ETag" String
                                                           ] ByteString)


  , offline               :: mode :- "offline" :> Get '[HTML] (Html ())


  , history               :: mode
                          :- "history"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> Get '[HTML] (Html ())

  , workspaceStateGet     :: mode
                          :- "workspace" :> "state"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> Get '[JSON] Aeson.Value

  , workspaceStatePut     :: mode
                          :- "workspace" :> "state"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> QueryParam "doc" Text
                          :> ReqBody '[JSON] Aeson.Value
                          :> Put '[JSON] Aeson.Value

  -- Where this tab is in the workspace; answers with who else is there.
  , workspacePresence     :: mode
                          :- "workspace" :> "presence"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> ReqBody '[JSON] Aeson.Value
                          :> Post '[JSON] Aeson.Value

  -- Who's here and the rooms, for everyone signed in (the Users tool).
  , peopleState           :: mode
                          :- "people"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> Get '[JSON] Aeson.Value

  -- Go to a room one was added to, or back to one's own.
  , putRoom               :: mode
                          :- "room"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> ReqBody '[JSON] Aeson.Value
                          :> Put '[JSON] Aeson.Value

  -- Users and grants, for admins (the Users tool's admin part).
  , adminState            :: mode
                          :- "admin" :> "state"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> Get '[JSON] Aeson.Value

  , adminPutUser          :: mode
                          :- "admin" :> "users"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> ReqBody '[JSON] Aeson.Value
                          :> Put '[JSON] Aeson.Value

  , adminDeleteUser       :: mode
                          :- "admin" :> "users" :> Capture "id" Text
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> Delete '[JSON] Aeson.Value

  -- The backend and auth plugins: running or not, and what they last said.
  , adminPlugins          :: mode
                          :- "admin" :> "plugins"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> Get '[JSON] Aeson.Value

  -- Make a room, or change what it grants.
  , adminPutRoom          :: mode
                          :- "admin" :> "rooms"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> ReqBody '[JSON] Aeson.Value
                          :> Put '[JSON] Aeson.Value

  , adminDeleteRoom       :: mode
                          :- "admin" :> "rooms" :> Capture "name" Text
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> Delete '[JSON] Aeson.Value

  -- Add someone to a room (they may go there), or take them out of it.
  , adminAddToRoom        :: mode
                          :- "admin" :> "rooms" :> Capture "name" Text :> "members" :> Capture "id" Text
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> Put '[JSON] Aeson.Value

  , adminRemoveFromRoom   :: mode
                          :- "admin" :> "rooms" :> Capture "name" Text :> "members" :> Capture "id" Text
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> Delete '[JSON] Aeson.Value

  -- Log a user out everywhere.
  , adminLogoutUser       :: mode
                          :- "admin" :> "users" :> Capture "id" Text :> "logout"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> Post '[JSON] Aeson.Value

  , healthz               :: mode :- "healthz" :> AuthProtect "session" :> Get '[PlainText] Text

  -- The Settings panel.
  -- Literal segments declared before captures to satisfy the NamedRoutes router.
  , settingsPanel         :: mode
                          :- "settings"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> Get '[HTML] (Html ())

  , endSession            :: mode
                          :- "profile" :> "sessions" :> "end"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> QueryParam "session" Text
                          :> Post '[HTML] (Html ())

  -- One's own picture: set (a JPEG, cut square and small by the page), or removed.
  , putAvatar             :: mode
                          :- "avatar"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> ReqBody '[OctetStream] ByteString
                          :> Put '[HTML] (Html ())

  , deleteAvatar          :: mode
                          :- "avatar"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> Delete '[HTML] (Html ())

  -- Anyone's picture, for whoever is signed in.
  , avatar                :: mode
                          :- "avatar" :> Capture "user" Text
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> Get '[Jpeg] (Headers '[ Header "Cache-Control" Text
                                                   , Header "X-Content-Type-Options" Text ] ByteString)

  , settingsExport        :: mode
                          :- "settings" :> "export"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> Get '[PlainText] Text

  -- Literal segments before Capture to avoid ambiguity
  , settingsAddJsPlugin    :: mode
                          :- "settings" :> "js-plugins"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> ReqBody '[FormUrlEncoded] JsPluginForm
                          :> Post '[HTML] (Html ())

  -- New code for a plugin, from an editor: {base, source} → {hash}. `base`
  -- is the hash of the code the editor opened; refused if it's no longer that.
  , settingsUpdateJsPlugin :: mode
                          :- "settings" :> "js-plugins" :> Capture "name" Text
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> ReqBody '[JSON] Aeson.Value
                          :> Put '[JSON] Aeson.Value

  , settingsDeleteJsPlugin :: mode
                          :- "settings" :> "js-plugins" :> Capture "name" Text
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> Delete '[HTML] (Html ())

  -- Whether each remote target answered when last asked: the marks in the sidebar.
  , targetsHealth         :: mode
                          :- "targets" :> "health"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> Get '[JSON] Aeson.Value

  -- What was done to files: Settings → History.
  , settingsHistory       :: mode
                          :- "settings" :> "history"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> Get '[HTML] (Html ())

  -- The plugins pages run, as they are now: asked for when told they changed
  -- (the PluginsChanged notification), and swapped in out of band.
  , pluginScripts         :: mode
                          :- "plugins"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> Get '[HTML] (Html ())

  -- The codes a plugin has had (NoodleOS.Plugin.Versions).
  , settingsJsPluginVersions :: mode
                          :- "settings" :> "js-plugins" :> Capture "name" Text :> "versions"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> Get '[HTML] (Html ())

  -- One of them, by its hash: the code itself.
  , settingsJsPluginSource :: mode
                          :- "settings" :> "js-plugins" :> Capture "name" Text :> "versions" :> Capture "hash" Text
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> Get '[PlainText] Text

  -- Make an earlier one its code again.
  , settingsRestoreJsPlugin :: mode
                          :- "settings" :> "js-plugins" :> Capture "name" Text :> "versions" :> Capture "hash" Text
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> Post '[HTML] (Html ())

  , settingsAddTarget     :: mode
                          :- "settings" :> "targets"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> Header "X-NoodleOS-TargetId" TargetId
                          :> ReqBody '[FormUrlEncoded] AddTargetForm
                          :> Post '[HTML] (Html ())

  , settingsDeleteTarget  :: mode
                          :- "settings" :> "targets" :> Capture "id" TargetId
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> Header "X-NoodleOS-TargetId" TargetId
                          :> Delete '[HTML] (Html ())

  -- One's own language: the page comes back in it, without a reload.
  , settingsSetLanguage   :: mode
                          :- "settings" :> "language"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> Header "X-NoodleOS-TargetId" TargetId
                          :> ReqBody '[FormUrlEncoded] LanguageForm
                          :> Post '[HTML] (Html ())

  -- The language of those who haven't picked one (an admin's to set).
  , settingsSetDefaultLanguage :: mode
                          :- "settings" :> "default-language"
                          :> AuthProtect "session"
                          :> AuthProtect "login"
                          :> ReqBody '[FormUrlEncoded] LanguageForm
                          :> Post '[HTML] (Html ())
  }
  deriving Generic


type API = NamedRoutes Api


api :: Proxy API
api = Proxy @API


apiLinks :: Api (AsLink Link)
apiLinks = allFieldLinks @Api


data LinkConf = LinkConf
  { hxTarget :: Maybe Text
  , hxSwap   :: Swap
  , hxOn     :: Maybe (NoodleOSEvent, Text)
  }


data AsLinkConf


instance GenericMode AsLinkConf where
  type AsLinkConf :- api = HFromApi api


type family HFromApi api where
  HFromApi ("cd" :> r)                = LinkConf
  HFromApi ("files" :> r)             = LinkConf
  HFromApi ("modal" :> r)             = LinkConf
  HFromApi ("folders" :> r)           = LinkConf
  HFromApi ("search" :> r)            = LinkConf
  HFromApi ("table" :> r)             = LinkConf
  HFromApi ("layout" :> r)            = LinkConf
  HFromApi ("upload" :> r)            = LinkConf
  HFromApi ("cancel" :> r)            = LinkConf
  HFromApi ("logout" :> r)            = LinkConf
  HFromApi ("target" :> r)            = LinkConf
  HFromApi ("sidebar" :> r)           = LinkConf
  HFromApi ("settings" :> r)          = LinkConf
  HFromApi x                          = ()


apiLinksConf :: Api AsLinkConf
apiLinksConf = emptyApiConf
  { cd                = LinkConf Nothing None Nothing
  , newFile           = LinkConf Nothing None Nothing
  , newFolder         = LinkConf Nothing None Nothing
  , updateFile        = LinkConf Nothing None Nothing
  , search            = LinkConf (Just "#table") OuterHTML Nothing
  , editorModal       = LinkConf (Just "#index") BeforeEnd Nothing
  , changeTarget      = LinkConf (Just "#index") OuterHTML Nothing
  , upload            = LinkConf (Just "#index") OuterHTML Nothing
  , copy              = LinkConf (Just "#control-panel") OuterHTML Nothing
  , cut               = LinkConf (Just "#control-panel") OuterHTML Nothing
  , cut1              = LinkConf (Just "#control-panel") OuterHTML Nothing
  , paste             = LinkConf Nothing None Nothing
  , delete            = LinkConf Nothing None Nothing
  , cancel            = LinkConf Nothing None Nothing
  , toggleSidebar     = LinkConf Nothing None Nothing
  , sidebarUsage      = LinkConf (Just "this") OuterHTML Nothing
  , selectLayout      = LinkConf (Just "#index") OuterHTML Nothing
  , rename            = LinkConf (Just "#view") OuterHTML Nothing
  , sortTable         = LinkConf (Just "#index") OuterHTML Nothing
  , copy1             = LinkConf (Just "#control-panel") OuterHTML Nothing
  , move              = LinkConf Nothing None Nothing
  }


emptyApiConf :: Api AsLinkConf
emptyApiConf = to gdefaults


-- | A class that builds an Api record by defaulting everything to () or a
-- baseline LinkConf
class GDefaults f where
  gdefaults :: f p


instance GDefaults f => GDefaults (M1 i c f) where
  gdefaults = M1 gdefaults


instance (GDefaults a, GDefaults b) => GDefaults (a :*: b) where
  gdefaults = gdefaults :*: gdefaults


instance GDefaults (K1 i ()) where
  gdefaults = K1 ()


instance GDefaults (K1 i LinkConf) where
  gdefaults = K1 LinkConf { hxTarget = Nothing
                          , hxSwap   = None
                          , hxOn     = Nothing
                          }
