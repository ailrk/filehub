{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# OPTIONS_GHC -Wno-orphans #-}
-- |
-- Maintainer  :  jimmy@ailrk.com
-- Copyright   :  (c) 2025-present Jinyang yao
--
-- Where you put your types when you don't know where they belongs to.
module NoodleOS.Types
  ( LoginForm(..)
  , SetupForm(..)
  , Session(..)
  , TargetSessionData(..)
  , SessionId(..)
  , Env(..)
  , Resolution(..)
  , Display(..)
  , ClientPath(..)
  , RawClientPath(..)
  , SortFileBy(..)
  , SearchWord(..)
  , NewFile(..)
  , NewFolder(..)
  , UpdatedFile(..)
  , MoveFile(..)
  , RenameFile(..)
  , Theme(..)
  , NoodleOSEvent(..)
  , UIComponent(..)
  , Manifest
  , Css
  , JavaScript
  , SharedLinkAuth(..)
  , ShareRequest(..)
  , ShareLinkType(..)
  , SharedLinkUpdate(..)
  -- Settings forms
  , PluginsTextForm(..)
  , JsPluginForm(..)
  , AddTargetForm(..)
  , AppearanceForm(..)
  )
  where

import NoodleOS.Prelude
import Data.Aeson (ToJSON (..), (.=), Value, Key)
import Data.Aeson qualified as Aeson
import Data.ClientPath (ClientPath(..), RawClientPath(..))
import Data.Text.Lazy qualified as TL
import Data.Text.Lazy.Encoding qualified as TL
import NoodleOS.Display (Display(..), Resolution(..))
import NoodleOS.Env (Env(..))
import NoodleOS.Session.Types (SessionId(..), Session(..), TargetSessionData(..))
import NoodleOS.Sort (SortFileBy(..))
import NoodleOS.Theme (Theme(..))
import NoodleOS.SharedLink (SharedLinkHash)
import GHC.IsList (fromList)
import Network.URI (URI)
import Network.URI qualified as URI
import Servant ( ToHttpApiData(..), FromHttpApiData(..), Accept (..), MimeRender )
import Servant.API (MimeRender(..))
import Web.FormUrlEncoded (FromForm (..), parseUnique, parseMaybe, ToForm (..), parseAll, toListStable)
import Lucid.Htmx (IsHtmxCustomEvent (..), asCamelCase)
import Data.Aeson.Key qualified as Aeson.Key


-- | Simple Auth login form
-- | Making the first admin, on the setup page (NoodleOS.Users).
data SetupForm = SetupForm
  { secret   :: Text
  , name     :: Text
  , password :: Maybe Text
  , email    :: Maybe Text
  }

instance FromForm SetupForm where
  fromForm f = SetupForm
    <$> parseUnique "secret" f
    <*> parseUnique "name" f
    <*> (filled <$> parseMaybe "password" f)
    <*> (filled <$> parseMaybe "email" f)
    where filled = (>>= \t -> if txt_null (txt_strip t) then Nothing else Just t)


data LoginForm = LoginForm
  { username :: Text
  , password :: Text
  } deriving (Show)


instance FromForm LoginForm where
  fromForm f = LoginForm
    <$> parseUnique "username" f
    <*> parseUnique "password" f


instance ToForm LoginForm where
  toForm (LoginForm username password) =
      fromList
        [ ("username", toQueryParam username)
        , ("password", toQueryParam password)
        ]


newtype SearchWord = SearchWord Text deriving (Show, Eq, Generic)
instance FromForm SearchWord where fromForm f = SearchWord <$> parseUnique "search" f


newtype NewFile = NewFile Text deriving (Show, Eq, Generic)
instance FromForm NewFile where fromForm f = NewFile <$> parseUnique "new-file" f


newtype NewFolder = NewFolder Text deriving (Show, Eq, Generic)
instance FromForm NewFolder where fromForm f = NewFolder <$> parseUnique "new-folder" f


data MoveFile = MoveFile [ClientPath] ClientPath deriving (Show, Eq)
instance FromForm MoveFile where fromForm f = MoveFile <$> parseAll "src" f <*> parseUnique "tgt" f


data RenameFile = RenameFile ClientPath String deriving (Show, Eq)
instance FromForm RenameFile where fromForm f = RenameFile <$> parseUnique "old" f <*> parseUnique "new" f


data UpdatedFile = UpdatedFile
  { clientPath :: ClientPath
  , content    :: Text
  }
  deriving (Show, Eq, Generic)
instance FromForm UpdatedFile where
  fromForm f = do
    path    <- parseUnique "path" f
    content <- parseUnique "content" f
    pure (UpdatedFile path content)



data UIComponent
  = UIComponentView
  | UIComponentSideBar
  | UIComponentContronPanel
  | UIComponentIndex
  deriving (Show)


instance ToJSON UIComponent where
  toJSON = toJSON . show


instance ToHttpApiData UIComponent where
  toUrlPiece v = (TL.toStrict $ TL.decodeUtf8 $ Aeson.encode $ v)


instance FromHttpApiData UIComponent where
  parseUrlPiece "UIComponentView"         = pure UIComponentView
  parseUrlPiece "UIComponentSideBar"      = pure UIComponentSideBar
  parseUrlPiece "UIComponentContronPanel" = pure UIComponentContronPanel
  parseUrlPiece "UIComponentIndex"        = pure UIComponentIndex
  parseUrlPiece _                         = Left "unknown ui component"


-- | noodleOS events that delivers to the frontend via HX-Trigger. By default these events are
-- just ignored in the frontend. To handle an event, add a corresponding event handler in `ui.ts`
-- When adding a new event, as long as you don't plan to handle the event yet, you don't need to
-- touch the frontend code.
data NoodleOSEvent
  = TargetChanged
  | TableSorted
  | DirChanged
  | LayoutChanged
  | SidebarToggled
  | FileMoved
  | FileRenamed
  | Canceled -- Action canceled
  deriving (Show)


instance IsHtmxCustomEvent NoodleOSEvent where
  htmxCustomEventToText e = txt_pack (show e)


-- | HTMX event name conventions uses camel case. noodleOS custom events starts
-- with prefix `noodleos:`
customEventNameAsKey :: NoodleOSEvent -> Key
customEventNameAsKey evt = "noodleos:" <> (Aeson.Key.fromText . asCamelCase . htmxCustomEventToText) evt


instance ToJSON NoodleOSEvent where
  toJSON e = Aeson.object [ customEventNameAsKey e .= Aeson.object [] ]


instance ToHttpApiData NoodleOSEvent where
  toUrlPiece v = (TL.toStrict $ TL.decodeUtf8 $ Aeson.encode $ v)


-- | A stylesheet (the themes).
data Css

instance Accept Css where
  contentType _ = "text/css; charset=utf-8"

instance MimeRender Css ByteString where
  mimeRender _ = lBS_fromStrict


-- | A script (the one that sets the theme before the page paints).
data JavaScript

instance Accept JavaScript where
  contentType _ = "text/javascript; charset=utf-8"

instance MimeRender JavaScript Text where
  mimeRender _ = lBS_fromStrict . txt_encode


data Manifest


instance Accept Manifest where
  contentType _ = "application/manifest+json"


instance MimeRender Manifest Value where
  mimeRender _ = Aeson.encode


-- | Form body for /s/auth POST — submit passcode for a shared link
data SharedLinkAuth = SharedLinkAuth
  { hash     :: Text
  , passcode :: Text
  }
  deriving (Show, Eq, Generic)

instance FromForm SharedLinkAuth where
  fromForm f = SharedLinkAuth
    <$> parseUnique "hash"     f
    <*> parseUnique "passcode" f


-- | The expiry type chosen when creating a shared link
data ShareLinkType
  = ShareSingleUse
  | ShareExpiry   -- ^ expiry time provided separately
  | ShareIndefinite
  deriving (Show, Eq, Generic)

instance FromForm ShareLinkType where
  fromForm f = do
    t <- parseUnique @Text "linkType" f
    case t of
      "singleuse"  -> pure ShareSingleUse
      "expiry"     -> pure ShareExpiry
      "indefinite" -> pure ShareIndefinite
      _            -> Left "unknown linkType"


-- | Form body for POST /share — create a new shared link
data ShareRequest = ShareRequest
  { file         :: ClientPath
  , linkType     :: ShareLinkType
  , expiryHours  :: Maybe Int   -- used when linkType == ShareExpiry
  , passcode     :: Maybe Text
  , readonly     :: Bool
  }
  deriving (Show, Eq, Generic)

instance FromForm ShareRequest where
  fromForm f = do
    file        <- parseUnique "file"     f
    linkType    <- fromForm f
    passTexts   <- parseAll @Text "passcode" f
    readonlyTxs <- parseAll @Text "readonly" f
    expiryTxs   <- parseAll @Text "expiryHours" f
    let passcode    = case passTexts of { t:_ | not (txt_null t) -> Just t; _ -> Nothing }
        readonly    = case readonlyTxs of { "true":_ -> True; _ -> False }
        expiryHours = case expiryTxs of { t:_ -> either (const Nothing) Just (parseUrlPiece @Int t); _ -> Nothing }
    pure ShareRequest { file, linkType, expiryHours, passcode, readonly }


-- | Form body for POST /share/links/update — edit an existing shared link
data SharedLinkUpdate = SharedLinkUpdate
  { hash        :: SharedLinkHash
  , linkType    :: ShareLinkType
  , expiryHours :: Maybe Int
  , passcode    :: Maybe Text
  , readonly    :: Bool
  }
  deriving (Show, Eq, Generic)

instance FromForm SharedLinkUpdate where
  fromForm f = do
    hash        <- parseUnique "hash"        f
    linkType    <- fromForm f
    passTexts   <- parseAll  @Text "passcode" f
    readonlyTxs <- parseAll  @Text "readonly" f
    expiryTxs   <- parseAll  @Text "expiryHours" f
    let passcode    = case passTexts of { t:_ | not (txt_null t) -> Just t; _ -> Nothing }
        readonly    = case readonlyTxs of { "true":_ -> True; _ -> False }
        expiryHours = case expiryTxs of { t:_ -> either (const Nothing) Just (parseUrlPiece @Int t); _ -> Nothing }
    pure SharedLinkUpdate { hash, linkType, expiryHours, passcode, readonly }


------------------------------------
-- Settings forms
------------------------------------


newtype PluginsTextForm = PluginsTextForm { pluginsToml :: Text }

instance FromForm PluginsTextForm where
  fromForm f = PluginsTextForm <$> parseUnique "pluginsToml" f


-- | A JavaScript plugin added or edited in Settings.
data JsPluginForm = JsPluginForm { jsName :: Text, jsSource :: Text }

instance FromForm JsPluginForm where
  fromForm f = JsPluginForm <$> parseUnique "name" f <*> parseUnique "source" f


-- | A target added in Settings: its backend (NoodleOS.Backend) and the
-- settings filled in (its Backend.fields; blank ones left out).
data AddTargetForm = AddTargetForm
  { targetType     :: Text
  , targetSettings :: [(Text, Text)]
  }

instance FromForm AddTargetForm where
  fromForm f = AddTargetForm
    <$> parseUnique "type" f
    <*> pure [ (k, v) | (k, v) <- toListStable f, k /= "type", not (txt_null (txt_strip v)) ]


data AppearanceForm = AppearanceForm
  { appTheme  :: Maybe Text
  , appLocale :: Maybe Text
  }

instance FromForm AppearanceForm where
  fromForm f = AppearanceForm
    <$> (listToMaybe <$> parseAll @Text "theme"  f)
    <*> (listToMaybe <$> parseAll @Text "locale" f)
    where listToMaybe []    = Nothing
          listToMaybe (x:_) = if txt_null x then Nothing else Just x


instance ToHttpApiData URI where
  toUrlPiece uri = txt_pack (URI.uriToString id uri "")
