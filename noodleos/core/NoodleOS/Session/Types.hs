{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
module NoodleOS.Session.Types
  ( SessionId(..)
  , sessionKey
  , Session(..)
  , Selected(..)
  , Storage(..)
  , TargetSessionData(..)
  , Pool(..)
  , TargetView(..)
  , ControlPanelState(..)
  , CopyState(..)
  , Layout(..)
  )
  where

import NoodleOS.Access.Types (Access)
import Data.Aeson (Value)
import NoodleOS.Store (Collection)
import Crypto.Hash.SHA256 qualified as SHA256
import Text.Printf (printf)
import Data.UUID qualified as UUID
import NoodleOS.Prelude
import Data.ClientPath (AbsPath, ClientPath)
import Data.File (FileInfo)
import Data.Hashable (Hashable)
import Data.List (union)
import Data.UUID (UUID)
import NoodleOS.Auth.Types (AuthId, SomeOIDCFlow)
import NoodleOS.Display (DeviceType, Resolution)
import NoodleOS.Locale (Locale)
import NoodleOS.Notification.Types (TaskId)
import NoodleOS.SharedLink (SharedLinkPermitSet)
import NoodleOS.Sort (SortFileBy)
import NoodleOS.Storage (Storage(..))
import NoodleOS.Theme (Theme)
import Servant (ToHttpApiData(..), FromHttpApiData(..))
import Target.Types (AnyTarget, TargetId)
import Text.Debug (Debug(..))
import NoodleOS.Notification.Notifier (Notifier)
import Web.FormUrlEncoded (FromForm(..), parseAll)


newtype SessionId = SessionId UUID
  deriving (Show, Eq, Ord)
  deriving newtype (Hashable)


-- | How the state file knows a session: a hash of its id. The id is the
-- cookie, a secret; the file never holds it.
sessionKey :: SessionId -> Text
sessionKey (SessionId uuid) = txt_pack (concatMap (printf "%02x") (bs_unpack (SHA256.hash (UUID.toASCIIBytes uuid))))


data Session = Session
  { sessionId         :: SessionId
  , authId            :: Maybe AuthId
  , sharedLinkPermit  :: Maybe SharedLinkPermitSet
  , resolution        :: Maybe Resolution
  , deviceType        :: DeviceType
  , expireDate        :: UTCTime
  , targets           :: Map TargetId TargetSessionData
  , copyState         :: CopyState
  , sidebarCollapsed  :: Bool
  , layout            :: Layout
  , theme             :: Theme
  , locale            :: Locale
  , oidcFlow          :: Maybe SomeOIDCFlow
  , notifications     :: Notifier
  , pendingTasks      :: TVar (Set TaskId)
    -- For the profile's list of a user's sessions; in memory only, like the rest.
  , userAgent         :: Maybe Text     -- ^ the browser's User-Agent
  , clientAddress     :: Maybe Text     -- ^ where its requests come from
  , lastSeen          :: UTCTime        -- ^ its latest request
  }
  deriving (Generic)


instance Eq Session where
  a == b = a.sessionId == b.sessionId


------------------------------
-- Session Pool

data Pool = Pool
  { pool    :: TVar (Map SessionId Session)
  , written :: TVar (Map SessionId Value)   -- ^ each session as last written to the store
  , store   :: Collection                   -- ^ where sessions are kept between runs
  }


------------------------------
-- UI State

data Selected
  = Selected ClientPath [ClientPath] -- non empty list
  | NoSelection
  deriving (Show, Eq, Generic, Debug)


instance FromForm Selected where
  fromForm f = do
    selected <- parseAll "selected" f
    case selected of
      []   -> pure NoSelection
      x:xs -> pure $ Selected x xs


instance Semigroup Selected where
  NoSelection   <> b             = b
  a             <> NoSelection   = a
  Selected x xs <> Selected y ys =
    case (x : xs) `union` (y : ys) of
      z : zs -> Selected z zs
      []     -> NoSelection


instance Monoid Selected where
  mempty = NoSelection


data CopyState
  = Paste [(AnyTarget, [FileInfo])]
  | Cut   [(AnyTarget, [FileInfo])]
  | NoCopyPaste
  deriving (Generic, Debug)


-- | The table layout of a session
data Layout
  = ThumbnailLayout
  | ListLayout
  deriving (Show, Eq)


instance ToHttpApiData Layout where
  toUrlPiece ThumbnailLayout = "ThumbnailLayout"
  toUrlPiece ListLayout      = "ListLayout"


instance FromHttpApiData Layout where
  parseUrlPiece "ThumbnailLayout" = pure ThumbnailLayout
  parseUrlPiece "ListLayout"      = pure ListLayout
  parseUrlPiece _                 = Left "Unknown layout"


-- | The state of the control panel.
data ControlPanelState
  = ControlPanelDefault
  | ControlPanelSelecting
  | ControlPanelCopied
  deriving (Show, Eq)


------------------------------
-- Target View

data TargetView = TargetView
  { target      :: AnyTarget
  , sessionData :: TargetSessionData
  }
  deriving (Generic)


data TargetSessionData = TargetSessionData
  { currentDir   :: TVar AbsPath
  , sortedFileBy :: TVar SortFileBy
  , selected     :: TVar Selected
    -- | What the session's user may do in the target. Filled in when a view
    -- of the target is made (Session.getTarget); kept as "nothing" in between,
    -- so a view made any other way is refused everything.
  , access       :: Access
  }
  deriving (Generic)
