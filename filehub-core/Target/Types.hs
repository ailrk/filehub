{- HLINT ignore "Avoid restricted function" -}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TypeFamilies #-}
module Target.Types
  ( AnyTarget(..)
  , TargetHandler(..)
  , TargetId(..)
  , HasTargetId(..)
  , IsTarget(..)
  , Home
  , newHomeTarget
  , DummyTarget
  , newDummyTarget
  , targetHandler
  , runTargetHandler
  , handleTarget
  , execTarget
  , targetIdBuilder
  , toText
  )
  where

import Filehub.Prelude
import Control.Applicative (asum)
import Data.ByteString.Builder (Builder)
import Data.ByteString.Builder qualified as BB
import Data.Hashable (Hashable)
import Data.Typeable (Typeable, cast)
import Data.UUID (UUID)
import Data.UUID qualified as UUID
import Data.UUID.V4 qualified as UUID.V4
import Data.UUID.V5 qualified as UUID.V5
import Network.URI.Encode qualified as URI.Encode
import Prelude hiding (readFile, writeFile)
import Servant (ToHttpApiData (..), FromHttpApiData (..))
import System.IO.Unsafe (unsafePerformIO)
import Text.Debug (Debug(..))
import Data.Aeson (FromJSON, ToJSON)


newtype TargetId = TargetId UUID
  deriving (Show, Eq, Ord, Generic)
  deriving newtype (Hashable, FromJSON, ToJSON, Debug)


instance ToHttpApiData TargetId where
  toUrlPiece (TargetId p) = toUrlPiece p


instance FromHttpApiData TargetId where
  parseUrlPiece p = TargetId <$> parseUrlPiece (URI.Encode.decodeText p)


targetIdBuilder :: TargetId -> Builder
targetIdBuilder (TargetId targetId) =  BB.byteString . UUID.toASCIIBytes $ targetId


toText :: TargetId -> Text
toText (TargetId uuid) = UUID.toText uuid


class HasTargetId t where
  getTargetId :: t -> TargetId


class HasTargetId (Target t) => IsTarget t where
  data family Target t
  data family Config t


instance HasTargetId TargetId where
  getTargetId = id


-- | Existential wrapper of `Target a`.
data AnyTarget where
  AnyTarget :: (Typeable a, IsTarget a, Debug (Target a)) => Target a -> AnyTarget


instance HasTargetId AnyTarget where
  getTargetId (AnyTarget target) = getTargetId target


instance Debug AnyTarget where
  debug (AnyTarget backend) = debug backend


instance Eq AnyTarget where
  AnyTarget t1 == AnyTarget t2 = getTargetId t1 == getTargetId t2


data TargetHandler r = forall a. (Typeable a) => TargetHandler (Target a -> r)


targetHandler :: forall a r. (Typeable a) => (Target a -> r) -> TargetHandler r
targetHandler = TargetHandler


execTargetHandler :: Monad m => AnyTarget -> TargetHandler (m ()) -> m ()
execTargetHandler (AnyTarget t) (TargetHandler f) = case cast t of
                                                      Just t' -> f t'
                                                      Nothing -> pure ()


execTarget :: Monad m => AnyTarget -> [TargetHandler (m ())] -> m ()
execTarget target handlers = for_ handlers \h -> do
  execTargetHandler target h


runTargetHandler :: AnyTarget -> TargetHandler r -> Maybe r
runTargetHandler (AnyTarget t) (TargetHandler f) = fmap f (cast t)


handleTarget :: AnyTarget -> [TargetHandler r] -> Maybe r
handleTarget target handlers = asum (map (runTargetHandler target) handlers)


data Home


instance Debug (Target Home) where
  debug (HomeTarget tid) = mconcat [ "[<HomeTarget>, ", show tid, "]" ]


instance HasTargetId (Target Home) where
  getTargetId (HomeTarget tid) = tid


instance IsTarget Home where
  data instance Target Home = HomeTarget TargetId
  data instance Config Home = HomeConfig


homeTargetId :: TargetId
homeTargetId = TargetId $ UUID.V5.generateNamed UUID.V5.namespaceDNS (bs_unpack $ txt_encode (txt_pack "filehub.target.home"))


newHomeTarget :: Target Home
newHomeTarget = HomeTarget homeTargetId


data DummyTarget


instance Debug (Target DummyTarget) where
  debug (DummyTarget targetId) =
    mconcat [ "[<DummyTarget>, ", show targetId, "]" ]


instance HasTargetId (Target DummyTarget) where
  getTargetId (DummyTarget targetId) = targetId


instance IsTarget DummyTarget where
  data instance Target DummyTarget = DummyTarget TargetId
  data instance Config DummyTarget = DummyConfig


newDummyTarget :: Target DummyTarget
newDummyTarget = do
  let targetId = unsafePerformIO $ TargetId <$> UUID.V4.nextRandom
  DummyTarget targetId
