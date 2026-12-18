{-# LANGUAGE NamedFieldPuns #-}
module NoodleOS.SharedLink
  ( SharedLinkType (..)
  , SharedLinkHash (..)
  , SharedLinkPasscode (..)
  , PasscodeHash
  , hashPasscode
  , checkPasscode
  , SharedLinkPermit (..)
  , SharedLinkPermitSet (..)
  , SharedLink (..)
  , SharedLinkPool (..)
  , mkSharedLinkHash
  , createSharedLink
  , revokeSharedLink
  , lookupSharedLink
  , getSharedLink
  , getAllSharedLinks
  , consumeSharedLink
  , updateSharedLink
  , addSharedLink
  , newShareLinkPool
  , newSharedLinkPermit
  , issuePermit
  , gcSweep
  , flushSharedLinks
  ) where

import NoodleOS.Prelude
import NoodleOS.Auth.Types (AuthId, authIdFromKey, authIdKey)
import Crypto.Hash.SHA256 qualified as SHA256
import Data.ClientPath (AbsPath(..))
import Data.File (File(..), FileInfo)
import NoodleOS.Target.Types (TargetId)
import Data.UUID (UUID)
import Data.UUID.V4 qualified as UUID
import Data.Vector (Vector)
import Data.Vector qualified as V
import Servant (FromHttpApiData(..), ToHttpApiData(..))
import Crypto.BCrypt qualified as BCrypt
import Data.Aeson (FromJSON(..), ToJSON(..), object, withObject, (.:), (.:?), (.=))
import NoodleOS.Sidecar.Shapes (fileInfoFromJSON, fileInfoToJSON)
import NoodleOS.Store (Collection(..), allDocs, putDoc)
import NoodleOS.Target.Types (toText)


data SharedLinkType
  = SingleUse
  | Expiry UTCTime
  | Indefinite
  deriving (Show, Eq)


newtype SharedLinkHash = SharedLinkHash Text
  deriving (Show, Eq, Ord)


instance FromHttpApiData SharedLinkHash where
  parseUrlPiece = (SharedLinkHash <$>) . parseUrlPiece @Text


instance ToHttpApiData SharedLinkHash where
  toUrlPiece (SharedLinkHash hash) = toUrlPiece hash


newtype SharedLinkPasscode = SharedLinkPasscode Text
  deriving (Show, Eq, Ord)


-- | A bcrypt hash of a link's passcode.
newtype PasscodeHash = PasscodeHash ByteString
  deriving (Show, Eq, Ord)


-- | An uuid that proofs the client has the permission to access the shared link.
-- Once the client authenticated through the passcode, the SharedLinkPermit will be sent to the client as cookie,
-- hence subsequent requests can skip the authentication process.
newtype SharedLinkPermit = SharedLinkPermit UUID
  deriving (Show, Eq, Ord)


data SharedLinkPermitSet = SharedLinkPermitSet SharedLinkPermit (Set SharedLinkHash)
  deriving (Show, Eq, Ord)


data SharedLink = SharedLink
  { file        :: FileInfo
  , hash        :: SharedLinkHash
  , createdAt   :: UTCTime
  , linkType    :: SharedLinkType
  , accessCount :: Int
  , passcode    :: Maybe PasscodeHash
  , readonly    :: Bool
  , revoked     :: Bool
  , targetId    :: TargetId
    -- | Who made it. The link can do no more than they can: it stops working
    -- when they may no longer share its file. Nothing: made without logins,
    -- or before links had makers.
  , creator     :: Maybe AuthId
  }


data SharedLinkPool = SharedLinkPool
  { pool  :: TVar (Map SharedLinkHash SharedLink)
  , store :: Collection        -- ^ where the links are kept between runs
  , dirty :: TVar (Set SharedLinkHash)   -- ^ links whose access count isn't written yet
  }


base62Chars :: Vector Char
base62Chars = V.fromList $ ['0'..'9'] ++ ['a'..'z'] ++ ['A'..'Z']


toBase62 :: Integer -> String
toBase62 0 = "0"
toBase62 n = reverse (go n)
  where
    go 0 = []
    go x =
      let (q, r) = x `divMod` 62
       in base62Chars V.! fromIntegral r : go q


shortHash :: ByteString -> Text
shortHash input =
  let digest = SHA256.hash input
      num    = bsToInteger digest
   in txt_pack $ take 7 (toBase62 num)
  where
    bsToInteger = bs_foldl' (\acc b -> acc * 256 + fromIntegral b) 0


mkSharedLinkHash :: ByteString -> SharedLinkHash
mkSharedLinkHash input = SharedLinkHash (shortHash input)


createSharedLink :: MonadIO m => FileInfo -> TargetId -> SharedLinkType -> Bool -> Maybe SharedLinkPasscode -> m SharedLink
createSharedLink file tgtId linkType readonly mPasscode = do
  now <- liftIO time_now
  salt <- liftIO UUID.nextRandom
  passcode <- traverse hashPasscode mPasscode
  let hash = mkSharedLinkHash (coerce bs_packChars file.path <> bs_packChars (show salt))
  pure SharedLink
    { file        = file
    , hash        = hash
    , createdAt   = now
    , linkType    = linkType
    , accessCount = 0
    , passcode    = passcode
    , readonly    = readonly
    , revoked     = False
    , targetId    = tgtId
    , creator     = Nothing
    }


-- | Only a hash of a passcode is kept: the state file holds links.
hashPasscode :: MonadIO m => SharedLinkPasscode -> m PasscodeHash
hashPasscode (SharedLinkPasscode p) = liftIO do
  BCrypt.hashPasswordUsingPolicy BCrypt.slowerBcryptHashingPolicy (txt_encode p)
    >>= maybe (throwIO (userError "can't hash the passcode")) (pure . PasscodeHash)


checkPasscode :: PasscodeHash -> Text -> Bool
checkPasscode (PasscodeHash h) attempt = BCrypt.validatePassword h (txt_encode attempt)


-- The pool is in memory, and every change is written to the state file at
-- once (NoodleOS.Store): links last across restarts.

revokeSharedLink :: MonadIO m => SharedLinkHash -> SharedLinkPool -> m ()
revokeSharedLink hash pool = changed pool [hash] do
  modifyTVar' pool.pool (map_update (\link -> Just (link { revoked = True })) hash)


-- | The link, counting this access; an expired one is gone. The count is
-- written to the store by `flushSharedLinks`, now and then: a link is looked
-- up on every request for a shared file, too often to write each time.
lookupSharedLink :: MonadIO m => SharedLinkHash -> SharedLinkPool -> m (Maybe SharedLink)
lookupSharedLink hash pool = do
  now <- liftIO time_now
  atomically do
    modifyTVar' pool.dirty (set_insert hash)
    m <- readTVar pool.pool
    case map_lookup hash m of
      Just link@SharedLink { linkType, accessCount } -> do
        case linkType of
          SingleUse -> pure (Just link)
          Expiry date -> do
            if date < now
               then do
                 writeTVar pool.pool (map_delete hash m)
                 pure Nothing
               else do
                 let newLink = link { accessCount = accessCount + 1}
                 writeTVar pool.pool (map_insert hash newLink m)
                 pure (Just newLink)
          Indefinite -> do
            let newLink = link { accessCount = accessCount + 1}
            writeTVar pool.pool (map_insert hash newLink m)
            pure (Just newLink)
      Nothing -> pure Nothing


getSharedLink :: MonadIO m => SharedLinkHash -> SharedLinkPool -> m (Maybe SharedLink)
getSharedLink hash pool =
  map_lookup hash <$> atomically (readTVar pool.pool)


getAllSharedLinks :: MonadIO m => SharedLinkPool -> m [SharedLink]
getAllSharedLinks pool =
  map_elems <$> atomically (readTVar pool.pool)


consumeSharedLink :: MonadIO m => SharedLinkHash -> SharedLinkPool -> m ()
consumeSharedLink hash pool = changed pool [hash] do
  modifyTVar' pool.pool $ map_adjust (\l -> l { accessCount = l.accessCount + 1 }) hash


updateSharedLink :: MonadIO m => SharedLinkHash -> (SharedLink -> SharedLink) -> SharedLinkPool -> m ()
updateSharedLink hash f pool = changed pool [hash] do
  modifyTVar' pool.pool (map_adjust f hash)


addSharedLink :: MonadIO m => SharedLink -> SharedLinkPool -> m ()
addSharedLink link pool = changed pool [link.hash] do
  modifyTVar' pool.pool (map_insert link.hash link)


-- | The pool, with the links the store kept.
newShareLinkPool :: MonadIO m => (Text -> IO ()) -> Collection -> m SharedLinkPool
newShareLinkPool warn store = liftIO do
  links <- allDocs warn store
  tvar <- newTVarIO (map_fromList [ (l.hash, l) | (_, StoredLink l) <- links ])
  dirty <- newTVarIO mempty
  pure SharedLinkPool { pool = tvar, store, dirty }


-- | Write the links looked up since the last time (their access counts; an
-- expired one's removal).
flushSharedLinks :: MonadIO m => SharedLinkPool -> m ()
flushSharedLinks pool = do
  hashes <- atomically (readTVar pool.dirty <* writeTVar pool.dirty mempty)
  changed pool (set_toList hashes) (pure ())


-- | Revoked and expired links go.
gcSweep :: MonadIO m => SharedLinkPool -> m ()
gcSweep pool = do
  now <- liftIO time_now
  let keep link = not link.revoked && case link.linkType of
        SingleUse   -> True
        Indefinite  -> True
        Expiry date -> date > now
  gone <- atomically do
    m <- readTVar pool.pool
    let (kept, dropped) = map_partition keep m
    writeTVar pool.pool kept
    pure (map_keys dropped)
  liftIO $ for_ gone \(SharedLinkHash h) -> pool.store.delete h


-- | Run a change, then write the links it touched as they are now (or
-- delete them from the store, if they're gone).
changed :: MonadIO m => SharedLinkPool -> [SharedLinkHash] -> STM a -> m a
changed pool hashes stm = liftIO do
  (r, now) <- atomically do
    r <- stm
    m <- readTVar pool.pool
    pure (r, [ (h, map_lookup h m) | h <- hashes ])
  for_ now \(SharedLinkHash h, mLink) -> case mLink of
    Just l  -> putDoc pool.store h (StoredLink l)
    Nothing -> pool.store.delete h
  pure r


newtype StoredLink = StoredLink SharedLink

instance ToJSON StoredLink where
  toJSON (StoredLink l) = object
    [ "file"        .= fileInfoToJSON l.file
    , "hash"        .= coerce @_ @Text l.hash
    , "createdAt"   .= l.createdAt
    , "type"        .= case l.linkType of { SingleUse -> "single" :: Text; Expiry _ -> "expiry"; Indefinite -> "indefinite" }
    , "expires"     .= case l.linkType of { Expiry t -> Just t; _ -> Nothing }
    , "accessCount" .= l.accessCount
    , "passcode"    .= fmap (\(PasscodeHash h) -> txt_decode h) l.passcode
    , "readonly"    .= l.readonly
    , "revoked"     .= l.revoked
    , "target"      .= toText l.targetId
    , "creator"     .= fmap authIdKey l.creator
    ]

instance FromJSON StoredLink where
  parseJSON = withObject "shared link" \o -> do
    file        <- o .: "file" >>= either (fail . txt_unpack) pure . fileInfoFromJSON
    hash        <- SharedLinkHash <$> o .: "hash"
    createdAt   <- o .: "createdAt"
    kind        <- o .: "type"
    linkType    <- case kind :: Text of
      "single"     -> pure SingleUse
      "indefinite" -> pure Indefinite
      "expiry"     -> Expiry <$> o .: "expires"
      other        -> fail ("unknown link type " <> txt_unpack other)
    accessCount <- o .: "accessCount"
    passcode    <- fmap (PasscodeHash . txt_encode) <$> o .:? "passcode"
    readonly    <- o .: "readonly"
    revoked     <- o .: "revoked"
    targetId    <- o .: "target" >>= either (fail . txt_unpack) pure . parseUrlPiece
    creator     <- (>>= authIdFromKey) <$> o .:? "creator"
    pure (StoredLink SharedLink { file, hash, createdAt, linkType, accessCount, passcode, readonly, revoked, targetId, creator })


newSharedLinkPermit :: MonadIO m => m SharedLinkPermit
newSharedLinkPermit = do
  uuid <- liftIO UUID.nextRandom
  pure (SharedLinkPermit uuid)


-- | Returns a SetCookie value for `sharedlink_permit`.
-- If the session already has a permit, we reuse the same UUID and add the hash.
-- Otherwise we create a fresh permit UUID.
issuePermit :: MonadIO m => Maybe SharedLinkPermitSet -> SharedLinkHash -> m (SharedLinkPermit, SharedLinkPermitSet)
issuePermit mExisting hash = do
  permit <- case mExisting of
    Just (SharedLinkPermitSet p _) -> pure p
    Nothing                        -> newSharedLinkPermit
  let hashes = case mExisting of
        Just (SharedLinkPermitSet _ hs) -> hs
        Nothing                         -> mempty
      newSet = SharedLinkPermitSet permit (set_insert hash hashes)
  pure (permit, newSet)
