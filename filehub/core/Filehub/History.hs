{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- |
-- Maintainer  :  jimmy@ailrk.com
-- Copyright   :  (c) 2025-present Jinyang yao
--
-- Global in-memory operation history (capped at 500 entries).
module Filehub.History
  ( History(..)
  , HasHistory(..)
  , HistoryEntry(..)
  , Operation(..)
  , newHistory
  , addEntry
  , withHistory
  , recordHistory
  , getHistory
  , lookupEntry
  , nextId
  , clientName
  , clientFullPath
  , describeOperation
  ) where

import Filehub.Prelude
import Control.Monad.Reader (MonadReader, asks)
import Data.ClientPath (ClientPath(..))
import Data.Foldable (toList)
import Data.Sequence qualified as Seq
import Filehub.Error (FilehubError)
import Filehub.Session.Types (SessionId, sessionKey)
import Filehub.Store (Log(..))
import Data.Aeson (FromJSON(..), ToJSON(..), object, withObject, (.:), (.:?), (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson.Types
import Filehub.SharedLink (SharedLinkHash(..))
import Network.URI.Encode qualified as URI.Encode
import System.FilePath (takeFileName)
import Target.Types (TargetId, toText)
import Servant (parseUrlPiece)


maxHistory :: Int
maxHistory = 500


data Operation
  = OpRename    TargetId ClientPath ClientPath
  | OpNewFile   TargetId ClientPath
  | OpNewFolder TargetId ClientPath
  | OpMove      TargetId [ClientPath] ClientPath
  | OpDelete    TargetId [ClientPath]
  | OpUpload    TargetId ClientPath
  | OpCopy      TargetId Int
  | OpPaste     TargetId ClientPath [Text]
  | OpShare     TargetId ClientPath SharedLinkHash
  | OpRevokeLink TargetId SharedLinkHash
  deriving (Show, Eq)


data HistoryEntry = HistoryEntry
  { entryId   :: Int
  , timestamp :: UTCTime
  , session   :: Text          -- ^ the session's key (Session.Types.sessionKey): which browser, without the secret
  , user      :: Maybe Text    -- ^ who was logged in (an AuthId's key); Nothing without logins, or before users were kept
  , operation :: Operation
  , succeeded :: Bool
  } deriving (Show)


-- | The latest operations: the last `maxHistory` in memory, for the history
-- window; in the state file, the last `keptHistory`, as an audit trail.
data History = History
  { entries :: TVar (Seq HistoryEntry)
  , counter :: TVar Int
  , log     :: Log
  }


keptHistory :: Int
keptHistory = 10000


class HasHistory env where
  getHistoryHandle :: env -> History
  -- | Who a session is logged in as, to put in its entries.
  historyUser      :: env -> SessionId -> IO (Maybe Text)


-- | The history, with the latest entries the state file kept.
newHistory :: Log -> IO History
newHistory entriesLog = do
  stored <- mapMaybe (\v -> case Aeson.fromJSON v of { Aeson.Success (StoredEntry e) -> Just e; _ -> Nothing }) <$> entriesLog.recent maxHistory
  History <$> newTVarIO (Seq.fromList stored)
          <*> newTVarIO (maybe 0 ((+ 1) . (.entryId)) (lastMaybe stored))
          <*> pure entriesLog
  where lastMaybe xs = if null xs then Nothing else Just (last xs)


addEntry :: History -> HistoryEntry -> IO ()
addEntry h entry = do
  atomically $ modifyTVar' h.entries \s ->
    let s' = if Seq.length s >= maxHistory then Seq.drop 1 s else s
     in s' Seq.|> entry
  h.log.append entry.timestamp (Aeson.toJSON (StoredEntry entry))
  -- Now and then, not every time: trimming scans the log.
  when (entry.entryId `mod` 100 == 0) (h.log.trim keptHistory)


getHistory :: History -> IO [HistoryEntry]
getHistory h = reverse . toList <$> atomically (readTVar h.entries)


lookupEntry :: History -> Int -> IO (Maybe HistoryEntry)
lookupEntry h eid = do
  es <- atomically (readTVar h.entries)
  pure $ find (\e -> e.entryId == eid) (toList es)


nextId :: History -> IO Int
nextId h = atomically do
  n <- readTVar h.counter
  modifyTVar' h.counter (+ 1)
  pure n


recordHistory
  :: (MonadReader env m, HasHistory env, MonadIO m)
  => SessionId -> Operation -> Bool -> m ()
recordHistory sessionId op succeeded = do
  h    <- asks getHistoryHandle
  now  <- liftIO time_now
  eid  <- liftIO (nextId h)
  user <- asks historyUser >>= \f -> liftIO (f sessionId)
  let entry = HistoryEntry { entryId = eid, timestamp = now, session = sessionKey sessionId, user
                           , operation = op, succeeded }
  liftIO $ addEntry h entry


withHistory
  :: (MonadReader env m, HasHistory env, MonadUnliftIO m)
  => SessionId -> Operation -> m a -> m a
withHistory sessionId op action = do
  result <- try action
  case result of
    Left  (e :: FilehubError) -> recordHistory sessionId op False >> throwIO e
    Right a                   -> recordHistory sessionId op True  >> pure a


describeOperation :: Operation -> Text
describeOperation = \case
  OpRename    _ from to -> txt_pack $ clientName from <> " → " <> clientName to
  OpNewFile   _ p       -> txt_pack $ clientName p
  OpNewFolder _ p       -> txt_pack $ clientName p
  OpMove      _ srcs _  -> txt_pack $ show (length srcs) <> " item(s)"
  OpDelete    _ ps      -> txt_pack $ show (length ps) <> " item(s)"
  OpUpload    _ p       -> txt_pack $ clientName p
  OpCopy      _ n       -> txt_pack $ show n <> " item(s)"
  OpPaste     _ _ fs    -> txt_pack $ show (length fs) <> " item(s)"
  OpShare     _ p _     -> txt_pack $ clientName p
  OpRevokeLink _ _      -> ""


decodeCP :: ClientPath -> String
decodeCP (ClientPath p) = URI.Encode.decode p

clientName :: ClientPath -> String
clientName = takeFileName . decodeCP

clientFullPath :: ClientPath -> String
clientFullPath = decodeCP


-- In the state file: an entry as JSON, its operation by name.
newtype StoredEntry = StoredEntry HistoryEntry

instance ToJSON StoredEntry where
  toJSON (StoredEntry e) = object
    [ "id" .= e.entryId, "time" .= e.timestamp, "session" .= e.session, "user" .= e.user, "ok" .= e.succeeded
    , "op" .= opName, "target" .= toText target, "args" .= args ]
    where
      p (ClientPath c) = Aeson.toJSON c
      (opName, target, args) = case e.operation of
        OpRename t a b       -> ("rename" :: Text, t, [p a, p b])
        OpNewFile t a        -> ("newFile", t, [p a])
        OpNewFolder t a      -> ("newFolder", t, [p a])
        OpMove t as b        -> ("move", t, [Aeson.toJSON (map (.unClientPath) as), p b])
        OpDelete t as        -> ("delete", t, [Aeson.toJSON (map (.unClientPath) as)])
        OpUpload t a         -> ("upload", t, [p a])
        OpCopy t n           -> ("copy", t, [Aeson.toJSON n])
        OpPaste t a ns       -> ("paste", t, [p a, Aeson.toJSON ns])
        OpShare t a (SharedLinkHash h) -> ("share", t, [p a, Aeson.toJSON h])
        OpRevokeLink t (SharedLinkHash h) -> ("revokeLink", t, [Aeson.toJSON h])

instance FromJSON StoredEntry where
  parseJSON = withObject "history entry" \o -> do
    entryId   <- o .: "id"
    timestamp <- o .: "time"
    session   <- o .: "session"
    user      <- o .:? "user"
    succeeded <- o .: "ok"
    name      <- o .: "op"
    t         <- o .: "target" >>= either (fail . txt_unpack) pure . parseUrlPiece
    args      <- o .: "args" :: Aeson.Types.Parser [Aeson.Value]
    let arg :: FromJSON a => Int -> Aeson.Types.Parser a
        arg n = maybe (fail "missing argument") parseJSON (listToMaybe (drop n args))
        cp n = ClientPath <$> arg n
        cps n = map ClientPath <$> arg n
    operation <- case name :: Text of
      "rename"     -> OpRename t <$> cp 0 <*> cp 1
      "newFile"    -> OpNewFile t <$> cp 0
      "newFolder"  -> OpNewFolder t <$> cp 0
      "move"       -> OpMove t <$> cps 0 <*> cp 1
      "delete"     -> OpDelete t <$> cps 0
      "upload"     -> OpUpload t <$> cp 0
      "copy"       -> OpCopy t <$> arg 0
      "paste"      -> OpPaste t <$> cp 0 <*> arg 1
      "share"      -> OpShare t <$> cp 0 <*> (SharedLinkHash <$> arg 1)
      "revokeLink" -> OpRevokeLink t . SharedLinkHash <$> arg 0
      other        -> fail ("unknown operation " <> txt_unpack other)
    pure (StoredEntry HistoryEntry { entryId, timestamp, session, user, operation, succeeded })
