-- | S3 buckets for noodleOS, as a backend plugin: a target is a bucket
-- (NoodleOS.S3.Bucket says how it's talked to).
--
-- A folder's listing is kept for a few seconds, and forgotten when noodleOS
-- changes the folder.
--
-- What others do to the bucket is known where the bucket tells: a target
-- with an `events_queue` has the queue read for as long as it's open
-- (NoodleOS.S3.Events), noodleOS is nudged whenever something arrives, and
-- `changes/since` hands on the folders it was about. A bucket with no queue
-- can't be asked (`changes/since` is unsupported there), and noodleOS walks
-- it instead.
module NoodleOS.S3.Plugin
  ( Env(..)
  , newEnv
  , plugin
  ) where

import Amazonka qualified as AWS
import Control.Concurrent (ThreadId, forkIO, killThread, threadDelay)
import Control.Concurrent.Async (forConcurrently_)
import Control.Concurrent.STM
import Control.Exception (SomeException, finally, try)
import Control.Monad (forM_, forever, unless, when)
import Data.Aeson (FromJSON, Value(..), object, withObject, (.:), (.:?), (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.Types (Parser, parseEither)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Clock (NominalDiffTime, UTCTime, addUTCTime, getCurrentTime)
import NoodleOS.S3.Bucket
import NoodleOS.S3.Events qualified as Events
import NoodleOS.Sidecar.Plugin (Call(..), Host(..), Plugin(..), failWith)
import NoodleOS.Sidecar.Protocol (protocolVersion)
import System.IO (hPutStrLn, stderr)
import Text.Read (readMaybe)


data Env = Env
  { discover :: IO AWS.Env        -- ^ credentials, and where S3 is (tests have their own)
  , cacheFor :: NominalDiffTime
  , targets  :: TVar (Map Text Target)
  }

data Target = Target
  { bucket   :: Bucket
  , listings :: TVar (Map Text (UTCTime, [Entry]))   -- ^ by folder, for `cacheFor`
  , size     :: TVar (Maybe (UTCTime, Integer))      -- ^ the bytes in the bucket, for a minute
    -- | What the events queue said, not yet handed on: the folders it was
    -- about, and what to give the queue back once they are.
  , told     :: TVar (Set Text, [Text])
  , queue    :: Maybe (Text, AWS.Env, ThreadId)      -- ^ the events queue, and who's reading it
  }


newEnv :: IO Env
newEnv = do
  targets <- newTVarIO Map.empty
  pure Env { discover = discoverEnv, cacheFor = 10, targets }


manifest :: Value
manifest = object
  [ "protocol" .= protocolVersion
  , "label"    .= ("S3 bucket" :: Text)
  , "icon"     .= ("bxs-cloud" :: Text)
  , "fields"   .=
      [ field "bucket"       "Bucket"       "bucket-name" True
      , field "events_queue" "Events queue" "an SQS queue's URL the bucket's events go to (optional)" False
      ]
  -- Listings are flat with folders implied by keys: no empty folders, no links.
  , "supports" .= object [ "folders" .= False, "symlinks" .= False, "usage" .= True, "zip" .= False, "concurrent" .= True, "changes" .= True ]
  ]
  where
    field :: Text -> Text -> Text -> Bool -> Value
    field key label placeholder required = object [ "key" .= key, "label" .= label, "placeholder" .= placeholder, "required" .= required ]


plugin :: Env -> Host -> Plugin
plugin env host = Plugin { manifest, concurrency = 16, handle = handle env host }


handle :: Env -> Host -> Call -> IO Value
handle env host c = case c.method of
  "target/open"  -> openTarget env host c.params
  "target/close" -> do
    tid    <- param "target"
    closed <- atomically (stateTVar env.targets (\m -> (Map.lookup tid m, Map.delete tid m)))
    forM_ (closed >>= (.queue)) \(_, _, reader) -> killThread reader
    pure Null
  "stat" -> within \t -> do
    path <- param "path"
    info <$> (stat t.bucket path >>= maybe (failWith "not_found" "no such file") pure)
  "list" -> within \t -> do
    path <- param "path"
    Aeson.toJSON . map info <$> listing env t path
  "read" -> within \t -> do
    path   <- param "path"
    offset <- fromMaybe 0 <$> optional "offset"
    len    <- optional "length"
    readBytes t.bucket path offset len c.send
    pure Null
  "write" -> within \t -> do
    path <- param "path"
    when (T.null (T.dropWhile (== '/') path)) (failWith "invalid_path" "that's the whole bucket")
    write t.bucket path c.receive `finally` forget t path
    pure Null
  "newFile" -> within \t -> do
    path  <- param "path"
    taken <- isJust <$> stat t.bucket path
    when taken (failWith "exists" "a file with that name already exists")
    write t.bucket path (pure Nothing) `finally` forget t path
    info <$> (stat t.bucket path >>= maybe (failWith "internal" "S3 doesn't show the file it took") pure)
  "move" -> within \t -> do
    moves <- param "moves" :: IO [(Text, Text)]
    when (null moves) (failWith "invalid_path" "nothing to move")
    forConcurrently_ moves \(from, to) ->
      unless (from == to) (move t.bucket from to `finally` (forget t from >> forget t to))
    pure Null
  "rename" -> within \t -> do
    path <- param "path"
    name <- param "name"
    when (T.null name || T.any (== '/') name || name `elem` [".", ".."]) (failWith "invalid_path" "not a name")
    let to = T.dropWhileEnd (/= '/') ("/" <> T.dropWhile (== '/') path) <> name
    there <- isJust <$> stat t.bucket path
    unless there (failWith "not_found" "no such file")
    taken <- isJust <$> stat t.bucket to
    when taken (failWith "exists" (name <> " already exists"))
    move t.bucket path to `finally` (forget t path >> forget t to)
    pure Null
  "delete" -> within \t -> do
    path <- param "path"
    when (T.null (T.dropWhile (== '/') path)) (failWith "denied" "won't delete the whole bucket")
    remove t.bucket path `finally` forget t path
    pure Null
  -- A bucket has no size limit: only what's used, by listing it.
  "usage" -> within \t -> do
    now  <- getCurrentTime
    kept <- readTVarIO t.size
    n <- case kept of
      Just (at', n) | addUTCTime 60 at' > now -> pure n
      _ -> do
        n <- used t.bucket
        n <$ atomically (writeTVar t.size (Just (now, n)))
    pure (object [ "used" .= n ])
  "changes/since" -> within \t -> optional "cursor" >>= changesSince t
  other -> failWith "unsupported" ("unknown method " <> other)
  where
    param :: FromJSON a => Text -> IO a
    param k = either (\e -> failWith "invalid_path" ("bad request: " <> T.pack e)) pure
      (parseEither (withObject "params" (.: Key.fromText k)) c.params)

    optional :: FromJSON a => Text -> IO (Maybe a)
    optional k = either (\e -> failWith "invalid_path" ("bad request: " <> T.pack e)) pure
      (parseEither (withObject "params" (.:? Key.fromText k)) c.params)

    within :: (Target -> IO Value) -> IO Value
    within k = do
      tid <- param "target"
      Map.lookup tid <$> readTVarIO env.targets >>= maybe (failWith "unavailable" "that target isn't open") k


-- | What's directly in a folder: kept for a little while.
listing :: Env -> Target -> Text -> IO [Entry]
listing env t dir = do
  now    <- getCurrentTime
  cached <- Map.lookup (folderOf dir) <$> readTVarIO t.listings
  case cached of
    Just (at', found) | addUTCTime env.cacheFor at' > now -> pure found
    _ -> do
      found <- list t.bucket dir
      atomically $ modifyTVar' t.listings \m ->
        Map.insert (folderOf dir) (now, found) (Map.filter (\(at', _) -> addUTCTime env.cacheFor at' > now) m)
      pure found


-- | Forget what's kept of the folders a path is in (all of them: a key makes
-- the folders above it, and its going can unmake them), and of the bucket's size.
forget :: Target -> Text -> IO ()
forget t path = atomically do
  modifyTVar' t.listings (\m -> foldr Map.delete m (Events.foldersAbove (T.dropWhile (== '/') path)))
  writeTVar t.size Nothing


-- | "/a/b/" and "a/b" are "/a/b"; the top is "/".
folderOf :: Text -> Text
folderOf p = "/" <> T.intercalate "/" (filter (not . T.null) (T.splitOn "/" p))


info :: Entry -> Value
info e = object $
  [ "path" .= e.path
  , "type" .= (if e.folder then "dir" else "file" :: Text)
  , "mime" .= e.mime
  , "link" .= ("none" :: Text)
  ]
  <> [ "size"  .= s | Just s <- [e.size] ]
  <> [ "mtime" .= m | Just m <- [e.modified] ]


-- | The answer to `changes/since`: the folders the events queue told of
-- since it was last asked. Handed on, they're the queue's to forget.
changesSince :: Target -> Maybe Text -> IO Value
changesSince t cursor = case t.queue of
  Nothing -> failWith "unsupported" "this bucket has no events queue to tell what changes in it"
  Just (queue, env, _) -> case cursor of
    Nothing -> pure (answer 0 [])
    Just at' -> do
      (folders, receipts) <- atomically (stateTVar t.told (, (Set.empty, [])))
      Events.done env queue receipts
      pure (answer (maybe 0 (+ 1) (readMaybe (T.unpack at'))) (Set.toList folders))
  where
    answer :: Int -> [Text] -> Value
    answer n found = object [ "cursor" .= T.pack (show n), "changes" .= [ object [ "path" .= p ] | p <- found ] ]


openTarget :: Env -> Host -> Value -> IO Value
openTarget env host params = do
  (tid, settings) <- either (\e -> failWith "invalid_path" ("bad request: " <> T.pack e)) pure
    (parseEither (withObject "params" \o -> (,) <$> o .: "target" <*> (o .: "config" >>= settingsOf)) params)
  aws <- env.discover
  let bucket = Bucket { env = aws, name = settings.bucket }
  -- Look now: a wrong name or wrong keys are said here, not on first use.
  reach bucket
  listings <- newTVarIO Map.empty
  size     <- newTVarIO Nothing
  told     <- newTVarIO (Set.empty, [])
  queue    <- case settings.eventsQueue of
    Nothing -> pure Nothing
    Just q  -> do
      queueEnv <- Events.queueEnv q
      reader   <- forkIO (readQueue host tid bucket queueEnv q listings told)
      pure (Just (q, queueEnv, reader))
  -- Opened again (its settings changed): the queue it had is no longer read.
  old <- atomically (stateTVar env.targets (\m -> (Map.lookup tid m, Map.insert tid Target { bucket, listings, size, told, queue } m)))
  forM_ (old >>= (.queue)) \(_, _, reader) -> killThread reader
  pure (object [ "name" .= settings.bucket, "location" .= settings.bucket ])


-- | Take what the queue has, for as long as the target is open: the folders
-- each key is in are no longer what's kept of them, and noodleOS is nudged
-- to ask. A queue that can't be read is said so (in the plugin's log), and
-- tried again in a while.
readQueue :: Host -> Text -> Bucket -> AWS.Env -> Text -> TVar (Map Text (UTCTime, [Entry])) -> TVar (Set Text, [Text]) -> IO ()
readQueue host tid bucket env queue listings told = forever do
  try (Events.receive env queue bucket.name) >>= \case
    Left (e :: SomeException) -> do
      hPutStrLn stderr ("the events queue of the bucket " <> T.unpack bucket.name <> " can't be read (trying again in a minute): " <> take 300 (show e))
      threadDelay (60 * 1000000)
    Right batch
      -- About nothing here (S3's test event, another bucket's): the queue's to forget.
      | null batch.keys -> Events.done env queue batch.receipts
      | otherwise -> do
          let folders = concatMap Events.foldersAbove batch.keys
          atomically do
            modifyTVar' listings (\m -> foldr Map.delete m folders)
            modifyTVar' told (\(fs, rs) -> (Set.union fs (Set.fromList folders), rs <> batch.receipts))
          host.changed tid


data Settings = Settings
  { bucket      :: Text
  , eventsQueue :: Maybe Text
  }

settingsOf :: Value -> Parser Settings
settingsOf = withObject "config" \o -> Settings <$> o .: "bucket" <*> ((>>= \t -> if T.null t then Nothing else Just t) <$> o .:? "events_queue")
