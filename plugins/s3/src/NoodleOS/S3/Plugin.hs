-- | S3 buckets for noodleOS, as a backend plugin: a target is a bucket
-- (NoodleOS.S3.Bucket says how it's talked to).
--
-- A folder's listing is kept for a few seconds, and forgotten when noodleOS
-- changes the folder.
--
-- What others do to the bucket is known where the bucket tells
-- (NoodleOS.S3.Events): a target with a queue (`events_queue` on AWS,
-- `cloudflare_queue` on R2) has it read for as long as the target is open;
-- one with a `webhook_token_env` takes the events sent to its webhook
-- (MinIO, Ceph). Either way noodleOS is nudged when something arrives, and
-- `changes/since` hands on the folders it was about. A bucket that tells
-- nowhere can't be asked (`changes/since` is unsupported there), and
-- noodleOS walks it instead.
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
import Control.Monad (forM, forM_, forever, unless, when)
import Data.Aeson (FromJSON, Value(..), object, withObject, (.:), (.:?), (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.Types (Parser, parseEither)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.ByteString.Lazy qualified as LBS
import Data.Maybe (fromMaybe, isJust, isNothing)
import Network.HTTP.Client (Manager)
import Network.HTTP.Client.TLS (newTlsManager)
import System.Environment (lookupEnv)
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
  , manager  :: Manager
  , cloudflareApi :: Text         -- ^ Cloudflare's API (tests have their own)
  , cacheFor :: NominalDiffTime
  , targets  :: TVar (Map Text Target)
  }

data Target = Target
  { bucket   :: Bucket
  , listings :: TVar (Map Text (UTCTime, [Entry]))   -- ^ by folder, for `cacheFor`
  , size     :: TVar (Maybe (UTCTime, Integer))      -- ^ the bytes in the bucket, for a minute
    -- | What the bucket's events said, not yet handed on: the folders they
    -- were about, and what to give their source back once they are.
  , told     :: TVar (Set Text, [Text])
  , queue    :: Maybe (Events.Source, ThreadId)      -- ^ where its events are taken from, and who's taking them
  , webhook  :: Maybe Text                           -- ^ the token its events must come with, if they're sent to its webhook
  }


newEnv :: IO Env
newEnv = do
  targets <- newTVarIO Map.empty
  manager <- newTlsManager
  pure Env { discover = discoverEnv, manager, cloudflareApi = "https://api.cloudflare.com/client/v4", cacheFor = 10, targets }


manifest :: Value
manifest = object
  [ "protocol" .= protocolVersion
  , "label"    .= ("S3 bucket" :: Text)
  , "icon"     .= ("bxs-cloud" :: Text)
  , "fields"   .=
      [ field "bucket"       "Bucket"       "bucket-name" True
      , field "events_queue"         "Events queue (AWS)"       "an SQS queue's URL the bucket's events go to (optional)" False
      , field "cloudflare_queue"     "Events queue (R2)"        "a Cloudflare Queue the bucket's events go to: <account id>/<queue id> (optional)" False
      , field "cloudflare_token_env" "Cloudflare token variable" "the environment variable with the API token for that queue (default: CLOUDFLARE_API_TOKEN)" False
      , field "webhook_token_env"    "Webhook token variable"   "the environment variable with the token events sent to the webhook come with (MinIO, Ceph; optional)" False
      ]
  -- Listings are flat with folders implied by keys: no empty folders, no links.
  , "supports" .= object [ "folders" .= False, "symlinks" .= False, "usage" .= True, "zip" .= False, "concurrent" .= True, "changes" .= True, "webhook" .= True ]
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
    forM_ (closed >>= (.queue)) \(_, reader) -> killThread reader
    pure Null
  -- The bucket's events, sent to noodleOS's webhook for the target and handed
  -- on here: `authorization` as they came with it, `body` S3's own JSON.
  "webhook" -> do
    tid <- param "target"
    within \t -> do
      given <- optional "authorization"
      case t.webhook of
        Nothing -> failWith "denied" "this bucket takes no events by webhook"
        Just token | given `notElem` map Just [ token, "Bearer " <> token ] -> failWith "denied" "that's not the token this bucket's events come with"
        Just _ -> do
          body <- param "body" :: IO Value
          heard host tid t.listings t.told (Events.Batch { keys = Events.eventKeys t.bucket.name (LBS.toStrict (Aeson.encode body)), receipts = [] })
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
changesSince t cursor
  | isNothing t.queue && isNothing t.webhook = failWith "unsupported" "this bucket tells nowhere what changes in it (no events queue, no webhook)"
  | otherwise = case cursor of
      Nothing -> pure (answer 0 [])
      Just at' -> do
        (folders, receipts) <- atomically (stateTVar t.told (, (Set.empty, [])))
        forM_ t.queue \(source, _) -> source.done receipts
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
  source   <- case (settings.eventsQueue, settings.cloudflareQueue) of
    (Just _, Just _)  -> failWith "invalid_path" "a bucket's events come from one queue: events_queue (AWS) or cloudflare_queue (R2), not both"
    (Just q, Nothing) -> Just <$> Events.sqs q settings.bucket
    (Nothing, Just q) -> do
      let variable = fromMaybe "CLOUDFLARE_API_TOKEN" settings.cloudflareTokenEnv
      token <- lookupEnv (T.unpack variable) >>= maybe (failWith "invalid_path" ("the Cloudflare token isn't set: " <> variable <> " (and is it among the plugin's `env`?)")) pure
      pure (Just (Events.cloudflare env.manager env.cloudflareApi q (T.pack token) settings.bucket))
    (Nothing, Nothing) -> pure Nothing
  webhook  <- forM settings.webhookTokenEnv \variable ->
    lookupEnv (T.unpack variable) >>= maybe (failWith "invalid_path" ("the webhook token isn't set: " <> variable <> " (and is it among the plugin's `env`?)")) (pure . T.pack)
  queue    <- forM source \s -> (s,) <$> forkIO (readQueue host tid bucket.name s listings told)
  -- Opened again (its settings changed): the queue it had is no longer read.
  old <- atomically (stateTVar env.targets (\m -> (Map.lookup tid m, Map.insert tid Target { bucket, listings, size, told, queue, webhook } m)))
  forM_ (old >>= (.queue)) \(_, reader) -> killThread reader
  pure (object [ "name" .= settings.bucket, "location" .= settings.bucket ])


-- | Take what the bucket's events source has, for as long as the target is
-- open. One that can't be read is said so (in the plugin's log), and tried
-- again in a while.
readQueue :: Host -> Text -> Text -> Events.Source -> TVar (Map Text (UTCTime, [Entry])) -> TVar (Set Text, [Text]) -> IO ()
readQueue host tid bucket source listings told = forever do
  try source.receive >>= \case
    Left (e :: SomeException) -> do
      hPutStrLn stderr ("the events of the bucket " <> T.unpack bucket <> " can't be read (trying again in a minute): " <> take 300 (show e))
      threadDelay (60 * 1000000)
    Right batch
      -- About nothing here (S3's test event, another bucket's): the source's to forget.
      | null batch.keys -> source.done batch.receipts
      | otherwise       -> heard host tid listings told batch


-- | Some of the bucket's events: the folders each key is in are no longer
-- what's kept of them, and noodleOS is nudged to ask what changed.
heard :: Host -> Text -> TVar (Map Text (UTCTime, [Entry])) -> TVar (Set Text, [Text]) -> Events.Batch -> IO ()
heard host tid listings told batch = unless (null batch.keys) do
  let folders = concatMap Events.foldersAbove batch.keys
  atomically do
    modifyTVar' listings (\m -> foldr Map.delete m folders)
    modifyTVar' told (\(fs, rs) -> (Set.union fs (Set.fromList folders), rs <> batch.receipts))
  host.changed tid


data Settings = Settings
  { bucket             :: Text
  , eventsQueue        :: Maybe Text   -- ^ an SQS queue's URL
  , cloudflareQueue    :: Maybe Text   -- ^ "<account id>/<queue id>"
  , cloudflareTokenEnv :: Maybe Text
  , webhookTokenEnv    :: Maybe Text
  }

settingsOf :: Value -> Parser Settings
settingsOf = withObject "config" \o -> Settings
  <$> o .: "bucket" <*> given o "events_queue" <*> given o "cloudflare_queue" <*> given o "cloudflare_token_env" <*> given o "webhook_token_env"
  where given o k = (>>= \t -> if T.null t then Nothing else Just t) <$> o .:? k
