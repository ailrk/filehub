{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
-- | A plugin's process, and how noodleOS talks to it (the protocol is in
-- NoodleOS.Sidecar.Protocol): one reader thread routes responses to waiting
-- requests by id and data frames to their streams; writes go one at a time
-- under a lock, so a write's data frames are never mixed with other frames.
--
-- The plugin is untrusted: every wait has a timeout, a crash fails what's in
-- flight with a readable error, and the plugin is started again (with backoff),
-- its targets reopened.
--
-- Two kinds of plugin run this way, told apart by what they say of
-- themselves in the handshake (their manifest): backend plugins (storage,
-- `Manifest` here) and auth plugins (NoodleOS.Auth.Plugin).
module NoodleOS.Sidecar.Client
  ( PluginConfig(..)
  , Plugin(..)
  , BackendPlugin
  , Manifest(..)
  , backendManifest
  , ManifestField(..)
  , Supports(..)
  , startPlugin
  , stopPlugin
  , request
  , requestEither
  , requestRead
  , requestWrite
  , rememberTarget
  , answering
  ) where

import NoodleOS.Prelude
import Conduit (ConduitT, ResourceT, bracketP, yield, runConduitRes, (.|), awaitForever)
import Control.Concurrent (MVar, forkIO, newMVar, threadDelay, withMVar)
import Control.Concurrent.STM (TBQueue, TMVar, check, newTBQueueIO, newEmptyTMVarIO, readTBQueue, writeTBQueue, putTMVar, readTMVar, tryPutTMVar, tryReadTMVar, orElse)
import Data.Bifunctor (first)
import UnliftIO.Exception (tryAny)
import Data.Aeson ((.:), (.:?), (.=), Object, Value(..), object)
import Data.Aeson.Types (Parser, parseEither, parseMaybe, withObject)
import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import NoodleOS.Error (NoodleOSError(..), Error'(..))
import NoodleOS.Sidecar.Protocol
import System.Environment (getEnvironment)
import System.IO (Handle, hClose, hFlush, hSetBinaryMode, hGetLine, hIsEOF)
import UnliftIO.Process (CreateProcess(..), StdStream(..), ProcessHandle, createProcess, proc, waitForProcess, terminateProcess)
import System.Timeout (timeout)


-- | A [[backend_plugin]] or [[auth_plugin]] table.
data PluginConfig = PluginConfig
  { typeName :: Text        -- ^ its name: the [[target]] type a backend plugin provides, the login method an auth plugin adds
  , command  :: [String]    -- ^ the program and its arguments
  , env      :: [String]    -- ^ the environment variables passed through
  } deriving (Show, Eq)


-- | What a backend plugin says about itself in the handshake.
data Manifest = Manifest
  { label    :: Text
  , icon     :: Text
  , fields   :: [ManifestField]   -- ^ what Settings → Targets asks for
  , supports :: Supports
  }

data ManifestField = ManifestField
  { key         :: Text
  , label       :: Text
  , placeholder :: Text
  , required    :: Bool
  }

data Supports = Supports
  { folders, symlinks, usage, zip :: Bool
  , concurrent :: Bool   -- ^ it reads frames of several requests mixed: an upload needn't hold the others up
  , signIn     :: Bool   -- ^ its targets can be signed in to from noodleOS (`auth/begin`, `auth/finish`)
  , changes    :: Bool   -- ^ it can say what changed in a target since it was last asked (`changes/since`)
  , webhook    :: Bool   -- ^ it takes what its service sends to a target's webhook (`webhook`)
  }


-- | A running plugin; `m` is its manifest.
data Plugin m = Plugin
  { config   :: PluginConfig
  , manifest :: m
  , shake    :: Connection -> IO (Either Text m)   -- ^ the handshake, done again at each restart
  , conn     :: TVar (Maybe Connection)    -- ^ Nothing while it's down
  , opened   :: TVar (Map Text Value)      -- ^ its targets (id → what `target/open` was sent), reopened after a restart
  , credentials :: TVar (Map Text Value)   -- ^ what signing in to a target made (id → credential): sent along when it's opened
  , log      :: Text -> IO ()
  , stopping :: TVar Bool
  , answered :: TVar (Maybe UTCTime)       -- ^ when it last answered the heartbeat
  , nudged   :: TVar (Set Text)            -- ^ the targets it said changed (`changed`), not yet asked about
  }


data Connection = Connection
  { stdinH     :: Handle
  , process    :: ProcessHandle
  , writeLock  :: MVar ()
  , nextId     :: TVar Int
  , pending    :: TVar (Map Int (TMVar (Either RpcError Value)))
  , streams    :: TVar (Map Int (TBQueue (Maybe ByteString)))
  , credits    :: TVar (Map Int Int)        -- ^ bytes that may still be sent on each stream going out (see `windows`)
  , windows    :: TVar Bool                 -- ^ the plugin counts bytes by the stream (its handshake said so)
  , closed     :: TMVar ()                  -- ^ filled when the process is gone
  }


type BackendPlugin = Plugin Manifest


-- For messages ([i|..|] can't take record dots).
nameOf :: Plugin m -> Text
nameOf p = p.config.typeName

configName :: PluginConfig -> Text
configName c = c.typeName

errorMessage :: RpcError -> Text
errorMessage e = e.message


requestTimeout, streamIdleTimeout, startTimeout, heartbeatEvery :: Int
requestTimeout    = 60 * 1000000
streamIdleTimeout = 60 * 1000000
startTimeout      = 15 * 1000000
heartbeatEvery    = 10 * 1000000


------------------------------------------------------------
-- Starting

-- | Start a plugin and shake hands: `manifestP` reads what it says of itself
-- (`backendManifest` for a backend plugin). Left says why it couldn't.
startPlugin :: (Object -> Parser m) -> (Text -> IO ()) -> PluginConfig -> IO (Either Text (Plugin m))
startPlugin manifestP logLine0 cfg = do
  stopVar <- newTVarIO False
  -- Once noodleOS is stopping, its logger may be gone: lines from a dying plugin go nowhere.
  let logLine t = readTVarIO stopVar >>= \stopping -> unless stopping (void (tryAny (logLine0 t)))
  nudgedVar <- newTVarIO set_empty
  started <- spawn logLine nudgedVar cfg
  case started of
    Left e -> pure (Left e)
    Right c -> do
      let shake = handshake manifestP
      shook <- shake c
      case shook of
        Left e  -> stopConnection c >> pure (Left e)
        Right manifest -> do
          connVar   <- newTVarIO (Just c)
          openedVar <- newTVarIO mempty
          answeredVar <- newTVarIO Nothing
          credentialsVar <- newTVarIO mempty
          let plugin = Plugin { config = cfg, manifest, shake, conn = connVar, opened = openedVar, credentials = credentialsVar
                              , log = logLine, stopping = stopVar, answered = answeredVar, nudged = nudgedVar }
          _ <- forkIO (supervise plugin c)
          _ <- forkIO (heartbeat plugin)
          pure (Right plugin)


-- | Wait for the process to go; unless noodleOS is stopping it, start it again
-- (backoff doubling from 1 s up to a minute) and reopen its targets.
supervise :: Plugin m -> Connection -> IO ()
supervise plugin c = do
  atomically (readTMVar c.closed)
  atomically (writeTVar plugin.conn Nothing)
  restart 1
  where
    restart backoff = do
      stop <- readTVarIO plugin.stopping
      unless stop do
        plugin.log [i|plugin "#{nameOf plugin}" stopped; starting it again in #{backoff} s|]
        threadDelay (backoff * 1000000)
        -- noodleOS may have stopped while this waited, or while it was starting.
        stopNow <- readTVarIO plugin.stopping
        unless stopNow do
          started <- reconnect
          stopLate <- readTVarIO plugin.stopping
          case started of
            Right c' | stopLate -> stopConnection c'
                     | otherwise -> atomically (writeTVar plugin.conn (Just c')) >> supervise plugin c'
            Left e   -> plugin.log e >> restart (min 60 (backoff * 2))

    -- Start it, shake hands, reopen the targets it had.
    reconnect = spawn plugin.log plugin.nudged plugin.config >>= \case
      Left e -> pure (Left e)
      Right c' -> plugin.shake c' >>= \case
        Left e -> stopConnection c' >> pure (Left e)
        Right _ -> do
          targets <- Map.elems <$> readTVarIO plugin.opened
          for_ targets \params -> do
            r <- timeout requestTimeout (rawRequest c' "target/open" params)
            case r of
              Just (Right _) -> pure ()
              Just (Left e)  -> plugin.log [i|plugin "#{nameOf plugin}": reopening a target failed: #{errorMessage e}|]
              Nothing        -> plugin.log [i|plugin "#{nameOf plugin}": reopening a target timed out|]
          pure (Right c')


-- | Ask the plugin, every so often, whether it's there, and note when it
-- answers: a process can be running and stuck. Any answer will do, an error
-- too (a plugin needn't know `ping`): it read the question and wrote back.
--
-- Its log says when it goes quiet and when it's back: a stuck plugin says
-- nothing itself. (One that answers a request at a time is quiet while busy
-- with a long one, too.)
heartbeat :: Plugin m -> IO ()
heartbeat plugin = go True
  where
    go wasAnswering = do
      stop <- readTVarIO plugin.stopping
      unless stop do
        answering <- readTVarIO plugin.conn >>= \case
          Nothing -> pure wasAnswering   -- down: `supervise` says so, and starts it again
          Just c  -> do
            r <- timeout heartbeatEvery (rawRequest c "ping" Null)
            when (isJust r) (time_now >>= atomically . writeTVar plugin.answered . Just)
            pure (isJust r)
        when (wasAnswering && not answering) do
          plugin.log [i|plugin "#{nameOf plugin}" is running but didn't answer the heartbeat within #{heartbeatEvery `div` 1000000} s: busy, or stuck|]
        when (answering && not wasAnswering) (plugin.log [i|plugin "#{nameOf plugin}" answers the heartbeat again|])
        threadDelay heartbeatEvery
        go answering


-- | Is the plugin there: running, and heard from at the last heartbeat or the one before?
answering :: Plugin m -> IO Bool
answering plugin = do
  running <- isJust <$> readTVarIO plugin.conn
  heard   <- readTVarIO plugin.answered
  now     <- time_now
  pure (running && maybe False (\at -> now `time_diff` at < 2.5 * fromIntegral (heartbeatEvery `div` 1000000)) heard)


stopPlugin :: Plugin m -> IO ()
stopPlugin plugin = do
  atomically (writeTVar plugin.stopping True)
  readTVarIO plugin.conn >>= traverse_ stopConnection


spawn :: (Text -> IO ()) -> TVar (Set Text) -> PluginConfig -> IO (Either Text Connection)
spawn logLine nudged cfg = case cfg.command of
  [] -> pure (Left [i|plugin "#{configName cfg}" has no command|])
  (prog : args) -> do
    -- Only the variables the config names, and PATH and HOME.
    environment <- getEnvironment
    let allowed = "PATH" : "HOME" : cfg.env
        env' = [ kv | kv@(k, _) <- environment, k `elem` allowed ]
    r <- tryAny (createProcess (proc prog args) { std_in = CreatePipe, std_out = CreatePipe, std_err = CreatePipe, env = Just env', close_fds = True })
    case r of
      Left e -> pure (Left [i|plugin "#{configName cfg}": can't start #{prog}: #{e}|])
      Right (Just hin, Just hout, Just herr, ph) -> do
        hSetBinaryMode hin True
        hSetBinaryMode hout True
        c <- Connection hin ph <$> newMVar () <*> newTVarIO 1 <*> newTVarIO mempty <*> newTVarIO mempty
                               <*> newTVarIO mempty <*> newTVarIO False <*> newEmptyTMVarIO
        _ <- forkIO (readLoop logLine nudged cfg c hout `finally` closeConnection c)
        _ <- forkIO (stderrLoop logLine cfg herr)
        pure (Right c)
      Right _ -> pure (Left [i|plugin "#{configName cfg}": no pipes|])


handshake :: (Object -> Parser m) -> Connection -> IO (Either Text m)
handshake manifestP c = do
  -- `window`: noodleOS counts bytes by the stream (NoodleOS.Sidecar.Protocol.streamWindow).
  r <- timeout startTimeout (rawRequest c "initialize" (object [ "protocol" .= protocolVersion, "window" .= True ]))
  atomically $ writeTVar c.windows case r of
    Just (Right v) -> fromMaybe False $ parseMaybe (withObject "manifest" \o ->
      o .:? "supports" >>= maybe (pure False) (withObject "supports" \so -> fromMaybe False <$> so .:? "window")) v
    _              -> False
  pure case r of
    Nothing         -> Left "the plugin didn't answer the handshake"
    Just (Left e)   -> Left ("the plugin refused the handshake: " <> e.message)
    Just (Right v)  -> first txt_pack (parseEither answer v)
  where
    answer = withObject "initialize result" \o -> do
      proto <- o .: "protocol"
      when (proto /= protocolVersion) (fail ("protocol " <> show (proto :: Int) <> " isn't supported (this noodleOS speaks " <> show protocolVersion <> ")"))
      manifestP o


-- | A backend plugin's manifest.
backendManifest :: Object -> Parser Manifest
backendManifest o = do
  kind <- o .:? "kind"
  when (maybe False (/= ("backend" :: Text)) kind) (fail "it isn't a backend plugin: its handshake says another kind")
  label    <- o .: "label"
  icon     <- fromMaybe "bx-plug" <$> o .:? "icon"
  fields   <- fromMaybe [] <$> (o .:? "fields" >>= traverse (traverse fieldP))
  supports <- (o .:? "supports") >>= \case
    Nothing -> pure (Supports False False False False False False False False)
    Just s  -> flip (withObject "supports") s \so ->
      Supports <$> flag so "folders" <*> flag so "symlinks" <*> flag so "usage" <*> flag so "zip" <*> flag so "concurrent" <*> flag so "signIn" <*> flag so "changes" <*> flag so "webhook"
  pure Manifest { label, icon, fields, supports }
  where
    flag so k = fromMaybe False <$> so .:? k
    fieldP = withObject "field" \f ->
      ManifestField <$> f .: "key" <*> f .: "label" <*> (fromMaybe "" <$> f .:? "placeholder") <*> (fromMaybe False <$> f .:? "required")


------------------------------------------------------------
-- Reading

readLoop :: (Text -> IO ()) -> TVar (Set Text) -> PluginConfig -> Connection -> Handle -> IO ()
readLoop logLine nudged cfg c hout = go ""
  where
    go buf = do
      chunk <- BS.hGetSome hout 65536
      if BS.null chunk then pure () else drain (buf <> chunk)
    drain buf = case decodeFrame buf of
      Left e -> logLine [i|plugin "#{configName cfg}" broke the protocol: #{e}|] >> terminateProcess c.process
      Right Nothing -> go buf
      Right (Just (frame, rest)) -> route frame >> drain rest
    route = \case
      DataFrame stream bytes -> do
        -- A plugin that counts bytes by the stream never has more on its way
        -- than the queue takes, so this doesn't wait. One that doesn't is
        -- held here while the reader of that stream is behind: the pipe
        -- pushes back, on everything it sends. Looked up in the same
        -- transaction, so a reader that goes away (a cancelled download)
        -- lets go of this at once: its bytes are dropped.
        atomically do
          mq <- Map.lookup stream <$> readTVar c.streams
          for_ mq \q -> writeTBQueue q (if BS.null bytes then Nothing else Just bytes)
      JsonFrame body -> case messageFromJSON body of
        Left e -> logLine [i|plugin "#{configName cfg}" sent bad JSON: #{e}|]
        Right (Response rid r) -> atomically do
          m <- readTVar c.pending
          for_ (Map.lookup rid m) \v -> putTMVar v r
          writeTVar c.pending (Map.delete rid m)
        Right (Notification "log" v) -> logLine [i|[#{configName cfg}] #{logText v}|]
        -- It took this much more of a stream noodleOS is sending.
        Right (Notification "window" v) | Just (stream, bytes) <- parseMaybe (withObject "window" \o -> (,) <$> o .: "stream" <*> o .: "bytes") v ->
          atomically (modifyTVar' c.credits (Map.adjust (+ bytes) stream))
        -- Something changed in a target, it says: whoever follows the target asks what.
        Right (Notification "changed" v) | Just target <- parseMaybe (withObject "changed" (.: "target")) v ->
          atomically (modifyTVar' nudged (set_insert target))
        Right _ -> logLine [i|plugin "#{configName cfg}" sent a request; plugins only answer|]
    logText = \case
      String s -> txt_take 2000 s
      v        -> txt_take 2000 (txt_show v)


stderrLoop :: (Text -> IO ()) -> PluginConfig -> Handle -> IO ()
stderrLoop logLine cfg h = loop
  where
    loop = hIsEOF h >>= \eof -> unless eof do
      line <- hGetLine h
      logLine [i|[#{configName cfg}] #{txt_take 2000 (txt_pack line)}|]
      loop


-- | The process is gone: fail what's waiting, end every stream.
closeConnection :: Connection -> IO ()
closeConnection c = do
  _ <- tryAny (hClose c.stdinH)
  _ <- tryAny (waitForProcess c.process)
  atomically do
    ps <- readTVar c.pending
    for_ ps \v -> tryPutTMVar v (Left unavailable)
    writeTVar c.pending mempty
    ss <- readTVar c.streams
    for_ ss \q -> writeTBQueue q Nothing
    writeTVar c.credits mempty
    void (tryPutTMVar c.closed ())


stopConnection :: Connection -> IO ()
stopConnection c = do
  _ <- tryAny (hClose c.stdinH)
  r <- timeout (5 * 1000000) (atomically (readTMVar c.closed))
  when (isNothing r) (terminateProcess c.process)


unavailable :: RpcError
unavailable = RpcError { code = -32001, message = "the plugin is unavailable", kind = Just "unavailable" }


------------------------------------------------------------
-- Requests

send :: Connection -> Frame -> IO ()
send c frame = withMVar c.writeLock \_ -> BS.hPut c.stdinH (encodeFrame frame) >> hFlush c.stdinH


-- | A request and its answer, on a connection (no timeout: the caller's,
-- and then the answer is no longer waited for).
rawRequest :: Connection -> Text -> Value -> IO (Either RpcError Value)
rawRequest c method params = do
  (rid, v) <- register c
  let answer = tryAny (send c (JsonFrame (encodeMessage (Request rid method params)))) >>= \case
        Left _  -> pure (Left unavailable)
        Right _ -> atomically (readTMVar v)
  answer `finally` atomically (modifyTVar' c.pending (Map.delete rid))


register :: Connection -> IO (Int, TMVar (Either RpcError Value))
register c = do
  v <- newEmptyTMVarIO
  rid <- atomically do
    rid <- readTVar c.nextId
    writeTVar c.nextId (rid + 1)
    modifyTVar' c.pending (Map.insert rid v)
    pure rid
  pure (rid, v)


-- | The plugin is running, and was asked, and said nothing in time. Noted in
-- its log, where a stuck plugin leaves nothing itself.
noAnswer :: Plugin m -> Text -> IO a
noAnswer plugin method = do
  plugin.log [i|plugin "#{nameOf plugin}" didn't answer "#{method}" within #{seconds} s|]
  throwIO $ NoodleOSError TargetError
    [i|The plugin "#{nameOf plugin}" (a program noodleOS runs) didn't answer "#{method}" within #{seconds} s: it's stuck, or what it talks to is. Whether it's still answering, and its log, are in Settings, under Debug.|]
  where seconds = requestTimeout `div` 1000000


-- | The plugin answered with an error. What a file operation ran into is the
-- user's to see; anything else is the plugin's trouble, and goes in its log too.
failed :: Plugin m -> Text -> RpcError -> IO a
failed plugin method e = do
  unless (aboutTheFile e || needsSignIn e) (plugin.log [i|plugin "#{nameOf plugin}": "#{method}" failed: #{txt_take 500 (errorMessage e)}|])
  throwIO (toNoodleOSError plugin e)


-- | An error about what was asked for (no such file, a name that's taken),
-- not about the plugin.
aboutTheFile :: RpcError -> Bool
aboutTheFile e = e.kind `elem` map Just ["not_found", "exists", "invalid_path"]


-- | The target wants someone signed in (wherever its files are) first.
needsSignIn :: RpcError -> Bool
needsSignIn e = e.kind == Just "sign_in"


connection :: Plugin m -> IO Connection
connection plugin = readTVarIO plugin.conn >>= maybe (throwIO (toNoodleOSError plugin unavailable)) pure


-- | A request; its answer, or the plugin's error as a NoodleOSError.
request :: Plugin m -> Text -> Value -> IO Value
request plugin method params = do
  c <- connection plugin
  r <- timeout requestTimeout (rawRequest c method params)
  case r of
    Nothing         -> noAnswer plugin method
    Just (Left e)   -> failed plugin method e
    Just (Right v)  -> pure v


-- | A request; its answer, or the plugin's error as it sent it (to tell
-- "not found" from other failures). A timeout or a plugin that's down is
-- `unavailable`.
requestEither :: Plugin m -> Text -> Value -> IO (Either RpcError Value)
requestEither plugin method params =
  readTVarIO plugin.conn >>= \case
    Nothing -> pure (Left unavailable)
    Just c  -> fromMaybe (Left unavailable) <$> timeout requestTimeout (rawRequest c method params)


-- | A request whose answer is bytes: they arrive on a stream noodleOS numbers
-- (the `stream` param), then the response.
requestRead :: Plugin m -> Text -> (Int -> Value) -> ConduitT () ByteString (ResourceT IO) ()
requestRead plugin method params =
  bracketP open close \(c, rid, v, q) -> do
    liftIO (send c (JsonFrame (encodeMessage (Request rid method (params rid)))))
    -- Data until the empty frame, then the answer. The answer may also come
    -- first: an error mid-stream ends the stream.
    counted <- liftIO (readTVarIO c.windows)
    let loop taken = do
          next <- liftIO (timeout streamIdleTimeout (atomically ((Left <$> readTBQueue q) `orElse` (Right <$> readTMVar v))))
          case next of
            Nothing              -> liftIO (noAnswer plugin method)
            Just (Left (Just b)) -> do
              yield b
              -- Taken (whoever is downstream asked for more): say so, a good piece at a time.
              let taken' = taken + BS.length b
              if counted && taken' >= windowStep
                then liftIO (send c (JsonFrame (encodeMessage (Notification "window" (object [ "stream" .= rid, "bytes" .= taken' ]))))) >> loop 0
                else loop taken'
            Just (Left Nothing)  -> liftIO (answer v)
            Just (Right r)       -> either (liftIO . failed plugin method) (const (pure ())) r
    loop (0 :: Int)
  where
    -- The stream is numbered by the request's id: unique on the connection.
    open = do
      c <- connection plugin
      (rid, v) <- register c
      -- With a window, what's waiting is bounded in bytes, not frames.
      counted <- readTVarIO c.windows
      q <- newTBQueueIO (if counted then 65536 else 8)
      atomically (modifyTVar' c.streams (Map.insert rid q))
      pure (c, rid, v, q)
    close (c, rid, _, _) = atomically do
      modifyTVar' c.streams (Map.delete rid)
      modifyTVar' c.pending (Map.delete rid)
    answer v = do
      r <- timeout requestTimeout (atomically (readTMVar v))
      case r of
        Nothing        -> noAnswer plugin method
        Just (Left e)  -> failed plugin method e
        Just (Right _) -> pure ()


-- | A request that sends bytes: its data frames follow it, under the write
-- lock, so they're never mixed with other frames; then wait for the answer.
requestWrite :: BackendPlugin -> Text -> (Int -> Value) -> ConduitT () ByteString (ResourceT IO) () -> IO Value
requestWrite plugin method params source = do
  c <- connection plugin
  (rid, v) <- register c
  sent <- tryAny $
    if plugin.manifest.supports.concurrent
      -- Frame by frame: other requests go out between an upload's frames.
      -- Where the plugin counts bytes, no more than a window of them is on
      -- its way untaken: a slow upload waits here, and holds up nothing else.
      then do
        counted <- readTVarIO c.windows
        atomically (modifyTVar' c.credits (Map.insert rid streamWindow))
        let room p = when counted do
              granted <- timeout streamIdleTimeout $ atomically do
                gone <- isJust <$> tryReadTMVar c.closed
                left <- Map.findWithDefault 0 rid <$> readTVar c.credits
                unless gone (check (left > 0) >> modifyTVar' c.credits (Map.insert rid (left - BS.length p)))
              when (isNothing granted) (noAnswer plugin method)
        (do send c (JsonFrame (encodeMessage (Request rid method (params rid))))
            runConduitRes $ source .| awaitForever \chunk ->
              liftIO $ for_ (pieces chunk) \p -> room p >> send c (DataFrame rid p)
            send c (DataFrame rid ""))
          `finally` atomically (modifyTVar' c.credits (Map.delete rid))
      -- All at once: a plugin that answers one request at a time reads the
      -- file's frames right after the request, and nothing else in between.
      else withMVar c.writeLock \_ -> do
        BS.hPut c.stdinH (encodeFrame (JsonFrame (encodeMessage (Request rid method (params rid)))))
        runConduitRes $ source .| awaitForever \chunk ->
          liftIO $ for_ (pieces chunk) \p -> BS.hPut c.stdinH (encodeFrame (DataFrame rid p))
        BS.hPut c.stdinH (encodeFrame (DataFrame rid ""))
        hFlush c.stdinH
  case sent of
    Left _ -> do
      atomically (modifyTVar' c.pending (Map.delete rid))
      throwIO (toNoodleOSError plugin unavailable)
    Right () -> do
      r <- timeout requestTimeout (atomically (readTMVar v))
      case r of
        Nothing         -> noAnswer plugin method
        Just (Left e)   -> failed plugin method e
        Just (Right x)  -> pure x
  where
    -- At most 1 MiB per frame; an empty chunk would end the stream early.
    pieces b
      | BS.null b = []
      | otherwise = let (a, rest) = BS.splitAt (1024 * 1024) b in a : pieces rest


-- | Remember a target so it's reopened if the plugin restarts.
rememberTarget :: Plugin m -> Text -> Value -> IO ()
rememberTarget plugin tid params = atomically (modifyTVar' plugin.opened (Map.insert tid params))


-- | A plugin's error, in noodleOS's terms. What a file operation ran into is
-- shown as the plugin says it. Anything else names the plugin, so it's plain
-- where the trouble is.
toNoodleOSError :: Plugin m -> RpcError -> NoodleOSError
toNoodleOSError plugin e = NoodleOSError kind' (txt_unpack message)
  where
    said = txt_take 500 e.message
    message
      -- noodleOS's own: there's no plugin to ask. (A plugin says "unavailable" of what it talks to.)
      | e.code == unavailable.code = [i|The plugin "#{nameOf plugin}" (a program noodleOS runs) isn't running: it stopped, or is starting again. Its log is in Settings, under Debug.|]
      | aboutTheFile e || needsSignIn e = said
      | otherwise = [i|The plugin "#{nameOf plugin}" says: #{said}|]
    kind' = case e.kind of
      Just "not_found"    -> InvalidPath
      Just "exists"       -> FileExists
      Just "invalid_path" -> InvalidPath
      Just "denied"       -> TargetError
      Just "unsupported"  -> TargetError
      Just "unavailable"  -> TargetError
      Just "sign_in"      -> SignInNeeded
      _                   -> InternalError
