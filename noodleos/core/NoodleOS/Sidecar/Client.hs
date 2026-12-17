{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
-- | A backend plugin's process, and how noodleOS talks to it (the protocol is
-- in NoodleOS.Sidecar.Protocol): one reader thread routes responses to waiting
-- requests by id and data frames to their streams; writes go one at a time
-- under a lock, so a write's data frames are never mixed with other frames.
--
-- The plugin is untrusted: every wait has a timeout, a crash fails what's in
-- flight with a readable error, and the plugin is started again (with backoff),
-- its targets reopened.
module NoodleOS.Sidecar.Client
  ( PluginConfig(..)
  , Plugin(..)
  , Manifest(..)
  , ManifestField(..)
  , Supports(..)
  , startPlugin
  , stopPlugin
  , request
  , requestEither
  , requestRead
  , requestWrite
  , rememberTarget
  ) where

import NoodleOS.Prelude
import Conduit (ConduitT, ResourceT, bracketP, yield, runConduitRes, (.|), awaitForever)
import Control.Concurrent (MVar, forkIO, newMVar, threadDelay, withMVar)
import Control.Concurrent.STM (TBQueue, TMVar, newTBQueueIO, newEmptyTMVarIO, readTBQueue, writeTBQueue, putTMVar, readTMVar, tryPutTMVar, orElse)
import Data.Bifunctor (first)
import UnliftIO.Exception (tryAny)
import Data.Aeson ((.:), (.:?), (.=), Value(..), object)
import Data.Aeson.Types (parseEither, withObject)
import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import NoodleOS.Error (NoodleOSError(..), Error'(..))
import NoodleOS.Sidecar.Protocol
import System.Environment (getEnvironment)
import System.IO (Handle, hClose, hFlush, hSetBinaryMode, hGetLine, hIsEOF)
import UnliftIO.Process (CreateProcess(..), StdStream(..), ProcessHandle, createProcess, proc, waitForProcess, terminateProcess)
import System.Timeout (timeout)


-- | A [[backend_plugin]] table.
data PluginConfig = PluginConfig
  { typeName :: Text        -- ^ the [[target]] type it provides
  , command  :: [String]    -- ^ the program and its arguments
  , env      :: [String]    -- ^ the environment variables passed through
  } deriving (Show, Eq)


-- | What a plugin says about itself in the handshake.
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
  }


data Plugin = Plugin
  { config   :: PluginConfig
  , manifest :: Manifest
  , conn     :: TVar (Maybe Connection)    -- ^ Nothing while it's down
  , opened   :: TVar (Map Text Value)      -- ^ its targets (id → config), reopened after a restart
  , log      :: Text -> IO ()
  , stopping :: TVar Bool
  }


data Connection = Connection
  { stdinH     :: Handle
  , process    :: ProcessHandle
  , writeLock  :: MVar ()
  , nextId     :: TVar Int
  , pending    :: TVar (Map Int (TMVar (Either RpcError Value)))
  , streams    :: TVar (Map Int (TBQueue (Maybe ByteString)))
  , closed     :: TMVar ()                  -- ^ filled when the process is gone
  }


-- For messages ([i|..|] can't take record dots).
nameOf :: Plugin -> Text
nameOf p = p.config.typeName

configName :: PluginConfig -> Text
configName c = c.typeName

errorMessage :: RpcError -> Text
errorMessage e = e.message


requestTimeout, streamIdleTimeout, startTimeout :: Int
requestTimeout    = 60 * 1000000
streamIdleTimeout = 60 * 1000000
startTimeout      = 15 * 1000000


------------------------------------------------------------
-- Starting

-- | Start a plugin and shake hands. Left says why it couldn't.
startPlugin :: (Text -> IO ()) -> PluginConfig -> IO (Either Text Plugin)
startPlugin logLine0 cfg = do
  stopVar <- newTVarIO False
  -- Once noodleOS is stopping, its logger may be gone: lines from a dying plugin go nowhere.
  let logLine t = readTVarIO stopVar >>= \stopping -> unless stopping (void (tryAny (logLine0 t)))
  started <- spawn logLine cfg
  case started of
    Left e -> pure (Left e)
    Right c -> do
      shook <- handshake c
      case shook of
        Left e  -> stopConnection c >> pure (Left e)
        Right manifest -> do
          connVar   <- newTVarIO (Just c)
          openedVar <- newTVarIO mempty
          let plugin = Plugin { config = cfg, manifest, conn = connVar, opened = openedVar, log = logLine, stopping = stopVar }
          _ <- forkIO (supervise plugin c)
          pure (Right plugin)


-- | Wait for the process to go; unless noodleOS is stopping it, start it again
-- (backoff doubling from 1 s up to a minute) and reopen its targets.
supervise :: Plugin -> Connection -> IO ()
supervise plugin c = do
  atomically (readTMVar c.closed)
  atomically (writeTVar plugin.conn Nothing)
  restart 1
  where
    restart backoff = do
      stop <- readTVarIO plugin.stopping
      unless stop do
        plugin.log [i|backend plugin "#{nameOf plugin}" stopped; starting it again in #{backoff} s|]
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
    reconnect = spawn plugin.log plugin.config >>= \case
      Left e -> pure (Left e)
      Right c' -> handshake c' >>= \case
        Left e -> stopConnection c' >> pure (Left e)
        Right _ -> do
          targets <- Map.toList <$> readTVarIO plugin.opened
          for_ targets \(tid, cfg) -> do
            r <- timeout requestTimeout (rawRequest c' "target/open" (object [ "target" .= tid, "config" .= cfg ]))
            case r of
              Just (Right _) -> pure ()
              Just (Left e)  -> plugin.log [i|backend plugin "#{nameOf plugin}": reopening a target failed: #{errorMessage e}|]
              Nothing        -> plugin.log [i|backend plugin "#{nameOf plugin}": reopening a target timed out|]
          pure (Right c')


stopPlugin :: Plugin -> IO ()
stopPlugin plugin = do
  atomically (writeTVar plugin.stopping True)
  readTVarIO plugin.conn >>= traverse_ stopConnection


spawn :: (Text -> IO ()) -> PluginConfig -> IO (Either Text Connection)
spawn logLine cfg = case cfg.command of
  [] -> pure (Left [i|backend plugin "#{configName cfg}" has no command|])
  (prog : args) -> do
    -- Only the variables the config names, and PATH and HOME.
    environment <- getEnvironment
    let allowed = "PATH" : "HOME" : cfg.env
        env' = [ kv | kv@(k, _) <- environment, k `elem` allowed ]
    r <- tryAny (createProcess (proc prog args) { std_in = CreatePipe, std_out = CreatePipe, std_err = CreatePipe, env = Just env', close_fds = True })
    case r of
      Left e -> pure (Left [i|backend plugin "#{configName cfg}": can't start #{prog}: #{e}|])
      Right (Just hin, Just hout, Just herr, ph) -> do
        hSetBinaryMode hin True
        hSetBinaryMode hout True
        c <- Connection hin ph <$> newMVar () <*> newTVarIO 1 <*> newTVarIO mempty <*> newTVarIO mempty <*> newEmptyTMVarIO
        _ <- forkIO (readLoop logLine cfg c hout `finally` closeConnection c)
        _ <- forkIO (stderrLoop logLine cfg herr)
        pure (Right c)
      Right _ -> pure (Left [i|backend plugin "#{configName cfg}": no pipes|])


handshake :: Connection -> IO (Either Text Manifest)
handshake c = do
  r <- timeout startTimeout (rawRequest c "initialize" (object [ "protocol" .= protocolVersion ]))
  pure case r of
    Nothing         -> Left "backend plugin didn't answer the handshake"
    Just (Left e)   -> Left ("backend plugin refused the handshake: " <> e.message)
    Just (Right v)  -> first txt_pack (parseEither manifestP v)
  where
    manifestP = withObject "initialize result" \o -> do
      proto <- o .: "protocol"
      when (proto /= protocolVersion) (fail ("protocol " <> show (proto :: Int) <> " isn't supported (this noodleOS speaks " <> show protocolVersion <> ")"))
      label    <- o .: "label"
      icon     <- fromMaybe "bx-plug" <$> o .:? "icon"
      fields   <- fromMaybe [] <$> (o .:? "fields" >>= traverse (traverse fieldP))
      supports <- (o .:? "supports") >>= \case
        Nothing -> pure (Supports False False False False False)
        Just s  -> flip (withObject "supports") s \so ->
          Supports <$> flag so "folders" <*> flag so "symlinks" <*> flag so "usage" <*> flag so "zip" <*> flag so "concurrent"
      pure Manifest { label, icon, fields, supports }
    flag so k = fromMaybe False <$> so .:? k
    fieldP = withObject "field" \f ->
      ManifestField <$> f .: "key" <*> f .: "label" <*> (fromMaybe "" <$> f .:? "placeholder") <*> (fromMaybe False <$> f .:? "required")


------------------------------------------------------------
-- Reading

readLoop :: (Text -> IO ()) -> PluginConfig -> Connection -> Handle -> IO ()
readLoop logLine cfg c hout = go ""
  where
    go buf = do
      chunk <- BS.hGetSome hout 65536
      if BS.null chunk then pure () else drain (buf <> chunk)
    drain buf = case decodeFrame buf of
      Left e -> logLine [i|backend plugin "#{configName cfg}" broke the protocol: #{e}|] >> terminateProcess c.process
      Right Nothing -> go buf
      Right (Just (frame, rest)) -> route frame >> drain rest
    route = \case
      DataFrame stream bytes -> do
        mq <- Map.lookup stream <$> readTVarIO c.streams
        -- Blocks while the reader of that stream is behind: the pipe pushes back.
        for_ mq \q -> atomically (writeTBQueue q (if BS.null bytes then Nothing else Just bytes))
      JsonFrame body -> case messageFromJSON body of
        Left e -> logLine [i|backend plugin "#{configName cfg}" sent bad JSON: #{e}|]
        Right (Response rid r) -> atomically do
          m <- readTVar c.pending
          for_ (Map.lookup rid m) \v -> putTMVar v r
          writeTVar c.pending (Map.delete rid m)
        Right (Notification "log" v) -> logLine [i|[#{configName cfg}] #{logText v}|]
        Right _ -> logLine [i|backend plugin "#{configName cfg}" sent a request; plugins only answer|]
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
    void (tryPutTMVar c.closed ())


stopConnection :: Connection -> IO ()
stopConnection c = do
  _ <- tryAny (hClose c.stdinH)
  r <- timeout (5 * 1000000) (atomically (readTMVar c.closed))
  when (isNothing r) (terminateProcess c.process)


unavailable :: RpcError
unavailable = RpcError { code = -32001, message = "the backend plugin is unavailable", kind = Just "unavailable" }


------------------------------------------------------------
-- Requests

send :: Connection -> Frame -> IO ()
send c frame = withMVar c.writeLock \_ -> BS.hPut c.stdinH (encodeFrame frame) >> hFlush c.stdinH


-- | A request and its answer, on a connection (no timeout: the caller's).
rawRequest :: Connection -> Text -> Value -> IO (Either RpcError Value)
rawRequest c method params = do
  (rid, v) <- register c
  r <- tryAny (send c (JsonFrame (encodeMessage (Request rid method params))))
  case r of
    Left _  -> pure (Left unavailable)
    Right _ -> atomically (readTMVar v)


register :: Connection -> IO (Int, TMVar (Either RpcError Value))
register c = do
  v <- newEmptyTMVarIO
  rid <- atomically do
    rid <- readTVar c.nextId
    writeTVar c.nextId (rid + 1)
    modifyTVar' c.pending (Map.insert rid v)
    pure rid
  pure (rid, v)


connection :: Plugin -> IO Connection
connection plugin = readTVarIO plugin.conn >>= maybe (throwIO (toNoodleOSError plugin unavailable)) pure


-- | A request; its answer, or the plugin's error as a NoodleOSError.
request :: Plugin -> Text -> Value -> IO Value
request plugin method params = do
  c <- connection plugin
  r <- timeout requestTimeout (rawRequest c method params)
  case r of
    Nothing         -> throwIO (NoodleOSError TargetError [i|backend plugin "#{nameOf plugin}" didn't answer #{method}|])
    Just (Left e)   -> throwIO (toNoodleOSError plugin e)
    Just (Right v)  -> pure v


-- | A request; its answer, or the plugin's error as it sent it (to tell
-- "not found" from other failures). A timeout or a plugin that's down is
-- `unavailable`.
requestEither :: Plugin -> Text -> Value -> IO (Either RpcError Value)
requestEither plugin method params =
  readTVarIO plugin.conn >>= \case
    Nothing -> pure (Left unavailable)
    Just c  -> fromMaybe (Left unavailable) <$> timeout requestTimeout (rawRequest c method params)


-- | A request whose answer is bytes: they arrive on a stream noodleOS numbers
-- (the `stream` param), then the response.
requestRead :: Plugin -> Text -> (Int -> Value) -> ConduitT () ByteString (ResourceT IO) ()
requestRead plugin method params =
  bracketP open close \(c, rid, v, q) -> do
    liftIO (send c (JsonFrame (encodeMessage (Request rid method (params rid)))))
    -- Data until the empty frame, then the answer. The answer may also come
    -- first: an error mid-stream ends the stream.
    let loop = do
          next <- liftIO (timeout streamIdleTimeout (atomically ((Left <$> readTBQueue q) `orElse` (Right <$> readTMVar v))))
          case next of
            Nothing              -> liftIO (throwIO (NoodleOSError TargetError [i|backend plugin "#{nameOf plugin}" stopped sending data|]))
            Just (Left (Just b)) -> yield b >> loop
            Just (Left Nothing)  -> liftIO (answer v)
            Just (Right r)       -> either (liftIO . throwIO . toNoodleOSError plugin) (const (pure ())) r
    loop
  where
    -- The stream is numbered by the request's id: unique on the connection.
    open = do
      c <- connection plugin
      (rid, v) <- register c
      q <- newTBQueueIO 8
      atomically (modifyTVar' c.streams (Map.insert rid q))
      pure (c, rid, v, q)
    close (c, rid, _, _) = atomically do
      modifyTVar' c.streams (Map.delete rid)
      modifyTVar' c.pending (Map.delete rid)
    answer v = do
      r <- timeout requestTimeout (atomically (readTMVar v))
      case r of
        Nothing        -> throwIO (NoodleOSError TargetError [i|backend plugin "#{nameOf plugin}" didn't finish #{method}|])
        Just (Left e)  -> throwIO (toNoodleOSError plugin e)
        Just (Right _) -> pure ()


-- | A request that sends bytes: its data frames follow it, under the write
-- lock, so they're never mixed with other frames; then wait for the answer.
requestWrite :: Plugin -> Text -> (Int -> Value) -> ConduitT () ByteString (ResourceT IO) () -> IO Value
requestWrite plugin method params source = do
  c <- connection plugin
  (rid, v) <- register c
  sent <- tryAny $
    if plugin.manifest.supports.concurrent
      -- Frame by frame: other requests go out between an upload's frames.
      then do
        send c (JsonFrame (encodeMessage (Request rid method (params rid))))
        runConduitRes $ source .| awaitForever \chunk ->
          liftIO $ for_ (pieces chunk) \p -> send c (DataFrame rid p)
        send c (DataFrame rid "")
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
        Nothing         -> throwIO (NoodleOSError TargetError [i|backend plugin "#{nameOf plugin}" didn't answer #{method}|])
        Just (Left e)   -> throwIO (toNoodleOSError plugin e)
        Just (Right x)  -> pure x
  where
    -- At most 1 MiB per frame; an empty chunk would end the stream early.
    pieces b
      | BS.null b = []
      | otherwise = let (a, rest) = BS.splitAt (1024 * 1024) b in a : pieces rest


-- | Remember a target so it's reopened if the plugin restarts.
rememberTarget :: Plugin -> Text -> Value -> IO ()
rememberTarget plugin tid cfg = atomically (modifyTVar' plugin.opened (Map.insert tid cfg))


-- | A plugin's error, in noodleOS's terms; the message is the plugin's, shown to the user.
toNoodleOSError :: Plugin -> RpcError -> NoodleOSError
toNoodleOSError _ e = NoodleOSError kind' (txt_unpack (txt_take 500 e.message))
  where
    kind' = case e.kind of
      Just "not_found"    -> InvalidPath
      Just "exists"       -> FileExists
      Just "invalid_path" -> InvalidPath
      Just "denied"       -> TargetError
      Just "unsupported"  -> TargetError
      Just "unavailable"  -> TargetError
      _                   -> InternalError
