-- | Write a noodleOS backend plugin in Haskell: give `runPlugin` the handshake
-- answer and a handler, and it does the rest of the protocol
-- (NoodleOS.Sidecar.Protocol): reading frames, answering each request in its own
-- thread, streaming file contents both ways, and turning exceptions into errors
-- noodleOS shows.
--
-- > main = runPlugin Plugin
-- >   { manifest    = object [ "protocol" .= protocolVersion, "label" .= ("My storage" :: Text), ... ]
-- >   , handle      = \call -> case call.method of
-- >       "stat" -> ...
-- >       other  -> failWith "unsupported" ("unknown method " <> other)
-- >   , concurrency = 8
-- >   }
module NoodleOS.Sidecar.Plugin
  ( Plugin(..)
  , Call(..)
  , PluginError(..)
  , Host(..)
  , failWith
  , runPlugin
  , runPluginWith
  , runPluginOn
  ) where

import Control.Concurrent (forkIO, newMVar, withMVar, newQSem, signalQSem, waitQSem)
import Control.Concurrent.STM (TBQueue, atomically, check, newTBQueueIO, readTBQueue, writeTBQueue, newTVarIO, readTVar, readTVarIO, modifyTVar')
import Control.Exception (Exception, SomeException, bracket_, displayException, finally, fromException, throwIO, try)
import Control.Monad (unless, void, when)
import Data.Aeson (Value(..), object, (.=))
import Data.Foldable (for_)
import Data.IORef (atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.Maybe (isNothing)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import NoodleOS.Sidecar.Protocol
import System.Exit (exitFailure)
import System.IO (Handle, BufferMode(..), hFlush, hPutStrLn, hSetBinaryMode, hSetBuffering, stderr, stdin, stdout)


data Plugin = Plugin
  { manifest    :: Value               -- ^ the answer to `initialize`
  , handle      :: Call -> IO Value    -- ^ every other request; throw `PluginError` to refuse
  , concurrency :: Int                 -- ^ requests handled at once (writes aside)
  }


-- | A request from noodleOS.
data Call = Call
  { method  :: Text
  , params  :: Value
  , send    :: ByteString -> IO ()          -- ^ `read`, `zip`: bytes of the answer, in order
  , receive :: IO (Maybe ByteString)        -- ^ `write`: the next bytes of the file; Nothing at its end
  }


-- | An error noodleOS shows the user. `kind` is one of not_found, exists,
-- invalid_path, denied, unsupported, unavailable, internal.
data PluginError = PluginError
  { kind    :: Text
  , message :: Text
  } deriving Show

instance Exception PluginError


failWith :: Text -> Text -> IO a
failWith kind message = throwIO PluginError { kind, message }


-- | What a plugin can say to noodleOS unasked.
data Host = Host
  { -- | Something changed in this target (its id), behind noodleOS's back:
    -- noodleOS asks `changes/since` at once, not at its next turn.
    changed :: Text -> IO ()
  }


runPlugin :: Plugin -> IO ()
runPlugin = runPluginWith stdin stdout


runPluginWith :: Handle -> Handle -> Plugin -> IO ()
runPluginWith input output plugin = runPluginOn input output (\_ -> pure plugin)


-- | Serve requests read from the first handle, answering on the second, until
-- the input ends (noodleOS closed it: time to go).
--
-- Bytes flow by the stream: each side may have `streamWindow` bytes of a
-- stream on their way that the other hasn't taken, and is told (`window`)
-- as they're taken. So a slow reader of one file holds up that file alone,
-- never the frames of other requests behind it.
runPluginOn :: Handle -> Handle -> (Host -> IO Plugin) -> IO ()
runPluginOn input output makePlugin = do
  hSetBinaryMode input True
  hSetBinaryMode output True
  hSetBuffering output (BlockBuffering Nothing)
  outLock <- newMVar ()
  streams <- newTVarIO (Map.empty :: Map.Map Int (TBQueue (Maybe ByteString)))
  -- Bytes that may still be sent on each stream going out; and whether
  -- noodleOS counts them at all (an older one doesn't, and isn't held to it).
  credits <- newTVarIO (Map.empty :: Map.Map Int Int)
  windows <- newIORef False
  let emit frame = withMVar outLock \_ -> BS.hPut output (encodeFrame frame) >> hFlush output
      respond rid r = emit (JsonFrame (encodeMessage (Response rid r)))
      tell method params = emit (JsonFrame (encodeMessage (Notification method params)))
  plugin <- makePlugin Host { changed = \target -> tell "changed" (object [ "target" .= target ]) }
  slots  <- newQSem (max 1 plugin.concurrency)
  let

      -- One request, in its own thread.
      serve rid method params = do
        let stream   = streamOf params
            incoming = method == "write"
        counted <- readIORef windows
        queue <- case stream of
          Just s | incoming -> do
            -- With a window, what's waiting is bounded in bytes, not frames.
            q <- newTBQueueIO (if counted then 65536 else 8)
            atomically (modifyTVar' streams (Map.insert s q))
            pure (Just q)
          _ -> pure Nothing
        case stream of
          Just s | not incoming -> atomically (modifyTVar' credits (Map.insert s streamWindow))
          _ -> pure ()
        ended <- newIORef (isNothing queue)
        taken <- newIORef (0 :: Int)
        let next = case queue of
              Nothing -> pure Nothing
              Just q  -> readIORef ended >>= \case
                True  -> pure Nothing
                False -> do
                  chunk <- atomically (readTBQueue q)
                  when (isNothing chunk) (writeIORef ended True)
                  -- Say what's been taken, a good piece at a time: more may come.
                  for_ chunk \bytes -> when counted do
                    n <- atomicModifyIORef' taken (\t -> let t' = t + BS.length bytes in if t' >= windowStep then (0, t') else (t', 0))
                    when (n > 0) (for_ stream \s -> tell "window" (object [ "stream" .= s, "bytes" .= n ]))
                  pure chunk
            drain = next >>= maybe (pure ()) (const drain)
            -- Waits while noodleOS has a window's worth it hasn't taken.
            sendOn s bytes = do
              when counted $ atomically do
                left <- Map.findWithDefault 0 s <$> readTVar credits
                check (left > 0)
                modifyTVar' credits (Map.insert s (left - BS.length bytes))
              emit (DataFrame s bytes)
        let call = Call
              { method, params
              , send = \bytes -> case stream of
                  Just s | not incoming -> mapM_ (sendOn s) (pieces bytes)
                  _ -> failWith "internal" (method <> " has no stream to send on")
              , receive = next
              }
            limited = if incoming then id else bracket_ (waitQSem slots) (signalQSem slots)
            answer = case method of
              "initialize" -> do
                writeIORef windows (flagOf "window" params)
                pure (windowed plugin.manifest)
              -- noodleOS asking whether the plugin is there: answered at once, however busy.
              "ping"       -> pure Null
              _            -> limited (plugin.handle call)
        void $ forkIO do
          r <- try answer
          -- The rest of the file still arrives after a failed write: take it, so
          -- noodleOS isn't left blocked sending it.
          drain `finally` for_ stream \s -> atomically do
            modifyTVar' streams (Map.delete s)
            modifyTVar' credits (Map.delete s)
          case r of
            Right v -> do
              case stream of
                Just s | not incoming -> emit (DataFrame s "")
                _ -> pure ()
              respond rid (Right v)
            -- An error mid-read goes without the empty frame: the bytes so far aren't the file.
            Left e -> respond rid (Left (toRpcError e))

      loop buf = case decodeFrame buf of
        Left e -> do
          hPutStrLn stderr ("noodleos-sidecar: " <> T.unpack e)
          exitFailure
        Right (Just (frame, rest)) -> route frame >> loop rest
        Right Nothing -> do
          more <- BS.hGetSome input 65536
          unless (BS.null more) (loop (buf <> more))

      route = \case
        DataFrame s bytes -> do
          q <- Map.lookup s <$> readTVarIO streams
          -- Blocks while the writer is behind: noodleOS's pipe pushes back.
          mapM_ (\q' -> atomically (writeTBQueue q' (if BS.null bytes then Nothing else Just bytes))) q
        JsonFrame body -> case messageFromJSON body of
          Right (Request rid method params) -> serve rid method params
          -- noodleOS took this much more of a stream we're sending.
          Right (Notification "window" v) | Just s <- streamOf v, Just (Number n) <- fieldOf "bytes" v ->
            atomically (modifyTVar' credits (Map.adjust (+ truncate n) s))
          Right _                           -> pure ()   -- other notifications, responses: nothing to do
          Left e -> hPutStrLn stderr ("noodleos-sidecar: ignored a message: " <> T.unpack e)

  loop ""
  where
    streamOf v = case fieldOf "stream" v of
      Just (Number n) -> Just (truncate n)
      _               -> Nothing

    fieldOf k = \case
      Object o -> KeyMap.lookup k o
      _        -> Nothing

    flagOf k v = fieldOf k v == Just (Bool True)

    -- The handshake's answer, saying this plugin counts bytes by the stream.
    windowed = \case
      Object o -> Object (KeyMap.insert "supports" (case KeyMap.lookup "supports" o of
        Just (Object s) -> Object (KeyMap.insert "window" (Bool True) s)
        _               -> object [ "window" .= True ]) o)
      v -> v

    -- Frames of at most 1 MiB; an empty piece would end the stream early.
    pieces bytes
      | BS.null bytes = []
      | otherwise     = let (a, b) = BS.splitAt (1024 * 1024) bytes in a : pieces b

    toRpcError :: SomeException -> RpcError
    toRpcError e = case fromException e of
      Just (PluginError k m) -> RpcError { code = -32000, message = T.take 2000 m, kind = Just k }
      Nothing                -> RpcError { code = -32603, message = T.take 2000 (T.pack (displayException e)), kind = Just "internal" }
