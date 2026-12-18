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
  , failWith
  , runPlugin
  , runPluginWith
  ) where

import Control.Concurrent (forkIO, newMVar, withMVar, newQSem, signalQSem, waitQSem)
import Control.Concurrent.STM (TBQueue, atomically, newTBQueueIO, readTBQueue, writeTBQueue, newTVarIO, readTVarIO, modifyTVar')
import Control.Exception (Exception, SomeException, bracket_, displayException, finally, fromException, throwIO, try)
import Control.Monad (unless, void, when)
import Data.Aeson (Value(..))
import Data.IORef (newIORef, readIORef, writeIORef)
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


runPlugin :: Plugin -> IO ()
runPlugin = runPluginWith stdin stdout


-- | Serve requests read from the first handle, answering on the second, until
-- the input ends (noodleOS closed it: time to go).
runPluginWith :: Handle -> Handle -> Plugin -> IO ()
runPluginWith input output plugin = do
  hSetBinaryMode input True
  hSetBinaryMode output True
  hSetBuffering output (BlockBuffering Nothing)
  outLock <- newMVar ()
  slots   <- newQSem (max 1 plugin.concurrency)
  streams <- newTVarIO (Map.empty :: Map.Map Int (TBQueue (Maybe ByteString)))
  let emit frame = withMVar outLock \_ -> BS.hPut output (encodeFrame frame) >> hFlush output
      respond rid r = emit (JsonFrame (encodeMessage (Response rid r)))

      -- One request, in its own thread.
      serve rid method params = do
        let stream   = streamOf params
            incoming = method == "write"
        queue <- case stream of
          Just s | incoming -> do
            q <- newTBQueueIO 8
            atomically (modifyTVar' streams (Map.insert s q))
            pure (Just q)
          _ -> pure Nothing
        ended <- newIORef (isNothing queue)
        let next = case queue of
              Nothing -> pure Nothing
              Just q  -> readIORef ended >>= \case
                True  -> pure Nothing
                False -> do
                  chunk <- atomically (readTBQueue q)
                  when (isNothing chunk) (writeIORef ended True)
                  pure chunk
            drain = next >>= maybe (pure ()) (const drain)
        let call = Call
              { method, params
              , send = \bytes -> case stream of
                  Just s | not incoming -> mapM_ (emit . DataFrame s) (pieces bytes)
                  _ -> failWith "internal" (method <> " has no stream to send on")
              , receive = next
              }
            limited = if incoming then id else bracket_ (waitQSem slots) (signalQSem slots)
            answer = case method of
              "initialize" -> pure plugin.manifest
              -- noodleOS asking whether the plugin is there: answered at once, however busy.
              "ping"       -> pure Null
              _            -> limited (plugin.handle call)
        void $ forkIO do
          r <- try answer
          -- The rest of the file still arrives after a failed write: take it, so
          -- noodleOS isn't left blocked sending it.
          drain `finally` mapM_ (\s -> atomically (modifyTVar' streams (Map.delete s))) (if incoming then stream else Nothing)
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
          Right _                           -> pure ()   -- notifications, responses: nothing to do
          Left e -> hPutStrLn stderr ("noodleos-sidecar: ignored a message: " <> T.unpack e)

  loop ""
  where
    streamOf = \case
      Object o | Just (Number n) <- KeyMap.lookup "stream" o -> Just (truncate n)
      _ -> Nothing

    -- Frames of at most 1 MiB; an empty piece would end the stream early.
    pieces bytes
      | BS.null bytes = []
      | otherwise     = let (a, b) = BS.splitAt (1024 * 1024) bytes in a : pieces b

    toRpcError :: SomeException -> RpcError
    toRpcError e = case fromException e of
      Just (PluginError k m) -> RpcError { code = -32000, message = T.take 2000 m, kind = Just k }
      Nothing                -> RpcError { code = -32603, message = T.take 2000 (T.pack (displayException e)), kind = Just "internal" }
