-- | The plugin runtime, driven over pipes the way noodleOS drives a plugin.
module Main (main) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Monad (forM_)
import Data.Aeson (Value(..), object, (.=))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.IORef
import Data.Text (Text)
import NoodleOS.Sidecar.Plugin
import NoodleOS.Sidecar.Protocol
import System.IO (Handle, hClose, hFlush)
import System.Process (createPipe)
import Test.Hspec


-- | A plugin that echoes, streams and stores; it remembers what was written.
testPlugin :: IORef ByteString -> Plugin
testPlugin stored = Plugin
  { manifest    = object [ "protocol" .= protocolVersion ]
  , concurrency = 4
  , handle      = \call -> case call.method of
      "echo"  -> pure call.params
      "slow"  -> threadDelay 300000 >> pure (String "slow")
      "read"  -> do
        call.send (BS.replicate (2 * 1024 * 1024 + 5) 7)   -- more than one frame's worth
        pure Null
      "readFail" -> call.send "partial" >> failWith "unavailable" "lost the connection"
      "write" -> do
        let go acc = call.receive >>= maybe (pure acc) (go . (acc <>))
        bytes <- go ""
        writeIORef stored bytes
        pure (Number (fromIntegral (BS.length bytes)))
      "writeFail" -> failWith "denied" "no writing here"
      "boom"  -> error "a bug"
      other   -> failWith "unsupported" other
  }


data Conn = Conn { toPlugin :: Handle, fromPlugin :: Handle, buffer :: IORef ByteString }


withPlugin :: (Conn -> IORef ByteString -> IO a) -> IO a
withPlugin k = do
  (pin, toP)   <- createPipe
  (fromP, pout) <- createPipe
  stored <- newIORef ""
  _ <- forkIO (runPluginWith pin pout (testPlugin stored))
  buf <- newIORef ""
  r <- k (Conn toP fromP buf) stored
  hClose toP
  pure r


sendFrame :: Conn -> Frame -> IO ()
sendFrame c f = BS.hPut c.toPlugin (encodeFrame f) >> hFlush c.toPlugin

sendRequest :: Conn -> Int -> Text -> Value -> IO ()
sendRequest c rid m p = sendFrame c (JsonFrame (encodeMessage (Request rid m p)))

recvFrame :: Conn -> IO Frame
recvFrame c = do
  buf <- readIORef c.buffer
  case decodeFrame buf of
    Right (Just (f, rest)) -> writeIORef c.buffer rest >> pure f
    Right Nothing -> do
      more <- BS.hGetSome c.fromPlugin 65536
      if BS.null more then fail "the plugin closed its output" else writeIORef c.buffer (buf <> more) >> recvFrame c
    Left e -> fail (show e)

recvMessage :: Conn -> IO Message
recvMessage c = recvFrame c >>= \case
  JsonFrame b -> either (fail . show) pure (messageFromJSON b)
  other       -> fail ("expected a message, got " <> show other)


main :: IO ()
main = hspec $ describe "NoodleOS.Sidecar.Plugin" do
  it "answers the handshake with the manifest, and requests with the handler" do
    withPlugin \c _ -> do
      sendRequest c 1 "initialize" (object [ "protocol" .= (1 :: Int) ])
      recvMessage c `shouldReturn` Response 1 (Right (object [ "protocol" .= protocolVersion ]))
      sendRequest c 2 "echo" (String "hi")
      recvMessage c `shouldReturn` Response 2 (Right (String "hi"))

  it "answers requests at once: a slow one doesn't hold up the rest" do
    withPlugin \c _ -> do
      sendRequest c 1 "slow" Null
      sendRequest c 2 "echo" (Number 2)
      recvMessage c `shouldReturn` Response 2 (Right (Number 2))
      recvMessage c `shouldReturn` Response 1 (Right (String "slow"))

  it "streams a read as frames of at most 1 MiB, then an empty one, then the answer" do
    withPlugin \c _ -> do
      sendRequest c 5 "read" (object [ "stream" .= (5 :: Int) ])
      let collect acc = recvFrame c >>= \case
            DataFrame 5 "" -> pure acc
            DataFrame 5 b  -> (BS.length b `shouldSatisfy` (<= 1024 * 1024)) >> collect (acc <> b)
            other          -> fail (show other)
      bytes <- collect ""
      bytes `shouldBe` BS.replicate (2 * 1024 * 1024 + 5) 7
      recvMessage c `shouldReturn` Response 5 (Right Null)

  it "a read that fails sends the error without ending the stream" do
    withPlugin \c _ -> do
      sendRequest c 6 "readFail" (object [ "stream" .= (6 :: Int) ])
      recvFrame c `shouldReturn` DataFrame 6 "partial"
      recvMessage c `shouldReturn` Response 6 (Left RpcError { code = -32000, message = "lost the connection", kind = Just "unavailable" })

  it "a write receives the frames that follow it, up to the empty one" do
    withPlugin \c stored -> do
      sendRequest c 7 "write" (object [ "stream" .= (7 :: Int) ])
      forM_ ["ab", "cd", "e", ""] (sendFrame c . DataFrame 7)
      recvMessage c `shouldReturn` Response 7 (Right (Number 5))
      readIORef stored `shouldReturn` "abcde"

  it "another request is answered in the middle of a write's frames" do
    withPlugin \c stored -> do
      sendRequest c 20 "write" (object [ "stream" .= (20 :: Int) ])
      sendFrame c (DataFrame 20 "ab")
      sendRequest c 21 "echo" (Number 21)
      recvMessage c `shouldReturn` Response 21 (Right (Number 21))
      forM_ ["cd", ""] (sendFrame c . DataFrame 20)
      recvMessage c `shouldReturn` Response 20 (Right (Number 4))
      readIORef stored `shouldReturn` "abcd"

  it "a write refused at once still takes its data, so the next request is answered" do
    withPlugin \c _ -> do
      sendRequest c 8 "writeFail" (object [ "stream" .= (8 :: Int) ])
      forM_ (replicate 50 (BS.replicate 100000 1) <> [""]) (sendFrame c . DataFrame 8)
      sendRequest c 9 "echo" (Number 9)
      recvMessage c `shouldReturn` Response 8 (Left RpcError { code = -32000, message = "no writing here", kind = Just "denied" })
      recvMessage c `shouldReturn` Response 9 (Right (Number 9))

  it "exceptions become internal errors; unknown methods what the handler says" do
    withPlugin \c _ -> do
      sendRequest c 10 "boom" Null
      recvMessage c >>= \case
        Response 10 (Left e) -> e.kind `shouldBe` Just "internal"
        other -> expectationFailure (show other)
      sendRequest c 11 "nope" Null
      recvMessage c `shouldReturn` Response 11 (Left RpcError { code = -32000, message = "nope", kind = Just "unsupported" })
