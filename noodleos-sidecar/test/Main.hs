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
testPlugin :: Host -> IORef ByteString -> Plugin
testPlugin host stored = Plugin
  { manifest    = object [ "protocol" .= protocolVersion ]
  , concurrency = 4
  , handle      = \call -> case call.method of
      "echo"  -> pure call.params
      "slow"  -> threadDelay 300000 >> pure (String "slow")
      "read"  -> do
        call.send (BS.replicate (2 * 1024 * 1024 + 5) 7)   -- more than one frame's worth
        pure Null
      "bigRead" -> call.send (BS.replicate (10 * 1024 * 1024) 7) >> pure Null
      "nudge" -> host.changed "t1" >> pure Null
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
  _ <- forkIO (runPluginOn pin pout (\host -> pure (testPlugin host stored)))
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
      -- (It says of itself that it counts bytes by the stream: `window`.)
      recvMessage c `shouldReturn` Response 1 (Right (object [ "protocol" .= protocolVersion, "supports" .= object [ "window" .= True ] ]))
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

  it "sends no more of a read than a window until it's told more was taken, and answers others meanwhile" do
    withPlugin \c _ -> do
      sendRequest c 1 "initialize" (object [ "protocol" .= (1 :: Int), "window" .= True ])
      _ <- recvMessage c
      sendRequest c 40 "bigRead" (object [ "stream" .= (40 :: Int) ])
      let takeFrames n = if n <= 0 then pure () else recvFrame c >>= \case
            DataFrame 40 b -> takeFrames (n - BS.length b)
            other          -> fail (show other)
      -- A window's worth arrives, and then it waits: the next thing it says is the answer to another request.
      takeFrames streamWindow
      sendRequest c 41 "echo" (Number 41)
      recvMessage c `shouldReturn` Response 41 (Right (Number 41))
      -- Told the rest is welcome, it sends it.
      sendFrame c (JsonFrame (encodeMessage (Notification "window" (object [ "stream" .= (40 :: Int), "bytes" .= (16 * 1024 * 1024 :: Int) ]))))
      takeFrames (10 * 1024 * 1024 - streamWindow)
      recvFrame c `shouldReturn` DataFrame 40 ""
      recvMessage c `shouldReturn` Response 40 (Right Null)

  it "says how much of a write it has taken, a megabyte or so at a time" do
    withPlugin \c stored -> do
      sendRequest c 1 "initialize" (object [ "protocol" .= (1 :: Int), "window" .= True ])
      _ <- recvMessage c
      sendRequest c 50 "write" (object [ "stream" .= (50 :: Int) ])
      forM_ (replicate 3 (BS.replicate (512 * 1024) 1) <> [""]) (sendFrame c . DataFrame 50)
      recvMessage c `shouldReturn` Notification "window" (object [ "stream" .= (50 :: Int), "bytes" .= (1024 * 1024 :: Int) ])
      recvMessage c `shouldReturn` Response 50 (Right (Number (3 * 512 * 1024)))
      BS.length <$> readIORef stored `shouldReturn` 3 * 512 * 1024

  it "can say, unasked, that something changed in a target" do
    withPlugin \c _ -> do
      sendRequest c 60 "nudge" Null
      recvMessage c `shouldReturn` Notification "changed" (object [ "target" .= ("t1" :: Text) ])
      recvMessage c `shouldReturn` Response 60 (Right Null)

  it "exceptions become internal errors; unknown methods what the handler says" do
    withPlugin \c _ -> do
      sendRequest c 10 "boom" Null
      recvMessage c >>= \case
        Response 10 (Left e) -> e.kind `shouldBe` Just "internal"
        other -> expectationFailure (show other)
      sendRequest c 11 "nope" Null
      recvMessage c `shouldReturn` Response 11 (Left RpcError { code = -32000, message = "nope", kind = Just "unsupported" })
