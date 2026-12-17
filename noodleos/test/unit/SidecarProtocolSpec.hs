{-# LANGUAGE LambdaCase #-}
module SidecarProtocolSpec (spec) where

import NoodleOS.Prelude
import Data.Aeson (Value(..))
import Data.ByteString qualified as BS
import Data.Either (isLeft)
import NoodleOS.Sidecar.Protocol
import NoodleOS.Sidecar.Shapes
import Test.Hspec
import Test.QuickCheck


spec :: Spec
spec = describe "NoodleOS.Sidecar.Protocol" do
  it "frames survive encode and decode, however the bytes arrive (split or merged)" do
    property $ \(Frames fs) (Positive chunk) ->
      decodeAll (chunksOf chunk (mconcat (map encodeFrame fs))) === Right fs

  it "an incomplete frame waits for more" do
    let bytes = encodeFrame (JsonFrame "{\"a\":1}")
    forM_ [0 .. BS.length bytes - 1] \n ->
      decodeFrame (BS.take n bytes) `shouldBe` Right Nothing

  it "headers are case-insensitive, unknown ones ignored" do
    decodeFrame "content-length: 2\r\nX-Other: y\r\nCONTENT-TYPE: application/json; charset=utf-8\r\n\r\n{}"
      `shouldBe` Right (Just (JsonFrame "{}", ""))

  it "refuses frames that are too large, malformed, or of an unknown type" do
    let big = "Content-Length: " <> txt_encode (txt_show (maxDataBody + 1)) <> "\r\nContent-Type: application/octet-stream\r\nStream: 1\r\n\r\n"
    isLeft (decodeFrame big) `shouldBe` True
    isLeft (decodeFrame "Content-Type: application/json\r\n\r\n{}") `shouldBe` True
    isLeft (decodeFrame "Content-Length: x\r\n\r\n{}") `shouldBe` True
    isLeft (decodeFrame "Content-Length: 2\r\nContent-Type: text/html\r\n\r\n<>") `shouldBe` True
    isLeft (decodeFrame "Content-Length: 2\r\nContent-Type: application/octet-stream\r\n\r\nab") `shouldBe` True
    isLeft (decodeFrame (BS.replicate 9000 65)) `shouldBe` True

  it "messages survive encode and decode" do
    let msgs =
          [ Request 1 "list" (Object mempty)
          , Notification "log" (String "hi")
          , Response 2 (Right Null)
          , Response 3 (Left RpcError { code = -32000, message = "no such file", kind = Just "not_found" })
          , Response 4 (Left RpcError { code = -32601, message = "method not found", kind = Nothing })
          ]
    forM_ msgs \m -> messageFromJSON (encodeMessage m) `shouldBe` Right m

  it "a FileInfo survives to JSON and back" do
    let json = "{\"path\":\"/a/b.txt\",\"type\":\"file\",\"size\":3,\"mime\":\"text/plain\",\"link\":\"none\",\"mtime\":\"2026-12-16T10:00:00Z\"}"
    case messageFromJSON ("{\"jsonrpc\":\"2.0\",\"id\":1,\"result\":" <> json <> "}") of
      Right (Response _ (Right v)) -> ((fileInfoToJSON <$> fileInfoFromJSON v) >>= fileInfoFromJSON) `shouldBe` fileInfoFromJSON v
      other -> expectationFailure (show other)
    isLeft (fileInfoFromJSON (Object mempty)) `shouldBe` True
  where
    decodeAll :: [ByteString] -> Either Text [Frame]
    decodeAll = go "" []
      where
        go buf acc (c : cs) = drain (buf <> c) acc >>= \(buf', acc') -> go buf' acc' cs
        go buf acc []       = if BS.null buf then Right (reverse acc) else Left "left over bytes"
        drain buf acc = decodeFrame buf >>= \case
          Nothing         -> Right (buf, acc)
          Just (f, rest)  -> drain rest (f : acc)

    chunksOf n bs
      | BS.null bs = []
      | otherwise  = let (a, b) = BS.splitAt n bs in a : chunksOf n b


newtype Frames = Frames [Frame] deriving Show

instance Arbitrary Frames where
  arbitrary = Frames <$> listOf frame
    where
      frame = oneof
        [ JsonFrame . BS.pack <$> listOf (elements (map (fromIntegral . fromEnum) ("{}[]\":,abc \r\n" :: String)))
        , DataFrame <$> choose (0, 99999) <*> (BS.pack <$> listOf arbitrary)
        ]
