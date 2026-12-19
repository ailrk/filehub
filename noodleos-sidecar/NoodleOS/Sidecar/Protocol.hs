{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE NamedFieldPuns #-}
-- | The backend plugin protocol (README: "Backend plugins"): frames and
-- JSON-RPC messages. Pure, and on its own (the `noodleos-sidecar` library), so
-- a plugin written in Haskell can use it with nothing else of noodleOS's.
--
-- A frame is headers, a blank line and a body, as in LSP:
--
-- > Content-Length: 83
-- > Content-Type: application/json
-- >
-- > {"jsonrpc":"2.0","id":7,"method":"list","params":{...}}
--
-- JSON bodies are JSON-RPC 2.0 messages; file contents travel in binary frames
-- (Content-Type: application/octet-stream) with a `Stream` header, ending with
-- an empty one.
module NoodleOS.Sidecar.Protocol
  ( -- * Frames
    Frame(..)
  , encodeFrame
  , decodeFrame
  , maxJsonBody
  , maxDataBody
    -- * Messages
  , Message(..)
  , RpcError(..)
  , encodeMessage
  , messageFromJSON
  , protocolVersion
  , streamWindow
  , windowStep
  ) where

import Data.Aeson ((.=), (.:), (.:?), Value(..), object)
import Data.Aeson qualified as Aeson
import Data.Aeson.Types (parseEither, withObject)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as LBS
import Data.Char (isDigit, isSpace, toLower)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.Encoding.Error qualified as TE


protocolVersion :: Int
protocolVersion = 1


-- | How many bytes of a stream may be on their way, sent and not yet taken
-- by the other side; and how many are taken before saying so (`window`).
streamWindow, windowStep :: Int
streamWindow = 4 * 1024 * 1024
windowStep   = 1024 * 1024


------------------------------------------------------------
-- Frames

data Frame
  = JsonFrame ByteString           -- ^ a JSON-RPC message, encoded
  | DataFrame Int ByteString       -- ^ bytes of a stream; empty ends the stream
  deriving (Show, Eq)


-- | Bodies are bounded, so a plugin can't make noodleOS hold anything huge.
maxJsonBody, maxDataBody :: Int
maxJsonBody = 4 * 1024 * 1024
maxDataBody = 8 * 1024 * 1024


encodeFrame :: Frame -> ByteString
encodeFrame = \case
  JsonFrame body -> headers (BS.length body) "application/json" [] <> body
  DataFrame stream body -> headers (BS.length body) "application/octet-stream" [("Stream", BC.pack (show stream))] <> body
  where
    headers n ty extra = mconcat
      [ k <> ": " <> v <> "\r\n" | (k, v) <- ("Content-Length", BC.pack (show n)) : ("Content-Type", ty) : extra ]
      <> "\r\n"


-- | The first frame of `buf`, and what follows it; Right Nothing while it's
-- incomplete. Headers are case-insensitive; unknown ones are ignored.
decodeFrame :: ByteString -> Either Text (Maybe (Frame, ByteString))
decodeFrame buf =
  case BS.breakSubstring "\r\n\r\n" buf of
    (_, rest) | BS.null rest -> if BS.length buf > 8192 then Left "frame headers too long" else Right Nothing
    (headBlock, rest) -> do
      let body0   = BS.drop 4 rest
          headers = Map.fromList [ (BC.map toLower (BC.strip k), BC.strip (BS.drop 1 v))
                                 | line <- BS.split 10 (BC.filter (/= '\r') headBlock)
                                 , not (BS.null line)
                                 , let (k, v) = BC.break (== ':') line ]
      len <- maybe (Left "frame without Content-Length") number (Map.lookup "content-length" headers)
      let ty = maybe "application/json" (BC.takeWhile (\c -> c /= ';' && not (isSpace c))) (Map.lookup "content-type" headers)
      if | ty == "application/json" && len > maxJsonBody -> Left "JSON frame too large"
         | ty == "application/octet-stream" && len > maxDataBody -> Left "data frame too large"
         | BS.length body0 < len -> Right Nothing
         | otherwise -> do
             let (body, after) = BS.splitAt len body0
             frame <- case ty of
               "application/json"         -> Right (JsonFrame body)
               "application/octet-stream" -> do
                 stream <- maybe (Left "data frame without Stream") number (Map.lookup "stream" headers)
                 Right (DataFrame stream body)
               other -> Left ("unknown Content-Type: " <> decodeText other)
             Right (Just (frame, after))
  where
    number s
      | not (BS.null s), BC.all isDigit s, BS.length s < 10 = Right (read (BC.unpack s))
      | otherwise = Left ("not a number: " <> decodeText (BS.take 20 s))


------------------------------------------------------------
-- Messages

data Message
  = Request Int Text Value                  -- ^ id, method, params
  | Notification Text Value                 -- ^ method, params
  | Response Int (Either RpcError Value)    -- ^ id, result
  deriving (Show, Eq)


-- | A JSON-RPC error. `kind` (from `data.kind`) says what went wrong in
-- noodleOS's terms: not_found, exists, invalid_path, denied, unsupported,
-- unavailable, internal.
data RpcError = RpcError
  { code    :: Int
  , message :: Text
  , kind    :: Maybe Text
  } deriving (Show, Eq)


encodeMessage :: Message -> ByteString
encodeMessage = LBS.toStrict . Aeson.encode . \case
  Request rid m p   -> object [ "jsonrpc" .= ("2.0" :: Text), "id" .= rid, "method" .= m, "params" .= p ]
  Notification m p -> object [ "jsonrpc" .= ("2.0" :: Text), "method" .= m, "params" .= p ]
  Response rid (Right r) -> object [ "jsonrpc" .= ("2.0" :: Text), "id" .= rid, "result" .= r ]
  Response rid (Left e)  -> object
    [ "jsonrpc" .= ("2.0" :: Text), "id" .= rid
    , "error" .= object ([ "code" .= e.code, "message" .= e.message ] <> [ "data" .= object [ "kind" .= k ] | Just k <- [e.kind] ]) ]


messageFromJSON :: ByteString -> Either Text Message
messageFromJSON body = do
  v <- first T.pack (Aeson.eitherDecodeStrict body)
  first T.pack (parseEither parser v)
  where
    parser = withObject "message" \o -> do
      mId     <- o .:? "id"
      mMethod <- o .:? "method"
      case (mId, mMethod) of
        (Just rid, Just m)  -> Request rid m <$> (fromMaybe Null <$> o .:? "params")
        (Nothing, Just m) -> Notification m <$> (fromMaybe Null <$> o .:? "params")
        (Just rid, Nothing) -> do
          mErr <- o .:? "error"
          case mErr of
            Just e  -> Response rid . Left <$> rpcError e
            Nothing -> Response rid . Right <$> (fromMaybe Null <$> o .:? "result")
        (Nothing, Nothing) -> fail "neither a request nor a response"
    rpcError = withObject "error" \e -> do
      code    <- e .: "code"
      message <- e .: "message"
      kind    <- (e .:? "data") >>= maybe (pure Nothing) (withObject "data" (.:? "kind"))
      pure RpcError { code, message, kind }


decodeText :: ByteString -> Text
decodeText = TE.decodeUtf8With TE.lenientDecode
