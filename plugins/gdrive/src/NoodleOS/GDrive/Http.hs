-- | Calls to Google's APIs: authenticated, retried when Google says to wait
-- (429, 5xx, rate limits) or the network drops, and failures turned into
-- errors noodleOS shows (NoodleOS.Sidecar.Plugin.PluginError).
module NoodleOS.GDrive.Http
  ( Api(..)
  , Query
  , Body(..)
  , call
  , callJSON
  , callStream
  , callStreamN
  , driveError
  , retryable
  , backoff
  , decodeOr
  ) where

import Control.Concurrent (QSem, threadDelay, signalQSem, waitQSem)
import Control.Exception (bracket_, throwIO, try)
import Data.Aeson (FromJSON, Value, (.:), (.:?), withObject)
import Data.Aeson qualified as Aeson
import Data.Aeson.Types (Parser, parseMaybe)
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as LBS
import Control.Monad (unless)
import Data.IORef (atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import NoodleOS.Sidecar.Plugin (PluginError(..), failWith)
import Network.HTTP.Client
import Network.HTTP.Types (HeaderName, Method, Status(..), hAuthorization, hContentType, renderQuery)
import System.IO (hPutStrLn, stderr)


data Api = Api
  { manager :: Manager
  , base    :: String        -- ^ https://www.googleapis.com
  , token   :: IO Text       -- ^ a current access token
  , forget  :: IO ()         -- ^ the token was refused: get a new one next time
  , slots   :: QSem          -- ^ calls in flight at once
  }


type Query = [(ByteString, Maybe ByteString)]

data Body = NoBody | JsonBody Value | RawBody ByteString ByteString   -- ^ content type, bytes


-- | A call, its body read in full.
call :: Api -> Method -> String -> Query -> Body -> IO LBS.ByteString
call api method path query body =
  callStream api method path query body [] \resp -> LBS.fromChunks <$> brConsume (responseBody resp)


callJSON :: FromJSON a => Api -> Method -> String -> Query -> Body -> IO a
callJSON api method path query body = call api method path query body >>= decodeOr "Google Drive answered oddly"


decodeOr :: FromJSON a => Text -> LBS.ByteString -> IO a
decodeOr what bytes = either (\e -> failWith "internal" (what <> ": " <> T.pack e)) pure (Aeson.eitherDecode bytes)


-- | A call whose answer is read as it arrives. `path` is under `base`, or a
-- whole URL. A call is tried again only until its answer starts being read:
-- after that, a failure is the caller's (the bytes may be half sent).
callStream :: Api -> Method -> String -> Query -> Body -> [(HeaderName, ByteString)] -> (Response BodyReader -> IO a) -> IO a
callStream = callStreamN 5


-- | `callStream`, tried at most `tries` times (an expired token aside).
callStreamN :: Int -> Api -> Method -> String -> Query -> Body -> [(HeaderName, ByteString)] -> (Response BodyReader -> IO a) -> IO a
callStreamN tries api method path query body headers k = go (0 :: Int) False
  where
    url | take 4 path == "http" = path
        | otherwise             = api.base <> path

    go attempt refreshed = do
      tok <- api.token
      req0 <- parseRequest url
      let (bodyHeaders, reqBody) = case body of
            NoBody         -> ([], RequestBodyBS "")
            JsonBody v     -> ([(hContentType, "application/json; charset=UTF-8")], RequestBodyLBS (Aeson.encode v))
            RawBody ty bs  -> ([(hContentType, ty)], RequestBodyBS bs)
          req = req0
            { method
            , queryString     = renderQuery True query
            , requestHeaders  = (hAuthorization, "Bearer " <> TE.encodeUtf8 tok) : bodyHeaders <> headers
            , requestBody     = reqBody
            , responseTimeout = responseTimeoutMicro (120 * 1000000)
            }
      started <- newIORef False
      -- A slot is held until the answer starts, not while its body is read:
      -- long downloads mustn't keep every other call waiting.
      released <- newIORef False
      let release = atomicModifyIORef' released (True,) >>= \was -> unless was (signalQSem api.slots)
      r <- try $ bracket_ (waitQSem api.slots) release $ withResponse req api.manager \resp -> do
        let code = statusCode (responseStatus resp)
        if code < 300 || code == 308
          then writeIORef started True >> release >> Right <$> k resp
          else Left . (code,) . LBS.fromChunks <$> brConsume (responseBody resp)
      case r of
        Right (Right a) -> pure a
        Right (Left (401, _)) | not refreshed -> api.forget >> go attempt True
        Right (Left (code, bytes))
          | retryable code bytes && attempt + 1 < tries -> do
              -- Said in the log: this is why a call can take long.
              hPutStrLn stderr ("Google said to wait (" <> show code <> "): trying " <> show method <> " again in " <> show (2 ^ attempt :: Int) <> " s")
              backoff attempt >> go (attempt + 1) refreshed
          | otherwise -> throwIO (driveError code bytes)
        Left (e :: HttpException) -> do
          wasStarted <- readIORef started
          if not wasStarted && attempt + 1 < tries
            then hPutStrLn stderr ("retrying after " <> show method <> " failed: " <> shortError e) >> backoff attempt >> go (attempt + 1) refreshed
            else failWith "unavailable" ("can't reach Google Drive: " <> T.pack (shortError e))




-- | Google says to try again: too many requests, a hiccup on its side.
retryable :: Int -> LBS.ByteString -> Bool
retryable code bytes =
  code == 429 || code >= 500 || (code == 403 && reason bytes `elem` [Just "rateLimitExceeded", Just "userRateLimitExceeded"])


-- | Exponential, from 1 s.
backoff :: Int -> IO ()
backoff attempt = threadDelay (1000000 * 2 ^ attempt)


-- | What Drive's error means for noodleOS.
driveError :: Int -> LBS.ByteString -> PluginError
driveError code bytes = PluginError { kind, message = "Google Drive: " <> msg }
  where
    msg = fromMaybe (T.pack ("error " <> show code)) (errorMessage bytes)
    kind = case (code, reason bytes) of
      (_, Just "exportSizeLimitExceeded") -> "unsupported"
      (400, _) -> "invalid_path"
      (401, _) -> "denied"
      (403, _) -> "denied"
      (404, _) -> "not_found"
      (409, _) -> "exists"
      (c, _) | c == 429 || c >= 500 -> "unavailable"
      _ -> "internal"


errorField :: (Aeson.Object -> Parser a) -> LBS.ByteString -> Maybe a
errorField p bytes = Aeson.decode bytes >>= parseMaybe (withObject "error" \o -> o .: "error" >>= withObject "error" p)

errorMessage :: LBS.ByteString -> Maybe Text
errorMessage = errorField (.: "message")

reason :: LBS.ByteString -> Maybe Text
reason = (>>= id) . errorField \e -> do
  errs <- fromMaybe [] <$> e .:? "errors"
  case errs of
    (x : _) -> withObject "error" (.:? "reason") x
    []      -> pure Nothing


shortError :: HttpException -> String
shortError = \case
  HttpExceptionRequest _ c -> take 300 (show c)
  InvalidUrlException u why -> "bad URL " <> u <> ": " <> why
