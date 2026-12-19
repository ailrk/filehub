-- | What happens in a bucket, as the bucket tells it: its event
-- notifications (objects created and removed), which its owner has sent
-- somewhere this can take them from.
--
-- Where that is differs by who runs the bucket, so a `Source` is all the
-- rest of the plugin knows: something to take batches of changed keys from,
-- and to tell when they're dealt with. There are two:
--
--   * `sqs`: an SQS queue, for a bucket on AWS (straight, or through an SNS topic);
--   * `cloudflare`: a Cloudflare Queue with a pull consumer, for a bucket on R2.
--
-- A bucket that sends its events to an address instead (MinIO, Ceph) has
-- them come in as a webhook (see the plugin's `webhook`), read with `eventKeys`.
module NoodleOS.S3.Events
  ( Source(..)
  , Batch(..)
  , sqs
  , cloudflare
  , eventKeys
  , foldersAbove
  ) where

import Amazonka qualified as AWS
import Amazonka.SQS qualified as SQS
import Amazonka.SQS.Lens qualified as SQS
import Control.Applicative ((<|>))
import Control.Concurrent (threadDelay)
import Control.Monad (forM_, unless, when)
import Data.Aeson ((.:), (.:?), (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson
import Data.ByteString (ByteString)
import Data.ByteString.Base64 qualified as Base64
import Data.Maybe (catMaybes, fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Network.HTTP.Client (Manager, RequestBody(..), httpLbs, method, parseRequest, requestBody, requestHeaders, responseBody, responseStatus)
import Network.HTTP.Types (statusCode)
import Network.URI.Encode qualified as URI.Encode
import NoodleOS.S3.Optics (set, view)
import NoodleOS.Sidecar.Plugin (failWith)


-- | Where a bucket's events are taken from.
data Source = Source
  { receive :: IO Batch          -- ^ wait a while for some
  , done    :: [Text] -> IO ()   -- ^ these (a batch's `receipts`) are dealt with: they needn't be sent again
  }


-- | Some events: the keys they're about, and what to hand back once those are dealt with.
data Batch = Batch
  { keys     :: [Text]
  , receipts :: [Text]
  }


-- | An SQS queue (its URL). It's in AWS whatever the bucket's endpoint is,
-- in the region its URL says ("https://sqs.<region>.amazonaws.com/<account>/<name>"),
-- and read with the same credentials as the bucket.
sqs :: Text -> Text -> IO Source
sqs queue bucket = do
  discovered <- AWS.newEnv AWS.discover
  let env = case T.splitOn "." (snd (T.breakOn "://" queue)) of
        (_ : region : _) | "sqs" `T.isInfixOf` queue -> discovered { AWS.region = AWS.Region' region }
        _                                            -> discovered
  pure Source
    { receive = do
        -- Waits up to 20 s for messages.
        resp <- AWS.runResourceT (AWS.send env (set SQS.receiveMessage_maxNumberOfMessages (Just 10)
                                                 (set SQS.receiveMessage_waitTimeSeconds (Just 20) (SQS.newReceiveMessage queue))))
        let messages = fromMaybe [] (view SQS.receiveMessageResponse_messages resp)
        pure Batch
          { keys     = concatMap (maybe [] (eventKeys bucket . TE.encodeUtf8) . view SQS.message_body) messages
          , receipts = catMaybes (map (view SQS.message_receiptHandle) messages)
          }
    , done = \receipts -> forM_ receipts \r -> AWS.runResourceT (AWS.send env (SQS.newDeleteMessage queue r))
    }


-- | A Cloudflare Queue with an HTTP pull consumer, which an R2 bucket's
-- event notifications are sent to: "<account id>/<queue id>", read with an
-- API token that may pull from and acknowledge on the queue. `api` is
-- Cloudflare's ("https://api.cloudflare.com/client/v4").
--
-- A pull answers at once, with or without messages; so an empty one is
-- followed by a short wait.
cloudflare :: Manager -> Text -> Text -> Text -> Text -> Source
cloudflare manager api queue token bucket = Source
  { receive = do
      answer <- post "pull" (Aeson.object [ "batch_size" .= (100 :: Int), "visibility_timeout_ms" .= (60000 :: Int) ])
      messages <- either (failWith "internal" . ("Cloudflare's answer to a pull couldn't be read: " <>) . T.pack) pure
        (Aeson.parseEither (Aeson.withObject "answer" \o -> o .: "result" >>= Aeson.withObject "result" \r -> fromMaybe [] <$> r .:? "messages") answer)
      when (null messages) (threadDelay (5 * 1000000))
      pure Batch
        { keys     = concat [ r2Keys bucket body | m <- messages, Just body <- [Aeson.parseMaybe (Aeson.withObject "message" (.: "body")) m] ]
        , receipts = catMaybes [ Aeson.parseMaybe (Aeson.withObject "message" (.: "lease_id")) m | m <- messages ]
        }
  , done = \receipts -> unless (null receipts) do
      _ <- post "ack" (Aeson.object [ "acks" .= [ Aeson.object [ "lease_id" .= r ] | r <- receipts ] ])
      pure ()
  }
  where
    post :: Text -> Aeson.Value -> IO Aeson.Value
    post what body = do
      let (account, queueId) = fmap (T.drop 1) (T.breakOn "/" queue)
      req  <- parseRequest (T.unpack (api <> "/accounts/" <> account <> "/queues/" <> queueId <> "/messages/" <> what))
      resp <- httpLbs req { method = "POST", requestBody = RequestBodyLBS (Aeson.encode body)
                          , requestHeaders = [ ("Authorization", "Bearer " <> TE.encodeUtf8 token), ("Content-Type", "application/json") ] } manager
      case statusCode (responseStatus resp) of
        200 -> maybe (failWith "internal" "Cloudflare answered with something that isn't JSON") pure (Aeson.decode (responseBody resp))
        s | s `elem` [401, 403] -> failWith "denied" "Cloudflare refused the token: it must be allowed to read from the queue"
        404 -> failWith "invalid_path" "Cloudflare knows no such queue: it's given as <account id>/<queue id>"
        s   -> failWith "unavailable" ("Cloudflare answered " <> T.pack (show s))


-- | The key an R2 event notification is about, if it's this bucket's. The
-- message is R2's own JSON (`bucket`, `object.key`, `action`): given as it
-- is, or as text, or as text in base64, depending on how the queue hands
-- messages on.
r2Keys :: Text -> Aeson.Value -> [Text]
r2Keys bucket = \case
  Aeson.String text -> fromMaybe [] (viaJSON (TE.encodeUtf8 text) <|> (either (const Nothing) Just (Base64.decode (TE.encodeUtf8 text)) >>= viaJSON))
  event             -> fromMaybe [] (Aeson.parseMaybe key event)
  where
    viaJSON bytes = Aeson.decodeStrict bytes >>= Aeson.parseMaybe key
    key = Aeson.withObject "event" \o -> do
      name <- o .: "bucket"
      k    <- o .: "object" >>= (.: "key")
      pure [ k | name == bucket ]


-- | The keys an S3 event notification is about, in this bucket. The message
-- is S3's own JSON (MinIO's and Ceph's are the same), or that as the
-- `Message` of an SNS notification; keys come URL-encoded, a space as "+".
-- Anything else (the test event S3 sends when notifications are set up,
-- another bucket's) is about none.
eventKeys :: Text -> ByteString -> [Text]
eventKeys bucket body = fromMaybe [] do
  message <- Aeson.decodeStrict body
  Aeson.parseMaybe keysOf message <|> (Aeson.parseMaybe wrapped message >>= Aeson.decodeStrict . TE.encodeUtf8 >>= Aeson.parseMaybe keysOf)
  where
    wrapped = Aeson.withObject "notification" (.: "Message") :: Aeson.Value -> Aeson.Parser Text
    keysOf = Aeson.withObject "event" \o -> do
      records <- o .: "Records"
      fmap catMaybes $ mapM (Aeson.withObject "record" \r -> do
        s3   <- r .: "s3"
        name <- s3 .: "bucket" >>= (.: "name")
        key  <- s3 .: "object" >>= (.: "key")
        pure if name == bucket then Just (T.pack (URI.Encode.decode (T.unpack (T.replace "+" " " key)))) else Nothing) (records :: [Aeson.Value])


-- | The folders a key is in, from its own up: "a/b/c.txt" is in "/a/b",
-- "/a" and "/". All of them change with it: a key makes the folders above
-- it, and its going can unmake them.
foldersAbove :: Text -> [Text]
foldersAbove key = reverse [ "/" <> T.intercalate "/" up | up <- inits' (init' (filter (not . T.null) (T.splitOn "/" key))) ]
  where
    init' xs = if null xs then [] else init xs
    inits' xs = [ take n xs | n <- [0 .. length xs] ]
