-- | What happens in a bucket, as the bucket tells it: its event
-- notifications (objects created and removed), which its owner has sent to
-- an SQS queue, straight or through an SNS topic.
--
-- The queue is in AWS whatever the bucket's endpoint is, in the region its
-- URL says, and read with the same credentials.
module NoodleOS.S3.Events
  ( Batch(..)
  , receive
  , done
  , queueEnv
  , eventKeys
  , foldersAbove
  ) where

import Amazonka qualified as AWS
import Amazonka.SQS qualified as SQS
import Amazonka.SQS.Lens qualified as SQS
import Control.Applicative ((<|>))
import Control.Monad (forM_)
import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson
import Data.ByteString (ByteString)
import Data.Maybe (catMaybes, fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Network.URI.Encode qualified as URI.Encode
import NoodleOS.S3.Optics (set, view)


-- | Some messages from the queue: the keys they're about, and what to hand
-- back to the queue once those are dealt with (`done`).
data Batch = Batch
  { keys     :: [Text]
  , receipts :: [Text]
  }


-- | Wait (up to 20 s) for messages.
receive :: AWS.Env -> Text -> Text -> IO Batch
receive env queue bucket = do
  resp <- AWS.runResourceT (AWS.send env (set SQS.receiveMessage_maxNumberOfMessages (Just 10)
                                           (set SQS.receiveMessage_waitTimeSeconds (Just 20) (SQS.newReceiveMessage queue))))
  let messages = fromMaybe [] (view SQS.receiveMessageResponse_messages resp)
  pure Batch
    { keys     = concatMap (maybe [] (eventKeys bucket . TE.encodeUtf8) . view SQS.message_body) messages
    , receipts = catMaybes (map (view SQS.message_receiptHandle) messages)
    }


-- | These messages are dealt with: the queue needn't send them again.
done :: AWS.Env -> Text -> [Text] -> IO ()
done env queue receipts = forM_ receipts \r -> AWS.runResourceT (AWS.send env (SQS.newDeleteMessage queue r))


-- | Credentials as for the bucket, in the queue's region ("https://sqs.<region>.amazonaws.com/<account>/<name>").
queueEnv :: Text -> IO AWS.Env
queueEnv queue = do
  env <- AWS.newEnv AWS.discover
  pure case T.splitOn "." (snd (T.breakOn "://" queue)) of
    (_ : region : _) | "sqs" `T.isInfixOf` queue -> env { AWS.region = AWS.Region' region }
    _                                            -> env


-- | The keys an S3 event notification is about, in this bucket. The message
-- is S3's own JSON, or that as the `Message` of an SNS notification; keys
-- come URL-encoded, a space as "+". Anything else (the test event S3 sends
-- when notifications are set up, another bucket's) is about none.
eventKeys :: Text -> ByteString -> [Text]
eventKeys bucket body = fromMaybe [] do
  message <- Aeson.decodeStrict body
  Aeson.parseMaybe keysOf message <|> (Aeson.parseMaybe wrapped message >>= Aeson.decodeStrict . TE.encodeUtf8 >>= Aeson.parseMaybe keysOf)
  where
    wrapped = Aeson.withObject "notification" (Aeson..: "Message") :: Aeson.Value -> Aeson.Parser Text
    keysOf = Aeson.withObject "event" \o -> do
      records <- o Aeson..: "Records"
      fmap catMaybes $ mapM (Aeson.withObject "record" \r -> do
        s3   <- r Aeson..: "s3"
        name <- s3 Aeson..: "bucket" >>= (Aeson..: "name")
        key  <- s3 Aeson..: "object" >>= (Aeson..: "key")
        pure if name == bucket then Just (T.pack (URI.Encode.decode (T.unpack (T.replace "+" " " key)))) else Nothing) (records :: [Aeson.Value])


-- | The folders a key is in, from its own up: "a/b/c.txt" is in "/a/b",
-- "/a" and "/". All of them change with it: a key makes the folders above
-- it, and its going can unmake them.
foldersAbove :: Text -> [Text]
foldersAbove key = reverse [ "/" <> T.intercalate "/" up | up <- inits' (init' (filter (not . T.null) (T.splitOn "/" key))) ]
  where
    init' xs = if null xs then [] else init xs
    inits' xs = [ take n xs | n <- [0 .. length xs] ]
