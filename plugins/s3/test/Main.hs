{-# LANGUAGE TupleSections #-}
-- | The S3 plugin, against an S3 in memory (FakeS3).
module Main (main) where

import Amazonka qualified as AWS
import Amazonka.Auth qualified as Auth
import Control.Concurrent.STM
import Control.Exception (try)
import Control.Concurrent (threadDelay)
import Data.Aeson (Value(..), object, withObject, (.:), (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Types (parseMaybe)
import Data.ByteString.Base64 qualified as Base64
import Data.ByteString.Lazy qualified as LBS
import Data.Maybe (fromMaybe)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Network.HTTP.Types (status200, status403, status404)
import Network.Wai (pathInfo, requestHeaders, responseLBS, strictRequestBody)
import System.Environment (setEnv)
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Pair)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.IORef
import Data.List (sort)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import FakeS3
import Network.URI (parseURI)
import Network.Wai.Handler.Warp (testWithApplication)
import NoodleOS.S3.Bucket (at)
import NoodleOS.S3.Events (eventKeys, foldersAbove)
import NoodleOS.S3.Plugin (Env(..), newEnv, plugin)
import NoodleOS.Sidecar.Plugin (Call(..), Host(..), Plugin(..), PluginError(..))
import Test.Hspec


data World = World { fake :: Fake, env :: Env, nudges :: IORef [Text] }


withWorld :: (World -> IO a) -> IO a
withWorld k = do
  fake <- newFake
  testWithApplication (pure (app fake)) \port -> do
    env <- newEnv
    let discover = at (parseURI ("http://127.0.0.1:" <> show port)) <$> AWS.newEnv (pure . Auth.fromKeys (AWS.AccessKey "ak") (AWS.SecretKey "sk"))
    nudges <- newIORef []
    k World { fake, env = env { discover, cacheFor = 0 }, nudges }


-- | A request, as noodleOS would send it; what was sent back as bytes, and its answer.
request :: World -> Text -> [Pair] -> [ByteString] -> IO (Either PluginError Value, ByteString)
request w method params upload = do
  sent   <- newIORef ""
  chunks <- newIORef upload
  let call = Call
        { method
        , params  = object (("target" .= ("t1" :: Text)) : params)
        , send    = \b -> modifyIORef' sent (<> b)
        , receive = atomicModifyIORef' chunks \case
            (c : cs) -> (cs, Just c)
            []       -> ([], Nothing)
        }
  r <- try ((plugin w.env Host { changed = \t -> modifyIORef' w.nudges (t :) }).handle call)
  (r,) <$> readIORef sent

ok :: World -> Text -> [Pair] -> IO Value
ok w m ps = request w m ps [] >>= either (fail . show) pure . fst

failsWith :: World -> Text -> [Pair] -> IO Text
failsWith w m ps = request w m ps [] >>= either (pure . (.kind)) (fail . ("expected an error, got " <>) . show) . fst

open :: World -> Text -> IO (Either PluginError Value)
open w bucket = fst <$> request w "target/open" [ "config" .= object [ "bucket" .= bucket ] ] []

field :: Text -> Value -> Maybe Value
field k = \case
  Object o -> KeyMap.lookup (Key.fromText k) o
  _        -> Nothing

paths :: Value -> [Text]
paths = \case
  Array xs -> sort [ p | x <- foldr (:) [] xs, Just (String p) <- [field "path" x] ]
  _        -> []

path :: Text -> [Pair]
path p = [ "path" .= p ]


main :: IO ()
main = hspec do
  describe "a bucket's event notifications" do
    let event bucket key = "{\"Records\":[{\"eventName\":\"ObjectCreated:Put\",\"s3\":{\"bucket\":{\"name\":\"" <> bucket <> "\"},\"object\":{\"key\":\"" <> key <> "\",\"size\":3}}}]}"
    it "name the keys they're about, decoded; through an SNS topic too" do
      eventKeys "photos" (event "photos" "2026/a+b%2Bc.jpg") `shouldBe` ["2026/a b+c.jpg"]
      eventKeys "photos" "{\"Type\":\"Notification\",\"Message\":\"{\\\"Records\\\":[{\\\"s3\\\":{\\\"bucket\\\":{\\\"name\\\":\\\"photos\\\"},\\\"object\\\":{\\\"key\\\":\\\"x.txt\\\"}}}]}\"}" `shouldBe` ["x.txt"]
    it "are about nothing when they're another bucket's, the test event, or not an event" do
      eventKeys "photos" (event "other" "x.txt")                                   `shouldBe` []
      eventKeys "photos" "{\"Service\":\"Amazon S3\",\"Event\":\"s3:TestEvent\"}"  `shouldBe` []
      eventKeys "photos" "hello"                                                   `shouldBe` []
    it "change every folder a key is in" do
      foldersAbove "a/b/c.txt" `shouldBe` ["/a/b", "/a", "/"]
      foldersAbove "top.txt"   `shouldBe` ["/"]

  describe "the plugin" do
    it "opens a bucket that's there, and says so of one that isn't" do
      withWorld \w -> do
        Right v <- open w "photos"
        field "name" v `shouldBe` Just (String "photos")
        Left e <- open w "nowhere"
        (e.kind, e.message) `shouldBe` ("invalid_path", "There's no bucket by that name")

    it "lists a bucket by folder, however many pages S3 answers in; stats files, folders, and what isn't there" do
      withWorld \w -> do
        _ <- open w "photos"
        paths <$> ok w "list" (path "/") `shouldReturn` ["/2026", "/notes.txt", "/readme.md"]
        paths <$> ok w "list" (path "/2026") `shouldReturn` ["/2026/a.jpg", "/2026/b.jpg", "/2026/trip"]
        (field "type" <$> ok w "stat" (path "/2026/trip")) `shouldReturn` Just (String "dir")
        (field "size" <$> ok w "stat" (path "/notes.txt")) `shouldReturn` Just (Number 10)
        failsWith w "stat" (path "/nope") `shouldReturn` "not_found"
        (field "used" <$> ok w "usage" []) `shouldReturn` Just (Number 26)

    it "reads, whole or a part" do
      withWorld \w -> do
        _ <- open w "photos"
        snd <$> request w "read" (path "/notes.txt") [] `shouldReturn` "0123456789"
        snd <$> request w "read" (path "/notes.txt" <> [ "offset" .= (3 :: Int), "length" .= (4 :: Int) ]) [] `shouldReturn` "3456"
        snd <$> request w "read" (path "/notes.txt" <> [ "offset" .= (7 :: Int) ]) [] `shouldReturn` "789"

    it "writes a small file in one request, a large one in parts" do
      withWorld \w -> do
        _ <- open w "photos"
        _ <- request w "write" (path "/small.txt") ["ab", "c"]
        snd <$> request w "read" (path "/small.txt") [] `shouldReturn` "abc"
        readTVarIO w.fake.parted `shouldReturn` 0
        -- Eleven megabytes, a megabyte at a time: parts of five, five and one.
        let chunk n = BS.replicate (1024 * 1024) n
        (r, _) <- request w "write" (path "/big.bin") (map chunk [1 .. 11])
        either (expectationFailure . show) (const (pure ())) r
        readTVarIO w.fake.parted `shouldReturn` 1
        (Map.lookup "big.bin" <$> readTVarIO w.fake.keys) `shouldReturn` Just (BS.concat (map chunk [1 .. 11]))

    it "makes files, renames, moves and deletes; a bucket has no empty folders" do
      withWorld \w -> do
        _ <- open w "photos"
        _ <- ok w "newFile" (path "/2026/new.txt")
        failsWith w "newFile" (path "/2026/new.txt") `shouldReturn` "exists"
        _ <- ok w "rename" (path "/2026/new.txt" <> [ "name" .= ("named.txt" :: Text) ])
        failsWith w "rename" (path "/2026/named.txt" <> [ "name" .= ("a.jpg" :: Text) ]) `shouldReturn` "exists"
        _ <- ok w "move" [ "moves" .= [[ "/2026/named.txt", "/moved/named.txt" :: Text ]] ]
        paths <$> ok w "list" (path "/moved") `shouldReturn` ["/moved/named.txt"]
        _ <- ok w "delete" (path "/moved/named.txt")
        paths <$> ok w "list" (path "/") `shouldReturn` ["/2026", "/notes.txt", "/readme.md"]
        failsWith w "delete" (path "/") `shouldReturn` "denied"
        failsWith w "newFolder" (path "/empty") `shouldReturn` "unsupported"

    it "can't be asked what changed in a bucket that tells nowhere" do
      withWorld \w -> do
        _ <- open w "photos"
        failsWith w "changes/since" [] `shouldReturn` "unsupported"

  describe "what the bucket tells of" do
    let since w cursor = ok w "changes/since" [ "cursor" .= (cursor :: Maybe Text) ]
        changes v = maybe [] paths (field "changes" v)
        openWith w settings = fst <$> request w "target/open" [ "config" .= object (("bucket" .= ("photos" :: Text)) : settings) ] []
        -- An S3 event as MinIO sends it to a webhook.
        minio :: Text -> Value
        minio key = object [ "EventName" .= ("s3:ObjectCreated:Put" :: Text), "Key" .= ("photos/" <> key)
                           , "Records" .= [ object [ "eventSource" .= ("minio:s3" :: Text), "s3" .= object
                               [ "bucket" .= object [ "name" .= ("photos" :: Text) ], "object" .= object [ "key" .= key ] ] ] ] ]

    it "comes in by webhook, with the token it must have (MinIO, Ceph)" do
      withWorld \w -> do
        setEnv "NOODLEOS_TEST_HOOK" "s3cret"
        Right _ <- openWith w [ "webhook_token_env" .= ("NOODLEOS_TEST_HOOK" :: Text) ]
        failsWith w "webhook" [ "body" .= minio "2026/trip/new.jpg" ] `shouldReturn` "denied"
        failsWith w "webhook" [ "authorization" .= ("Bearer wrong" :: Text), "body" .= minio "2026/trip/new.jpg" ] `shouldReturn` "denied"
        readIORef w.nudges `shouldReturn` []
        _ <- ok w "webhook" [ "authorization" .= ("Bearer s3cret" :: Text), "body" .= minio "2026/trip/new%20one.jpg" ]
        readIORef w.nudges `shouldReturn` ["t1"]
        since w (Just "0") >>= (`shouldBe` ["/", "/2026", "/2026/trip"]) . changes
        since w (Just "1") >>= (`shouldBe` []) . changes

    it "takes no webhook where none was set up" do
      withWorld \w -> do
        _ <- open w "photos"
        failsWith w "webhook" [ "authorization" .= ("Bearer s3cret" :: Text), "body" .= minio "x.txt" ] `shouldReturn` "denied"

    it "is taken from a Cloudflare Queue (R2), however the queue hands the message on, and acknowledged once handed on" do
      withWorld \w -> do
        queued <- newTVarIO []
        acked  <- newTVarIO ([] :: [Text])
        let event key = object [ "account" .= ("acc" :: Text), "bucket" .= ("photos" :: Text), "action" .= ("PutObject" :: Text)
                               , "object" .= object [ "key" .= (key :: Text), "size" .= (3 :: Int) ] ]
            asText = String . TE.decodeUtf8 . LBS.toStrict . Aeson.encode
            cloudflare req respond = do
              body <- strictRequestBody req
              let authorized = lookup "Authorization" (requestHeaders req) == Just "Bearer cf-token"
                  json s = respond . responseLBS s [("Content-Type", "application/json")] . Aeson.encode
              case pathInfo req of
                _ | not authorized -> json status403 (object [ "success" .= False ])
                ["accounts", "acc", "queues", "q1", "messages", "pull"] -> do
                  messages <- atomically (stateTVar queued (, []))
                  json status200 (object [ "success" .= True, "result" .= object [ "messages" .=
                    [ object [ "id" .= n, "lease_id" .= ("lease-" <> T.pack (show n)), "attempts" .= (1 :: Int), "body" .= m ] | (n, m) <- zip [1 :: Int ..] messages ] ] ])
                ["accounts", "acc", "queues", "q1", "messages", "ack"] -> do
                  let leases = fromMaybe [] (Aeson.decode body >>= parseMaybe (withObject "ack" \o -> o .: "acks" >>= mapM (withObject "a" (.: "lease_id"))))
                  atomically (modifyTVar' acked (<> leases))
                  json status200 (object [ "success" .= True ])
                _ -> json status404 (object [ "success" .= False ])
        testWithApplication (pure cloudflare) \port -> do
          setEnv "NOODLEOS_TEST_CF" "cf-token"
          let w' = w { env = w.env { cloudflareApi = "http://127.0.0.1:" <> T.pack (show port) } }
          Right _ <- openWith w' [ "cloudflare_queue" .= ("acc/q1" :: Text), "cloudflare_token_env" .= ("NOODLEOS_TEST_CF" :: Text) ]
          -- As JSON, as text, as text in base64; and one of another bucket's.
          atomically $ writeTVar queued
            [ event "a/one.txt", asText (event "b/two.txt"), String (TE.decodeUtf8 (Base64.encode (LBS.toStrict (Aeson.encode (event "three.txt")))))
            , object [ "bucket" .= ("other" :: Text), "object" .= object [ "key" .= ("c/no.txt" :: Text) ] ] ]
          threadDelay 6500000   -- it had just looked, and found nothing: it looks again in five seconds
          readIORef w.nudges `shouldReturn` ["t1"]
          readTVarIO acked `shouldReturn` []
          since w' (Just "0") >>= (`shouldBe` ["/", "/a", "/b"]) . changes
          sort <$> readTVarIO acked `shouldReturn` ["lease-1", "lease-2", "lease-3", "lease-4"]
          _ <- ok w' "target/close" []
          pure ()

    it "comes from one queue, not two" do
      withWorld \w -> do
        Left e <- openWith w [ "events_queue" .= ("https://sqs.eu-west-1.amazonaws.com/1/q" :: Text), "cloudflare_queue" .= ("acc/q1" :: Text) ]
        e.kind `shouldBe` "invalid_path"
