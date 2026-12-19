{-# LANGUAGE TupleSections #-}
-- | The S3 plugin, against an S3 in memory (FakeS3).
module Main (main) where

import Amazonka qualified as AWS
import Amazonka.Auth qualified as Auth
import Control.Concurrent.STM
import Control.Exception (try)
import Data.Aeson (Value(..), object, (.=))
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


data World = World { fake :: Fake, env :: Env }


withWorld :: (World -> IO a) -> IO a
withWorld k = do
  fake <- newFake
  testWithApplication (pure (app fake)) \port -> do
    env <- newEnv
    let discover = at (parseURI ("http://127.0.0.1:" <> show port)) <$> AWS.newEnv (pure . Auth.fromKeys (AWS.AccessKey "ak") (AWS.SecretKey "sk"))
    k World { fake, env = env { discover, cacheFor = 0 } }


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
  r <- try ((plugin w.env Host { changed = \_ -> pure () }).handle call)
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

    it "can't be asked what changed in a bucket with no events queue" do
      withWorld \w -> do
        _ <- open w "photos"
        failsWith w "changes/since" [] `shouldReturn` "unsupported"
