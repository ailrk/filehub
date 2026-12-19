{-# LANGUAGE TupleSections #-}
-- | The WebDAV plugin, against a WebDAV server in memory (FakeDav).
module Main (main) where

import Control.Concurrent (threadDelay)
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
import Data.Text qualified as T
import FakeDav
import Network.Wai.Handler.Warp (testWithApplication)
import NoodleOS.Sidecar.Plugin (Call(..), Host(..), Plugin(..), PluginError(..))
import NoodleOS.WebDAV.Dav (normalize, parseMultistatus, pathOf, urlOf, Entry(..))
import NoodleOS.WebDAV.Plugin (Env(..), newEnv, plugin)
import Test.Hspec


data World = World { fake :: Fake, env :: Env, url :: Text, nudges :: IORef [Text] }


withWorld :: (World -> IO a) -> IO a
withWorld k = do
  fake <- newFake
  testWithApplication (pure (app fake)) \port -> do
    env    <- (\e -> e { cacheFor = 0 }) <$> newEnv
    nudges <- newIORef []
    k World { fake, env, url = "http://127.0.0.1:" <> T.pack (show port) <> "/dav", nudges }


-- | A request, as noodleOS would send it; what was sent back as bytes, and its answer.
request :: World -> Text -> [Pair] -> [ByteString] -> IO (Either PluginError Value, ByteString)
request w method params upload = do
  sent   <- newIORef ""
  chunks <- newIORef upload
  let host = Host { changed = \t -> modifyIORef' w.nudges (t :) }
      call = Call
        { method
        , params  = object (("target" .= ("t1" :: Text)) : params)
        , send    = \b -> modifyIORef' sent (<> b)
        , receive = atomicModifyIORef' chunks \case
            (c : cs) -> (cs, Just c)
            []       -> ([], Nothing)
        }
  r <- try ((plugin w.env host).handle call)
  (r,) <$> readIORef sent

ok :: World -> Text -> [Pair] -> IO Value
ok w m ps = request w m ps [] >>= either (fail . show) pure . fst

failsWith :: World -> Text -> [Pair] -> IO Text
failsWith w m ps = request w m ps [] >>= either (pure . (.kind)) (fail . ("expected an error, got " <>) . show) . fst

open :: World -> IO Value
open w = ok w "target/open" [ "config" .= object [ "url" .= w.url ] ]

field :: Text -> Value -> Maybe Value
field k = \case
  Object o -> KeyMap.lookup (Key.fromText k) o
  _        -> Nothing

paths :: Value -> [Text]
paths = \case
  Array xs -> sort [ p | x <- foldr (:) [] xs, Just (String p) <- [field "path" x] ]
  _        -> []

at :: Text -> [Pair]
at p = [ "path" .= p ]


main :: IO ()
main = hspec do
  describe "paths and answers" do
    let base = "https://cloud.example.com/remote.php/dav/files/me"
    it "puts a path under the target's URL, one encoded segment at a time, and reads an href back" do
      urlOf base "/"               `shouldBe` base <> "/"
      urlOf base "/Photos/a b.jpg" `shouldBe` base <> "/Photos/a%20b.jpg"
      urlOf base "/100%/#1?"       `shouldBe` base <> "/100%25/%231%3F"
      pathOf base (base <> "/Photos/a%20b.jpg")      `shouldBe` "/Photos/a b.jpg"
      pathOf base "/remote.php/dav/files/me/Photos/" `shouldBe` "/Photos"
      pathOf base "/remote.php/dav/files/me/"        `shouldBe` "/"
      normalize "a//b/" `shouldBe` "/a/b"

    it "takes a folder's ETag for a validator only from a server that has its own file ids" do
      let answer props missing = "<?xml version=\"1.0\"?><d:multistatus xmlns:d=\"DAV:\" xmlns:oc=\"http://owncloud.org/ns\">\
            \<d:response><d:href>/remote.php/dav/files/me/</d:href>\
            \<d:propstat><d:prop><d:resourcetype><d:collection/></d:resourcetype>" <> props <> "</d:prop><d:status>HTTP/1.1 200 OK</d:status></d:propstat>\
            \<d:propstat><d:prop>" <> missing <> "</d:prop><d:status>HTTP/1.1 404 Not Found</d:status></d:propstat></d:response></d:multistatus>"
          validatorOf = fmap (map (.validator)) . parseMultistatus base
      validatorOf (answer "<d:getetag>\"65f0\"</d:getetag><oc:fileid>42</oc:fileid>" "") `shouldBe` Right [Just "\"65f0\""]
      validatorOf (answer "<d:getetag>\"abc\"</d:getetag>" "<oc:fileid/>")               `shouldBe` Right [Nothing]
      validatorOf (answer "" "<d:getetag/><oc:fileid/>")                                 `shouldBe` Right [Nothing]

  describe "the plugin" do
    it "opens a folder that's there, and says why it can't open one that isn't, or with the wrong login" do
      withWorld \w -> do
        open w >>= (`shouldBe` Just (String "dav")) . field "name"
        request w "target/open" [ "config" .= object [ "url" .= (w.url <> "/nowhere") ] ] [] >>= \case
          (Left e, _) -> e.kind `shouldBe` "invalid_path"
          other       -> expectationFailure (show (fst other))
        atomically (writeTVar w.fake.password (Just "secret"))
        request w "target/open" [ "config" .= object [ "url" .= w.url, "username" .= ("me" :: Text) ] ] [] >>= \case
          (Left e, _) -> (e.kind, T.isInfixOf "refused the login" e.message) `shouldBe` ("denied", True)
          other       -> expectationFailure (show (fst other))

    it "lists and stats; reads, whole or a part" do
      withWorld \w -> do
        _ <- open w
        paths <$> ok w "list" (at "/") `shouldReturn` ["/docs", "/top.txt"]
        paths <$> ok w "list" (at "/docs") `shouldReturn` ["/docs/a.txt", "/docs/deep"]
        (field "type" <$> ok w "stat" (at "/docs")) `shouldReturn` Just (String "dir")
        (field "size" <$> ok w "stat" (at "/top.txt")) `shouldReturn` Just (Number 10)
        failsWith w "stat" (at "/nope") `shouldReturn` "not_found"
        snd <$> request w "read" (at "/top.txt") [] `shouldReturn` "0123456789"
        snd <$> request w "read" (at "/top.txt" <> [ "offset" .= (3 :: Int), "length" .= (4 :: Int) ]) [] `shouldReturn` "3456"

    it "writes, makes, renames, moves and deletes" do
      withWorld \w -> do
        _ <- open w
        (r, _) <- request w "write" (at "/new.bin" <> [ "size" .= (6 :: Int) ]) ["abc", "def"]
        either (expectationFailure . show) (const (pure ())) r
        snd <$> request w "read" (at "/new.bin") [] `shouldReturn` "abcdef"
        -- Without its size: sent in chunks.
        _ <- request w "write" (at "/chunked.bin") ["xy", "z"]
        snd <$> request w "read" (at "/chunked.bin") [] `shouldReturn` "xyz"
        _ <- ok w "newFile" (at "/empty.txt")
        failsWith w "newFile" (at "/empty.txt") `shouldReturn` "exists"
        _ <- ok w "newFolder" (at "/made")
        failsWith w "newFolder" (at "/made") `shouldReturn` "exists"
        _ <- ok w "rename" (at "/empty.txt" <> [ "name" .= ("named.txt" :: Text) ])
        _ <- ok w "move" [ "moves" .= [[ "/named.txt", "/made/named.txt" :: Text ]] ]
        failsWith w "move" [ "moves" .= [[ "/top.txt", "/new.bin" :: Text ]] ] `shouldReturn` "exists"
        paths <$> ok w "list" (at "/made") `shouldReturn` ["/made/named.txt"]
        _ <- ok w "delete" (at "/made")
        paths <$> ok w "list" (at "/") `shouldReturn` ["/chunked.bin", "/docs", "/new.bin", "/top.txt"]
        failsWith w "delete" (at "/") `shouldReturn` "denied"

  describe "what others change on the server" do
    let since w cursor = ok w "changes/since" [ "cursor" .= (cursor :: Maybe Text) ]
        changes v = case field "changes" v of
          Just x -> paths x
          _      -> []
        -- As noodleOS walks a target: every folder listed.
        walk w = mapM_ (ok w "list" . at) ["/", "/docs", "/docs/deep"]
        settle = threadDelay 200000

    it "can't be asked of a server whose folders have no validators" do
      withWorld \w -> do
        _ <- open w
        failsWith w "changes/since" [] `shouldReturn` "unsupported"

    it "is found by going down only where a validator moved, and noodleOS is nudged to ask" do
      withWorld \w -> do
        atomically (writeTVar w.fake.validators True)
        _ <- open w
        v0 <- since w Nothing
        changes v0 `shouldBe` []
        walk w
        -- Nothing changed: nothing to tell, the first look or the next.
        since w (Just "0") >>= (`shouldBe` []) . changes
        settle
        since w (Just "1") >>= (`shouldBe` []) . changes
        settle
        readIORef w.nudges `shouldReturn` []
        -- A file deep down, from elsewhere: the folders on the way to it.
        elsewhere w.fake (Map.insert "/docs/deep/new.txt" (Just "n"))
        _ <- since w (Just "2")
        settle
        readIORef w.nudges `shouldReturn` ["t1"]
        since w (Just "3") >>= (`shouldBe` ["/", "/docs", "/docs/deep"]) . changes
        -- noodleOS lists them; after that there's nothing more to tell.
        walk w
        settle
        since w (Just "4") >>= (`shouldBe` []) . changes
        settle
        since w (Just "5") >>= (`shouldBe` []) . changes

    it "costs one request when nothing changed" do
      withWorld \w -> do
        atomically (writeTVar w.fake.validators True)
        _ <- open w
        _ <- since w Nothing
        walk w
        -- Two looks: the first finds every folder as noodleOS listed it, the second trusts that.
        _ <- since w (Just "0") >> settle
        _ <- since w (Just "1") >> settle
        before <- readTVarIO w.fake.asked
        _ <- since w (Just "2") >> settle
        after <- readTVarIO w.fake.asked
        (after - before) `shouldBe` 1

    it "tells of every folder it has no record of noodleOS listing (after the plugin started again, say)" do
      withWorld \w -> do
        atomically (writeTVar w.fake.validators True)
        _ <- open w
        _ <- since w (Just "7") >> settle
        since w (Just "8") >>= (`shouldBe` ["/", "/docs", "/docs/deep"]) . changes
