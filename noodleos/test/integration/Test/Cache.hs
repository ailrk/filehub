module Test.Cache (spec) where

import NoodleOS.Prelude
import Test.Hspec
import NoodleOS.Monad (runNoodleOS, NoodleOS)
import Util.Env (defaultEnv)
import Cache.Key (mkCacheKey, SomeCacheKey(..))
import Control.Service.Cache (MonadCache(..))
import NoodleOS.Env (Env)
import UnliftIO.Concurrent (threadDelay)


withEnv :: SpecWith Env -> Spec
withEnv = around (bracket defaultEnv (\_ -> pure ()))


testNoodleOS :: Env -> NoodleOS () -> Expectation
testNoodleOS env action = do
  res <- runNoodleOS env action
  case res of
    Left err -> expectationFailure (show err)
    Right () -> pure ()


spec :: Spec
spec = do
  describe "Cache" $ withEnv $ do
    it "returns Nothing for a missing key" \env ->
      testNoodleOS env do
        let key = mkCacheKey @Int ["foo"]
        result <- cacheLookup key
        liftIO $ result `shouldBe` Nothing

    it "makes the value retrievable via cacheLookup" \env -> do
      testNoodleOS env do
        let key = mkCacheKey @Int ["foo"]
        cacheInsert key [] Nothing (42 :: Int)
        result <- cacheLookup key
        liftIO $ result `shouldBe` Just 42

    it "removes the value so cacheLookup returns Nothing" \env -> do
      testNoodleOS env $ do
        let key = mkCacheKey @Int ["foo"]
        cacheInsert key [] Nothing (42 :: Int)
        cacheDelete (SomeCacheKey key)
        result <- cacheLookup key
        liftIO $ result `shouldBe` Nothing

    it "clears all entries so cacheLookup returns Nothing" \env -> do
      testNoodleOS env $ do
        let key = mkCacheKey @Int ["foo"]
        cacheInsert key [] Nothing (99 :: Int)
        cacheFlush
        result <- cacheLookup key
        liftIO $ result `shouldBe` Nothing

    it "cache value correctly" \env -> do
      testNoodleOS env $ do
        let key = mkCacheKey @Int ["foo"]
        -- Initially cache is empty
        r1 <- cacheLookup key
        liftIO (r1 `shouldBe` Nothing)

    it "cache expire correctly" \env -> do
      testNoodleOS env $ do
        let key = mkCacheKey @Int ["expire"]
        -- Insert value with TTL of 0.1 seconds
        cacheInsert key [] (Just 0.1) (123 :: Int)

        -- Immediately exists
        r1 <- cacheLookup key
        liftIO (r1 `shouldBe` Just 123)

        -- Wait for 150ms, longer than TTL
        liftIO $ threadDelay (150 * 1000)

        -- Should have expired
        r2 <- cacheLookup key
        liftIO (r2 `shouldBe` Nothing)


  describe "CacheKey" do
    it "same segments produce equal keys" do
      mkCacheKey @Int ["foo", "bar"] `shouldBe` mkCacheKey @Int ["foo", "bar"]

    it "different segment values produce different keys" do
      mkCacheKey @Int ["foo"] `shouldNotBe` mkCacheKey @Int ["bar"]

    it "segment order matters" do
      mkCacheKey @Int ["a", "b"] `shouldNotBe` mkCacheKey @Int ["b", "a"]

    it "extra segment produces a different key" do
      mkCacheKey @Int ["foo"] `shouldNotBe` mkCacheKey @Int ["foo", "bar"]

    it "empty list and single-empty-segment produce the same key" do
      -- Both collapse to an empty ByteString — documented edge case
      mkCacheKey @Int [] `shouldBe` mkCacheKey @Int [""]
