module Test.Api.Settings (spec) where

import NoodleOS.Prelude
import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as LB
import NoodleOS.Server qualified as NoodleOS
import Network.HTTP.Types (methodDelete, methodGet, methodPost, methodPut)
import Network.HTTP.Types.Header (hContentType, hCookie, hSetCookie)
import Network.Wai.Test (SResponse (..))
import Test.Hspec
import Test.Hspec.Wai hiding (pending)
import System.Directory (createDirectoryIfMissing)
import Util.Env (defaultEnv, withAdmins)


spec :: Spec
spec = with (NoodleOS.application <$> patchedEnv) $ do
  describe "JavaScript plugins in Settings" do
    it "are saved from the code an editor opened, kept as versions, and deleted, whatever their name" do
      cookie <- login
      -- "a/b?c#d%": each of these would break a URL built by pasting the name in.
      _ <- send cookie methodPost "/settings/js-plugins" "name=a%2Fb%3Fc%23d%25&source=one()"
      panel <- simpleBody <$> request methodGet "/settings" [(hCookie, cookie)] ""
      let after attr = BC.takeWhile (/= '"') . B.drop (B.length attr) . snd . B.breakSubstring attr . LB.toStrict
          plugin      = "/settings/js-plugins/a%2Fb%3Fc%23d%25"
          versionsUrl = after "hx-get=\"" panel
          saveJson base source = request methodPut plugin [(hCookie, cookie), (hContentType, "application/json")]
            (LB.fromStrict ("{\"base\":\"" <> base <> "\",\"source\":\"" <> source <> "\"}"))
          get path = request methodGet path [(hCookie, cookie)] ""
      liftIO $ versionsUrl `shouldBe` (plugin <> "/versions")
      -- The card names the code by its hash, and that hash fetches it.
      let first = after "data-hash=\"" panel
      liftIO $ B.length first `shouldBe` 64
      opened <- get (plugin <> "/versions/" <> first)
      liftIO $ simpleBody opened `shouldBe` "one()"
      -- Saved from the code that was opened; from code it no longer is, refused.
      saved <- saveJson first "two()"
      liftIO $ simpleStatus saved `shouldBe` toEnum 200
      let second = after "\"hash\":\"" (simpleBody saved)
      stale <- saveJson first "three()"
      liftIO $ simpleStatus stale `shouldBe` toEnum 409
      -- Both are versions, the new one first; the old one restored is the plugin's code again.
      listed <- LB.toStrict . simpleBody <$> get versionsUrl
      liftIO $ (B.breakSubstring second listed, B.isInfixOf first listed) `shouldSatisfy` \((before, _), hasFirst) ->
        hasFirst && not (first `B.isInfixOf` before)
      restored <- send cookie methodPost (plugin <> "/versions/" <> first) ""
      liftIO $ after "data-hash=\"" (simpleBody restored) `shouldBe` first

      deleted <- send cookie methodDelete plugin ""
      liftIO $ ("a/b?c#d%" `B.isInfixOf` LB.toStrict (simpleBody deleted)) `shouldBe` False

    it "refuses a name that loads as the same plugin as another" do
      cookie <- login
      _ <- send cookie methodPost "/settings/js-plugins" "name=My+Plugin&source=one()"
      res <- send cookie methodPost "/settings/js-plugins" "name=my-plugin&source=two()"
      liftIO $ ("already exists" `B.isInfixOf` LB.toStrict (simpleBody res)) `shouldBe` True

  describe "Targets in Settings" do
    it "are made by the backend the form names, and refused for an unknown one" do
      cookie <- login
      liftIO $ createDirectoryIfMissing True "/tmp/noodleos-added-target"
      added <- send cookie methodPost "/settings/targets" "type=fs&root=%2Ftmp%2Fnoodleos-added-target"
      liftIO $ simpleStatus added `shouldBe` toEnum 200
      liftIO $ ("fs: /tmp/noodleos-added-target" `B.isInfixOf` LB.toStrict (simpleBody added)) `shouldBe` True
      unknown <- send cookie methodPost "/settings/targets" "type=ftp&host=example.com"
      liftIO $ simpleStatus unknown `shouldBe` toEnum 400

    it "are refused when they can't be reached, saying why" do
      cookie <- login
      missing <- send cookie methodPost "/settings/targets" "type=fs&root=%2Ftmp%2Fnoodleos-no-such-folder"
      liftIO $ simpleStatus missing `shouldBe` toEnum 400
      liftIO $ ("Can't reach that storage" `B.isInfixOf` LB.toStrict (simpleBody missing)) `shouldBe` True
  where
    patchedEnv = defaultEnv >>= withAdmins [("paul", "123")]

    send cookie method path = request method path [(hCookie, cookie), (hContentType, "application/x-www-form-urlencoded")]

    -- Log in and return the session and auth cookies as a Cookie header.
    login = do
      res <- request methodPost "/login" [(hContentType, "application/x-www-form-urlencoded")] "username=paul&password=123"
      let cookies = [ BC.takeWhile (/= ';') v | (h, v) <- simpleHeaders res, h == hSetCookie ]
      pure (BC.intercalate "; " cookies)
