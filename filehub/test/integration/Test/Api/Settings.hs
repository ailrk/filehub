module Test.Api.Settings (spec) where

import Filehub.Prelude
import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as LB
import Filehub.Auth.Simple (createSimpleAuthUserDB)
import Filehub.Auth.Types (UserRecord (..), SimpleAuthUserDB(..), Username(..), authIdFromText)
import Filehub.Env (Env (..))
import Filehub.Server qualified as Filehub
import Network.HTTP.Types (methodDelete, methodGet, methodPost, methodPut)
import Network.HTTP.Types.Header (hContentType, hCookie, hSetCookie)
import Network.Wai.Test (SResponse (..))
import Test.Hspec
import Test.Hspec.Wai hiding (pending)
import System.Directory (createDirectoryIfMissing)
import Util.Env (defaultEnv)


spec :: Spec
spec = with (Filehub.application <$> patchedEnv) $ do
  describe "JavaScript plugins in Settings" do
    it "can be edited and deleted whatever their name" do
      cookie <- login
      -- "a/b?c#d%": each of these would break a URL built by pasting the name in.
      _ <- send cookie methodPost "/settings/js-plugins" "name=a%2Fb%3Fc%23d%25&source=one()"
      panel <- simpleBody <$> request methodGet "/settings" [(hCookie, cookie)] ""
      let url attr = BC.takeWhile (/= '"') . B.drop (B.length attr) . snd $ B.breakSubstring attr (LB.toStrict panel)
          putUrl = url "hx-put=\""
          deleteUrl = url "hx-delete=\"/settings/js-plugins/"
      liftIO $ putUrl `shouldSatisfy` ("/settings/js-plugins/" `B.isPrefixOf`)

      edited <- send cookie methodPut putUrl "name=a%2Fb%3Fc%23d%25&source=two()"
      liftIO $ simpleStatus edited `shouldBe` toEnum 200
      after <- simpleBody <$> request methodGet "/settings" [(hCookie, cookie)] ""
      liftIO $ ("two()" `B.isInfixOf` LB.toStrict after) `shouldBe` True

      deleted <- send cookie methodDelete ("/settings/js-plugins/" <> deleteUrl) ""
      liftIO $ ("a/b?c#d%" `B.isInfixOf` LB.toStrict (simpleBody deleted)) `shouldBe` False

    it "refuses a name that loads as the same plugin as another" do
      cookie <- login
      _ <- send cookie methodPost "/settings/js-plugins" "name=My+Plugin&source=one()"
      res <- send cookie methodPost "/settings/js-plugins" "name=my-plugin&source=two()"
      liftIO $ ("already exists" `B.isInfixOf` LB.toStrict (simpleBody res)) `shouldBe` True

  describe "Targets in Settings" do
    it "are made by the backend the form names, and refused for an unknown one" do
      cookie <- login
      liftIO $ createDirectoryIfMissing True "/tmp/filehub-added-target"
      added <- send cookie methodPost "/settings/targets" "type=fs&root=%2Ftmp%2Ffilehub-added-target"
      liftIO $ simpleStatus added `shouldBe` toEnum 200
      liftIO $ ("fs: /tmp/filehub-added-target" `B.isInfixOf` LB.toStrict (simpleBody added)) `shouldBe` True
      unknown <- send cookie methodPost "/settings/targets" "type=ftp&host=example.com"
      liftIO $ simpleStatus unknown `shouldBe` toEnum 400

    it "are refused when they can't be reached, saying why" do
      cookie <- login
      missing <- send cookie methodPost "/settings/targets" "type=fs&root=%2Ftmp%2Ffilehub-no-such-folder"
      liftIO $ simpleStatus missing `shouldBe` toEnum 400
      liftIO $ ("Can't reach that target" `B.isInfixOf` LB.toStrict (simpleBody missing)) `shouldBe` True
  where
    patchedEnv = do
      env <- defaultEnv
      userDB <- createSimpleAuthUserDB [UserRecord "paul" "123"]
      let SimpleAuthUserDB names = userDB
      pure env { simpleAuthUserDB = userDB, configAdmins = set_fromList [ authIdFromText n | Username n <- map_keys names ] }

    send cookie method path = request method path [(hCookie, cookie), (hContentType, "application/x-www-form-urlencoded")]

    -- Log in and return the session and auth cookies as a Cookie header.
    login = do
      res <- request methodPost "/login" [(hContentType, "application/x-www-form-urlencoded")] "username=paul&password=123"
      let cookies = [ BC.takeWhile (/= ';') v | (h, v) <- simpleHeaders res, h == hSetCookie ]
      pure (BC.intercalate "; " cookies)
