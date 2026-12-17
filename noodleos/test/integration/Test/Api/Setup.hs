-- | The first admin: made in the browser, with the setup secret (NoodleOS.Users).
module Test.Api.Setup (spec) where

import NoodleOS.Prelude
import Data.ByteString qualified as B
import Data.ByteString.Lazy qualified as LB
import NoodleOS.Env (Env(..))
import NoodleOS.Server qualified as NoodleOS
import Network.HTTP.Types (methodPost)
import Network.HTTP.Types.Header
import Network.Wai.Test hiding (request)
import Test.Hspec
import Test.Hspec.Wai
import Util.Env (defaultEnv)


spec :: Spec
spec = with (NoodleOS.application <$> fresh) $ do
  describe "Setup" do
    it "with no admin, the login page is the setup page; the secret makes the admin and logs them in" do
      page <- simpleBody <$> get "/login"
      liftIO $ has "Set up noodleOS" page `shouldBe` True

      -- Not without the secret.
      wrong <- post' "/setup" "secret=guess&name=ann&password=pw"
      liftIO $ has "t the setup secret" (simpleBody wrong) `shouldBe` True
      liftIO $ lookup "HX-Redirect" (simpleHeaders wrong) `shouldBe` Nothing

      made <- post' "/setup" "secret=the-setup-secret&name=ann&password=pw"
      liftIO $ lookup "HX-Redirect" (simpleHeaders made) `shouldBe` Just "/"
      liftIO $ any (\(h, v) -> h == hSetCookie && "authId=" `B.isPrefixOf` v) (simpleHeaders made) `shouldBe` True

      -- From then on: the ordinary login page, and the secret does nothing.
      later <- simpleBody <$> get "/login"
      liftIO $ has "Set up noodleOS" later `shouldBe` False
      again <- post' "/setup" "secret=the-setup-secret&name=eve&password=pw"
      liftIO $ has "already set up" (simpleBody again) `shouldBe` True
      loggedIn <- post' "/login" "username=ann&password=pw"
      liftIO $ lookup "HX-Redirect" (simpleHeaders loggedIn) `shouldBe` Just "/"
      nobody <- post' "/login" "username=eve&password=pw"
      liftIO $ lookup "HX-Redirect" (simpleHeaders nobody) `shouldBe` Nothing
  where
    -- Asking for logins, with a secret and no one yet.
    fresh = do
      env <- defaultEnv
      pure env { loginRequired = True, setupSecret = Just "the-setup-secret" }
    post' path = request methodPost path [(hContentType, "application/x-www-form-urlencoded")]
    has needle body = needle `B.isInfixOf` LB.toStrict body
