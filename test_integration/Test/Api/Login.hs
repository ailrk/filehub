module Test.Api.Login (spec) where

import Filehub.Prelude
import Filehub.Auth.Types (UserRecord(..))
import Filehub.Auth.Simple (createSimpleAuthUserDB)
import Filehub.Env (Env(..))
import Filehub.Server qualified as Filehub
import Filehub.Types ( LoginForm(..) )
import Network.HTTP.Types (methodPost)
import Network.HTTP.Types.Header
import Network.HTTP.Types.Status
import Network.Wai.Test hiding (request)
import Test.Hspec
import Test.Hspec.Wai
import Web.FormUrlEncoded (ToForm(..))
import Web.FormUrlEncoded qualified as UrlFormEncoded
import Util.Env (defaultEnv)


spec :: Spec
spec = with (Filehub.application <$> patchedEnv) $ do

  ------------------------------------------------------------

  describe "Prevent access without logging-in" do
    it "should redirect to /login" do
      get "/" >>= \res -> liftIO do
        simpleStatus res `shouldBe` status307
        lookup hLocation (simpleHeaders res) `shouldBe` Just "/login"

      get "/cd?dir=x" >>= \res -> liftIO do
        simpleStatus res `shouldBe` status307
        lookup hLocation (simpleHeaders res) `shouldBe` Just "/login"

      post "/files/update?file=x" "" >>= \res -> liftIO do
        simpleStatus res `shouldBe` status307
        lookup hLocation (simpleHeaders res) `shouldBe` Just "/login"

      request "GET" "/" [("Sec-Fetch-Mode", "navigate")] "" >>= \res -> liftIO do
        simpleStatus res `shouldBe` status307
        lookup hLocation (simpleHeaders res) `shouldBe` Just "/login"

    it "should return 401 (no redirect) for htmx, fetch and EventSource requests" do
      request "GET" "/cd?dir=x" [("HX-Request", "true")] "" >>= \res -> liftIO do
        simpleStatus res `shouldBe` status401
        lookup hLocation (simpleHeaders res) `shouldBe` Nothing

      request "GET" "/workspace/state" [("Sec-Fetch-Mode", "cors")] "" >>= \res -> liftIO do
        simpleStatus res `shouldBe` status401
        lookup hLocation (simpleHeaders res) `shouldBe` Nothing

      request "GET" "/listen" [("Sec-Fetch-Mode", "cors"), ("Accept", "text/event-stream")] "" >>= \res -> liftIO do
        simpleStatus res `shouldBe` status401

  ------------------------------------------------------------

  describe "Login" do
    let f =  UrlFormEncoded.urlEncodeAsForm . toForm
    it "Login succeed, should redirect to /" do
      request methodPost "/login" [ (hContentType, "application/x-www-form-urlencoded") ] (f $ LoginForm "peter" "345") >>= \res -> liftIO do
          simpleStatus res `shouldBe` status200
          simpleBody res `shouldBe` ""
          lookup "HX-Redirect" (simpleHeaders res) `shouldBe` Just "/"

      request methodPost "/login" [(hContentType, "application/x-www-form-urlencoded") ] (f $ LoginForm "paul" "123") >>= \res -> liftIO do
          simpleStatus res `shouldBe` status200
          simpleBody res `shouldBe` ""
          lookup "HX-Redirect" (simpleHeaders res) `shouldBe` Just "/"

    it "authId cookie is Secure only over https" do
      let authIdCookie res = [ v | (h, v) <- simpleHeaders res, h == hSetCookie, "authId=" `bs_isPrefixOf` v ]
          hasSecure = any ("Secure" `bs_isInfixOf`)
          form = [(hContentType, "application/x-www-form-urlencoded")]

      -- plain http (e.g. http://192.168.x.x): a Secure cookie would be dropped by the browser
      request methodPost "/login" form (f $ LoginForm "peter" "345") >>= \res -> liftIO do
        authIdCookie res `shouldSatisfy` (not . null)
        authIdCookie res `shouldSatisfy` (not . hasSecure)

      -- behind a TLS-terminating proxy
      request methodPost "/login" (("X-Forwarded-Proto", "https") : form) (f $ LoginForm "peter" "345") >>= \res -> liftIO do
        authIdCookie res `shouldSatisfy` hasSecure

    it "Login failed, return the login form again" do
      request methodPost "/login" [ (hContentType, "application/x-www-form-urlencoded") ] (f $ LoginForm "paul" "xxx") `shouldRespondWith` 200
      request methodPost "/login" [ (hContentType, "application/x-www-form-urlencoded") ] (f $ LoginForm "peter" "xxx") `shouldRespondWith` 200
  where
    patchedEnv = defaultEnv >>= patchEnv
    patchEnv env = do
      userDB <- createSimpleAuthUserDB [UserRecord "paul" "123", UserRecord "peter" "345"]
      pure
        env { simpleAuthUserDB = userDB }
