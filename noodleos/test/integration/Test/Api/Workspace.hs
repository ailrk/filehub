module Test.Api.Workspace (spec) where

import NoodleOS.Prelude
import Data.Aeson (Value (..), object, (.=), encode, decode)
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString.Char8 qualified as BC
import NoodleOS.Env (Env (..))
import NoodleOS.Server qualified as NoodleOS
import Network.HTTP.Types (methodGet, methodPost, methodPut)
import Network.HTTP.Types.Header (hContentType, hCookie, hSetCookie)
import Network.Wai.Test (SResponse (..))
import Test.Hspec
import Test.Hspec.Wai hiding (pending)
import Util.Env (defaultEnv, withAdmins)


spec :: Spec
spec = with (NoodleOS.application <$> patchedEnv) $ do
  describe "PUT /workspace/state" do
    it "merges each push into the stored doc and answers with the result" do
      cookie <- login
      let push doc = request methodPut "/workspace/state" [(hCookie, cookie), (hContentType, "application/json")] (encode doc)
          workspacesOf res = set_fromList . maybe [] KeyMap.keys $ do
            Object body       <- decode (simpleBody res)
            Object st         <- KeyMap.lookup "state" body
            Object workspaces <- KeyMap.lookup "workspaces" st
            pure workspaces

      -- Two devices push docs that each lack the other's workspace.
      _       <- push (docWith "fromA")
      answer  <- push (docWith "fromB")
      liftIO $ workspacesOf answer `shouldBe` set_fromList ["fromA", "fromB"]

      stored <- request methodGet "/workspace/state" [(hCookie, cookie)] ""
      liftIO $ workspacesOf stored `shouldBe` set_fromList ["fromA", "fromB"]
  where
    patchedEnv = do
      env <- defaultEnv
      withAdmins [("paul", "123")] env

    -- A doc with one workspace, written at some stamp.
    docWith name = object
      [ "version" .= (2 :: Int)
      , "workspaces" .= object
          [ Key.fromText name .= object
              [ "alive" .= register (Bool True)
              , "name"  .= register (String name)
              ]
          ]
      ]
    register v = object
      [ "value" .= v
      , "stamp" .= object ["wall" .= (1 :: Int), "counter" .= (0 :: Int), "replica" .= ("r" :: Text)]
      ]

    -- Log in and return the session and auth cookies as a Cookie header.
    login = do
      res <- request methodPost "/login" [(hContentType, "application/x-www-form-urlencoded")] "username=paul&password=123"
      let cookies = [ BC.takeWhile (/= ';') v | (h, v) <- simpleHeaders res, h == hSetCookie ]
      pure (BC.intercalate "; " cookies)
