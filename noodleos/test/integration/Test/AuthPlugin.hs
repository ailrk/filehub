{-# LANGUAGE LambdaCase #-}
-- | Auth plugins (NoodleOS.Auth.Plugin, NoodleOS.Auth.Method), against the
-- example one: examples/auth-plugin/passwords.py.
module Test.AuthPlugin (spec) where

import NoodleOS.Prelude
import Data.Aeson (Value, object, (.=))
import NoodleOS.Access (User(..))
import NoodleOS.Auth.Method (passwordLogin)
import NoodleOS.Auth.Plugin (AuthPlugin, authManifest)
import NoodleOS.Auth.Types (authIdKey)
import NoodleOS.Error (NoodleOSError(..))
import NoodleOS.Server.Handler (ConfirmLogin(..))
import NoodleOS.Monad (NoodleOS, runNoodleOS)
import NoodleOS.Server.Admin qualified as Admin
import NoodleOS.Session qualified as Session
import NoodleOS.Session.Types (Session(..))
import NoodleOS.Sidecar.Client (PluginConfig(..), backendManifest, startPlugin, stopPlugin)
import NoodleOS.Types (Env(..))
import NoodleOS.Users qualified as Users
import System.Directory (getTemporaryDirectory, removePathForcibly)
import System.FilePath ((</>))
import System.Process (readProcess)
import Test.Hspec
import Util.Env (defaultEnv, withAdmins)


examplePlugin :: FilePath
examplePlugin = "../examples/auth-plugin/passwords.py"


-- | A passwords file with ann in it, and the example plugin checking against it.
withPlugin :: (AuthPlugin -> FilePath -> IO a) -> IO a
withPlugin k = do
  tmp <- getTemporaryDirectory
  let file = tmp </> "noodleos-test-passwords"
  line <- readProcess "python3"
    [ "-c", "import sys; sys.path.insert(0, '../examples/auth-plugin'); import passwords; print(passwords.line_for('ann', 'pw-ann'))" ] ""
  writeFile file line
  started <- startPlugin authManifest (\_ -> pure ()) PluginConfig { typeName = "passwords", command = ["python3", examplePlugin, file], env = [] }
  case started of
    Left e  -> fail (txt_unpack e)
    Right p -> k p file `finally` (stopPlugin p >> removePathForcibly file)


run :: Env -> NoodleOS a -> IO a
run env act = runNoodleOS env act >>= either (fail . show) pure


-- | root is an admin with a password of noodleOS's own; ann is made through the plugin.
envWith :: AuthPlugin -> IO Env
envWith plugin = do
  env <- defaultEnv >>= withAdmins [("root", "pw-root")]
  let env' = env { authPlugins = [plugin] }
      through provider name = User { name = name, email = Nothing, provider = Just provider, password = Nothing, admin = False, isRoot = False, grants = [] }
  run env' do
    Users.putUser (Users.passwordUserId "ann") (through "passwords" "ann")
    Users.putUser (Users.passwordUserId "cy") (through "gone" "cy")
  pure env'


spec :: Spec
spec = describe "Auth plugins" do
  it "the plugin says whether a password is theirs; noodleOS keeps none for them" do
    withPlugin \plugin _ -> do
      env <- envWith plugin
      let login name password = run env (passwordLogin name password)
      login "ann" "pw-ann" `shouldReturn` Right (Users.passwordUserId "ann")
      login "ann" "wrong"  `shouldReturn` Left Nothing
      -- A user of noodleOS's own still logs in as before, and isn't asked of the plugin.
      login "root" "pw-root" `shouldReturn` Right (Users.passwordUserId "root")
      login "root" "pw-ann"  `shouldReturn` Left Nothing
      -- Nobody an admin didn't make, whatever the plugin would say of them.
      login "stranger" "pw-ann" `shouldReturn` Left Nothing

  it "a password that can't be checked is said to be that, not wrong" do
    withPlugin \plugin file -> do
      env <- envWith plugin
      -- Made through a plugin that isn't there (taken out of the config).
      run env (passwordLogin "cy" "anything") >>= \case
        Left (Just why) -> why `shouldSatisfy` txt_isInfixOf "isn't set up"
        other           -> expectationFailure (show other)
      -- The plugin fails (its file is gone): no one gets in, and it says why.
      removePathForcibly file
      run env (passwordLogin "ann" "pw-ann") >>= \case
        Left (Just why) -> why `shouldSatisfy` txt_isInfixOf "couldn't be checked"
        other           -> expectationFailure (show other)

  it "a plugin is the kind it says it is" do
    let start manifest cmd = startPlugin manifest (\_ -> pure ()) PluginConfig { typeName = "x", command = cmd, env = [] }
    start authManifest ["python3", "../examples/backend-plugin/folder.py"] >>= \case
      Left e  -> e `shouldSatisfy` txt_isInfixOf "isn't an auth plugin"
      Right p -> stopPlugin p >> expectationFailure "a backend plugin was taken for an auth plugin"
    start backendManifest ["python3", examplePlugin, "/dev/null"] >>= \case
      Left e  -> e `shouldSatisfy` txt_isInfixOf "isn't a backend plugin"
      Right p -> stopPlugin p >> expectationFailure "an auth plugin was taken for a backend plugin"

  it "an admin makes a user through a plugin: by name, with no password here" do
    withPlugin \plugin _ -> do
      env <- envWith plugin
      admin <- run env do
        s <- Session.newSession
        Session.modifySession s.sessionId \s' -> pure (s' :: Session) { authId = Just (Users.passwordUserId "root") }
        pure s.sessionId
      let put body = runNoodleOS env (Admin.adminPutUser admin ConfirmLogin body) <&> \case
            Left (HTTPError _) -> False
            Left e             -> error (show e)
            Right _            -> True
          bea :: Text -> Maybe Text -> Value
          bea provider password = object [ "name" .= ("bea" :: Text), "admin" .= False, "provider" .= provider, "password" .= password ]
      put (bea "no-such-plugin" Nothing) `shouldReturn` False
      put (bea "passwords" (Just "kept-here?")) `shouldReturn` False
      put (bea "passwords" Nothing) `shouldReturn` True
      made <- map_lookup (Users.passwordUserId "bea") <$> readTVarIO env.users
      fmap (\u -> (u.provider, u.password)) made `shouldBe` Just (Just "passwords", Nothing)
      -- Nor can a password be given them later.
      put (object [ "id" .= authIdKey (Users.passwordUserId "bea"), "name" .= ("bea" :: Text), "admin" .= False, "password" .= ("sneak" :: Text) ])
        `shouldReturn` False
