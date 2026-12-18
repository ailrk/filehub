{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
-- | Sessions and their users last across a restart, through the state file.
module Test.State (spec) where

import NoodleOS.Prelude
import Data.Aeson qualified as Aeson
import Data.ClientPath (AbsPath(..))
import Data.Map.Strict qualified as Map
import NoodleOS.ActiveUser (ActiveUser(..))
import NoodleOS.ActiveUser qualified as ActiveUser
import NoodleOS.Auth.Types (Auth(..), Username(..), User(..), authIdFromText)
import NoodleOS.Monad (NoodleOS, runNoodleOS)
import NoodleOS.Plugin (JsPluginSource(..))
import NoodleOS.Plugin.Versions (Version(..))
import NoodleOS.Plugin.Versions qualified as Versions
import NoodleOS.Session qualified as Session
import NoodleOS.Session.Persist (storedUser, userAuth)
import NoodleOS.Session.Types (Session(..), SessionId(..), TargetSessionData(..), Layout(..), sessionKey)
import NoodleOS.Store (Store(..), Collection(..), CollectionName(..))
import NoodleOS.Types (Env(..))
import Test.Hspec
import Util.Env (defaultEnv, tid)


-- | The same noodleOS after a restart: everything in memory new, the store as it was.
restarted :: Env -> IO Env
restarted env = do
  sessionPool <- Session.newPool (env.store.collection Sessions)
  activeUsers <- ActiveUser.new (env.store.collection ActiveUsers)
  pure env { sessionPool, activeUsers }


run :: Env -> NoodleOS a -> IO a
run env act = runNoodleOS env act >>= either (fail . show) pure


spec :: Spec
spec = describe "Sessions in the state file" do
  it "a logged-in session comes back after a restart: who, where, how it looked" do
    env <- defaultEnv
    let aid = authIdFromText "alice"
    sid <- run env do
      s <- Session.newSession
      Session.modifySession s.sessionId \s' -> do
        for_ (Map.lookup tid s'.targets) \td -> writeTVar td.currentDir (AbsPath "/tmp/noodleos-test/docs")
        pure s' { authId = Just aid, layout = ListLayout, sidebarCollapsed = True }
      now <- liftIO time_now
      ActiveUser.add ActiveUser { authId = aid, loginAt = now, sessions = [s.sessionId], auth = Simple (Username "alice") }
      pure s.sessionId
    Session.flushSessions env.sessionPool
    -- On disk: by a hash of the id, never the id.
    keys <- map fst <$> (env.store.collection Sessions).list
    keys `shouldBe` [sessionKey sid]
    let SessionId raw = sid
    any (txt_isInfixOf (txt_show raw)) keys `shouldBe` False

    env2 <- restarted env
    run env2 (Session.restoreSession sid) `shouldReturn` True
    s <- run env2 (Session.withSession sid pure)
    (s.authId, s.layout, s.sidebarCollapsed) `shouldBe` (Just aid, ListLayout, True)
    dir <- maybe (pure Nothing) (fmap Just . readTVarIO . (.currentDir)) (Map.lookup tid s.targets)
    dir `shouldBe` Just (AbsPath "/tmp/noodleos-test/docs")
    user <- run env2 (ActiveUser.lookupUser aid)
    fmap (\u -> case u.auth of { Simple (Username n) -> n; _ -> "?" }) user `shouldBe` Just "alice"
    fmap (.sessions) user `shouldBe` Just [sid]

  it "an unknown, expired or logged-out session doesn't come back" do
    env <- defaultEnv
    run env (Session.restoreSession (SessionId (read "00000000-0000-0000-0000-00000000abcd"))) `shouldReturn` False
    expired <- run env do
      s <- Session.newSession
      Session.modifySession s.sessionId \s' -> pure s' { expireDate = time_fromSeconds 0 `time_add` s'.expireDate }
      pure s.sessionId
    loggedOut <- run env ((.sessionId) <$> Session.newSession)
    run env (Session.modifySession expired \s' -> pure s' { expireDate = read "2000-01-01 00:00:00 UTC" })
    Session.flushSessions env.sessionPool
    run env (Session.deleteSession loggedOut)        -- gone from the store at once
    env2 <- restarted env
    run env2 (Session.restoreSession expired) `shouldReturn` False
    run env2 (Session.restoreSession loggedOut) `shouldReturn` False

  it "a session no one is logged in to isn't kept" do
    env <- defaultEnv
    _ <- run env Session.newSession
    Session.flushSessions env.sessionPool
    (env.store.collection Sessions).list `shouldReturn` []

  it "only what changed is written again" do
    env <- defaultEnv
    sid <- run env do
      s <- Session.newSession
      Session.modifySession s.sessionId \s' -> pure (s' :: Session) { authId = Just (authIdFromText "bob") }
      pure s.sessionId
    Session.flushSessions env.sessionPool
    before <- (env.store.collection Sessions).get (sessionKey sid)
    isJust before `shouldBe` True
    run env (Session.extendSession sid)              -- same minute: nothing worth writing
    Session.flushSessions env.sessionPool
    (env.store.collection Sessions).get (sessionKey sid) `shouldReturn` before

  it "an OIDC user comes back with the claims they logged in with" do
    let claims = Map.fromList @Text [ ("iss", Aeson.String "https://idp.test"), ("sub", Aeson.String "u1")
                              , ("email", Aeson.String "u1@example.com"), ("name", Aeson.String "U One") ]
        stored = Aeson.fromJSON (Aeson.object [ "loginAt" Aeson..= ("2026-12-17T00:00:00Z" :: Text), "oidc" Aeson..= claims ])
    case stored of
      Aeson.Success st -> case userAuth st of
        OIDC u@(User _) -> do
          (u.email, u.name, u.sub) `shouldBe` (Just "u1@example.com", Just "U One", Just "u1")
          now <- time_now
          -- and it's kept the same again
          Aeson.toJSON (storedUser now (OIDC u)) `shouldSatisfy` \v -> Aeson.toJSON v /= Aeson.Null
        _ -> expectationFailure "not an OIDC user"
      Aeson.Error e -> expectationFailure e

  describe "A plugin's versions" do
    it "every code it has had is kept, known by its hash, and one from before comes back to the front" do
      env <- defaultEnv
      let plugin source = JsPluginSource { name = "My Plugin", source }
          hashes p = map (.hash) <$> run env (Versions.versionsOf p)
          [one, two] = map Versions.hashOf ["one()", "two()"]
      one `shouldNotBe` two
      txt_length one `shouldBe` 64
      hashes (plugin "one()") `shouldReturn` [one]
      hashes (plugin "two()") `shouldReturn` [two, one]
      -- Asked again, nothing changes; the first code again, and it's the newest.
      hashes (plugin "two()") `shouldReturn` [two, one]
      hashes (plugin "one()") `shouldReturn` [one, two]
      -- They follow the plugin to another name, and go when it goes.
      run env (Versions.rename "My Plugin" "Renamed")
      hashes JsPluginSource { name = "Renamed", source = "one()" } `shouldReturn` [one, two]
      run env (Versions.forget "Renamed")
      hashes JsPluginSource { name = "Renamed", source = "three()" } `shouldReturn` [Versions.hashOf "three()"]
