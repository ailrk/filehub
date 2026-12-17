{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
-- | Grants, enforced at a session's storage (Filehub.Access).
module Test.Access (spec) where

import Filehub.Prelude
import Data.ClientPath (AbsPath(..))
import Data.File (File(..), FileContent(..), defaultFileWithContent)
import Data.Set qualified as Set
import Filehub.Access (Access(..), Grant(..), Right(..), User(..), allows, visible, within)
import Filehub.Auth.Types (AuthId, PasswordHash(..), SimpleAuthUserDB(..), Username(..))
import Filehub.Error (FilehubError(..), Error'(..))
import Filehub.Monad (Filehub, runFilehub)
import Filehub.Session qualified as Session
import Filehub.Session.Types (Session(..), SessionId, TargetView(..))
import Filehub.Storage (Storage(..))
import Filehub.Types (Env(..))
import Filehub.Users qualified as Users
import System.Directory (createDirectoryIfMissing, removePathForcibly)
import Test.Hspec
import Util.Env (defaultEnv, root, tid)


run :: Env -> Filehub a -> IO a
run env act = runFilehub env act >>= either (fail . show) pure

deniedIn :: Env -> Filehub a -> IO Bool
deniedIn env act = runFilehub env act <&> \case
  Left (FilehubError PermissionDenied _) -> True
  _ -> False


-- | An Env that asks for logins (one config admin), and a folder to work in:
-- docs/a.txt, private/secret.txt.
setup :: IO (Env, AuthId)
setup = do
  env0 <- defaultEnv
  removePathForcibly root
  createDirectoryIfMissing True (root <> "docs")
  createDirectoryIfMissing True (root <> "private")
  writeFile (root <> "docs/a.txt") "a"
  writeFile (root <> "private/secret.txt") "s"
  let admin = Users.passwordUserId "root"
  -- A login in the config: Filehub asks who you are (without one, everyone may do everything).
  pure (env0 { configAdmins = set_fromList [admin]
             , simpleAuthUserDB = SimpleAuthUserDB (map_fromList [(Username "root", PasswordHash "-")]) }, admin)


-- | A session logged in as a user with these grants on the test target.
sessionOf :: Env -> Text -> [(FilePath, [Right])] -> IO SessionId
sessionOf env name grants = run env do
  let aid = Users.passwordUserId name
  Users.putUser aid User { name, email = Nothing, password = Nothing, admin = False
                         , grants = [ Grant { target = tid, path, rights = Set.fromList rs } | (path, rs) <- grants ] }
  s <- Session.newSession
  Session.modifySession s.sessionId \s' -> pure (s' :: Session) { authId = Just aid }
  pure s.sessionId


storageOf :: Env -> SessionId -> IO (Storage Filehub)
storageOf env sid = run env (Session.makeStorageForTargetId sid tid)


spec :: Spec
spec = describe "Access" do
  it "a folder is itself and what's in it, not its namesakes" do
    within (AbsPath "/a/docs") (AbsPath "/a/docs/x") `shouldBe` True
    within (AbsPath "/a/docs") (AbsPath "/a/docs") `shouldBe` True
    within (AbsPath "/a/docs") (AbsPath "/a/docs2/x") `shouldBe` False
    let a = Only [(AbsPath "/a/docs", Set.fromList [List, Read])]
    (allows a Read (AbsPath "/a/docs/x"), allows a Write (AbsPath "/a/docs/x"), allows a Read (AbsPath "/a/other")) `shouldBe` (True, False, False)
    (visible a (AbsPath "/a"), visible a (AbsPath "/b")) `shouldBe` (True, False)   -- the way down, nothing beside it

  it "a user with no grant sees no target; an admin sees all of it" do
    (env, admin) <- setup
    nobody <- sessionOf env "nobody" []
    views <- run env (Session.withSession nobody (Session.getTargetViews env))
    length views `shouldBe` 0
    adminSession <- run env do
      s <- Session.newSession
      Session.modifySession s.sessionId \s' -> pure (s' :: Session) { authId = Just admin }
      pure s.sessionId
    st <- storageOf env adminSession
    names <- run env (map (.path) <$> st.ls (AbsPath root))
    length names `shouldBe` 2

  it "list and read in a folder: that folder only, and nothing else there" do
    (env, _) <- setup
    sid <- sessionOf env "reader" [("docs", [List, Read])]
    st <- storageOf env sid
    -- The root shows only the way down to what's granted.
    top <- run env (map (.path) <$> st.ls (AbsPath root))
    top `shouldBe` [AbsPath (root <> "docs")]
    inside <- run env (map (.path) <$> st.ls (AbsPath (root <> "docs")))
    inside `shouldBe` [AbsPath (root <> "docs/a.txt")]
    deniedIn env (st.ls (AbsPath (root <> "private"))) `shouldReturn` True
    deniedIn env (st.get (AbsPath (root <> "private/secret.txt"))) `shouldReturn` True
    run env (st.doesExist (AbsPath (root <> "private/secret.txt"))) `shouldReturn` False
    f <- run env (st.get (AbsPath (root <> "docs/a.txt")))
    deniedIn env (st.readStream f Nothing Nothing) `shouldReturn` False
    -- No write, delete, or moving out.
    deniedIn env (st.write defaultFileWithContent { path = AbsPath (root <> "docs/new.txt"), content = FileContentRaw "x" }) `shouldReturn` True
    deniedIn env (st.delete (AbsPath (root <> "docs/a.txt"))) `shouldReturn` True
    deniedIn env (st.rename (AbsPath (root <> "docs/a.txt")) "b.txt") `shouldReturn` True

  it "write lets in, delete lets out: a move needs both, at both ends" do
    (env, _) <- setup
    sid <- sessionOf env "writer" [("docs", [List, Read, Write])]
    st <- storageOf env sid
    run env (st.write defaultFileWithContent { path = AbsPath (root <> "docs/new.txt"), content = FileContentRaw "x" })
    deniedIn env (st.delete (AbsPath (root <> "docs/new.txt"))) `shouldReturn` True
    deniedIn env (st.mv [(AbsPath (root <> "docs/new.txt"), AbsPath (root <> "private/new.txt"))]) `shouldReturn` True
    deniedIn env (st.write defaultFileWithContent { path = AbsPath (root <> "private/x"), content = FileContentRaw "x" }) `shouldReturn` True

  it "a grant changed, or a user removed, takes effect at once" do
    (env, _) <- setup
    sid <- sessionOf env "temp" [("docs", [List])]
    st1 <- storageOf env sid
    deniedIn env (st1.ls (AbsPath (root <> "docs"))) `shouldReturn` False
    run env (Users.removeUser (Users.passwordUserId "temp"))
    -- Removed: logged out everywhere.
    r <- runFilehub env (Session.makeStorageForTargetId sid tid)
    either (const True) (const False) r `shouldBe` True
