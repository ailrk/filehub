{-# LANGUAGE LambdaCase #-}
-- | Backend plugins, against the example plugin (examples/backend-plugin/folder.py)
-- and versions of it that misbehave.
module Test.Sidecar (spec) where

import NoodleOS.Prelude
import Conduit (headC, runConduitRes, sinkLazy, yieldMany, (.|))
import Data.ByteString qualified as BS
import Data.ClientPath (AbsPath(..))
import Data.File (File(..), FileContent(..), FileType(..), defaultFileWithContent)
import Data.DiskUsage (DiskUsage(..))
import NoodleOS.Backend (Backend(..), SomeBackend(..), lookupBackend, openTarget, openTargetAtStartup, targetDisplay, targetChanges, targetStorage, targetUsage, TargetDisplay(..))
import NoodleOS.Storage.Changes (Change(..), ChangeSource(..))
import NoodleOS.Error (NoodleOSError(..), Error'(..))
import NoodleOS.Sidecar.Client (BackendPlugin, Plugin(..), PluginConfig(..), Manifest(..), Supports(..), backendManifest, startPlugin, stopPlugin)
import NoodleOS.Storage (Storage(..))
import NoodleOS.Types (Env(..))
import Log (runLogT, LogLevel(..))
import System.Directory (createDirectoryIfMissing, doesFileExist, getTemporaryDirectory, removePathForcibly)
import System.Environment (setEnv)
import System.FilePath ((</>))
import Control.Concurrent (threadDelay)
import System.Timeout (timeout)
import Text.Toml (TomlValue(..))
import NoodleOS.Target.Types (AnyTarget, getTargetId, toText)
import Data.Aeson qualified as Aeson
import NoodleOS.Server.Handler (ConfirmLogin(..), RequestScheme(..))
import NoodleOS.Server.TargetSignIn qualified as TargetSignIn
import NoodleOS.Session qualified as Session
import NoodleOS.Session.Types (Session(..))
import NoodleOS.Store (Collection(..), Store(..), CollectionName(TargetCredentials))
import Servant (ServerError(..))
import Test.Hspec
import NoodleOS.Monad (NoodleOS, runNoodleOS)
import Util.Env (defaultEnv)


examplePlugin :: [String]
examplePlugin = ["python3", "../examples/backend-plugin/folder.py"]


-- | The examplePlugin plugin with some methods replaced (Python, appended to it).
patched :: String -> IO [String]
patched body = do
  tmp <- getTemporaryDirectory
  let path = tmp </> "noodleos-test-plugin.py"
  writeFile path $ unlines
    [ "import sys; sys.path.insert(0, '../examples/backend-plugin')"
    , "import folder"
    , body
    , "folder.main()"
    ]
  pure ["python3", path]


withPlugin :: [String] -> [String] -> (BackendPlugin -> IO a) -> IO a
withPlugin cmd env k = do
  started <- startPlugin backendManifest (\_ -> pure ()) PluginConfig { typeName = "folder", command = cmd, env = env }
  case started of
    Left e  -> fail (txt_unpack e)
    Right p -> k p <* stopPlugin p


withFolder :: (FilePath -> IO a) -> IO a
withFolder k = do
  tmp <- getTemporaryDirectory
  let dir = tmp </> "noodleos-sidecar-test"
  removePathForcibly dir
  createDirectoryIfMissing True dir
  k dir <* removePathForcibly dir


open :: Env -> BackendPlugin -> FilePath -> IO (Either Text AnyTarget)
open env p dir = runLogT "test" env.logger LogAttention
  (openTarget [p] "folder" (map_singleton "root" (TString (txt_pack dir))))


run :: Env -> NoodleOS a -> IO a
run env act = runNoodleOS env act >>= either (fail . show) pure


spec :: Spec
spec = describe "Backend plugins" do
  it "the handshake makes a backend of the plugin's type" do
    withPlugin examplePlugin [] \p -> do
      p.manifest.label `shouldBe` "Folder (example plugin)"
      p.manifest.supports.folders `shouldBe` True
      fmap (\(SomeBackend b) -> b.name) (lookupBackend [p] "folder") `shouldBe` Just "folder"
      isNothing (lookupBackend [] "folder") `shouldBe` True

  it "a program that isn't there, or doesn't speak the protocol, is refused with a reason" do
    Left e1 <- startPlugin backendManifest (\_ -> pure ()) PluginConfig { typeName = "x", command = ["/no/such/program"], env = [] }
    txt_unpack e1 `shouldContain` "can't start"
    Left e2 <- startPlugin backendManifest (\_ -> pure ()) PluginConfig { typeName = "x", command = ["python3", "-c", "import time; time.sleep(60)"], env = [] }
    txt_unpack e2 `shouldContain` "handshake"

  it "the plugin checks the target's settings; its error is reported" do
    env <- defaultEnv
    withPlugin examplePlugin [] \p -> do
      r <- try @_ @NoodleOSError (open env p "/no/such/folder")
      either show (const "opened") r `shouldContain` "no such folder"

  it "at startup, a target that won't open is kept, not connected, and works once it can" do
    env <- defaultEnv
    withPlugin examplePlugin [] \p -> withFolder \dir -> do
      let later = dir </> "later"
      Right t <- runLogT "test" env.logger LogAttention
        (openTargetAtStartup [p] "folder" (map_singleton "root" (TString (txt_pack later))))
      fmap (.location) (targetDisplay t) `shouldSatisfy` maybe False ("not connected" `txt_isPrefixOf`)
      Just st <- pure (targetStorage t)
      runNoodleOS env (st.ls (AbsPath "/")) >>= \case
        Left (NoodleOSError TargetError m) -> m `shouldContain` "no such folder"
        other -> expectationFailure (show other)
      usage <- run env (targetUsage t)
      isNothing usage `shouldBe` True      -- the sidebar doesn't keep asking
      createDirectoryIfMissing True later
      writeFile (later </> "x.txt") "x"
      threadDelay 5200000                  -- tried again at most every 5 s
      names <- run env (map (.path) <$> st.ls (AbsPath "/"))
      names `shouldBe` [AbsPath "/x.txt"]

  it "every storage operation round-trips through the plugin" do
    env <- defaultEnv
    withPlugin examplePlugin [] \p -> withFolder \dir -> do
      Right t <- open env p dir
      Just st <- pure (targetStorage t)
      (.name) <$> targetDisplay t `shouldBe` Just "noodleos-sidecar-test"
      let big = BS.pack (take (3 * 1024 * 1024 + 17) (cycle [0 .. 255]))   -- several frames
      run env do
        _ <- st.newFolder (AbsPath "/docs")
        st.write defaultFileWithContent { path = AbsPath "/docs/a.txt", content = FileContentRaw "hello" }
        st.write defaultFileWithContent { path = AbsPath "/docs/big.bin", content = FileContentConduit (yieldMany (BS.splitAt 1000000 big ^.. both')) }
        _ <- st.new (AbsPath "/empty")
        pure ()
      BS.readFile (dir </> "docs" </> "big.bin") >>= (`shouldBe` big)
      names <- run env (map (.path) <$> st.ls (AbsPath "/docs"))
      names `shouldBe` [AbsPath "/docs/a.txt", AbsPath "/docs/big.bin"]
      info <- run env (st.get (AbsPath "/docs/a.txt"))
      (info.size, info.content, info.mimetype) `shouldBe` (Just 5, Regular, "text/plain")
      whole <- run env (st.readStream info Nothing Nothing >>= liftIO . runConduitRes . (.| sinkLazy))
      whole `shouldBe` "hello"
      part <- run env (st.readStream info (Just 1) (Just 3) >>= liftIO . runConduitRes . (.| sinkLazy))
      part `shouldBe` "ell"
      bigBack <- run env do
        f <- st.get (AbsPath "/docs/big.bin")
        st.readStream f Nothing Nothing >>= liftIO . runConduitRes . (.| sinkLazy)
      lBS_toStrict bigBack `shouldBe` big
      run env ((,,) <$> st.isDirectory (AbsPath "/docs") <*> st.doesExist (AbsPath "/docs/a.txt") <*> st.doesExist (AbsPath "/nope"))
        >>= (`shouldBe` (True, True, False))
      run env do
        st.rename (AbsPath "/docs/a.txt") "b.txt"
        st.mv [(AbsPath "/docs/b.txt", AbsPath "/b.txt")]
        st.delete (AbsPath "/empty")
      doesFileExist (dir </> "b.txt") >>= (`shouldBe` True)
      doesFileExist (dir </> "empty") >>= (`shouldBe` False)
      zipped <- run env (st.download (AbsPath "/docs") >>= liftIO . runConduitRes . (.| sinkLazy))
      BS.take 2 (lBS_toStrict zipped) `shouldBe` "PK"   -- zipped by noodleOS: the plugin doesn't
      usage <- run env (targetUsage t)
      fmap (\u -> u.used > 0) usage `shouldBe` Just True

  it "the plugin's errors come through as noodleOS's" do
    env <- defaultEnv
    withPlugin examplePlugin [] \p -> withFolder \dir -> do
      Right t <- open env p dir
      Just st <- pure (targetStorage t)
      writeFile (dir </> "x") ""
      runNoodleOS env (st.get (AbsPath "/missing")) >>= \case
        Left (NoodleOSError InvalidPath m) -> m `shouldContain` "no such file"
        other -> expectationFailure (show other)
      runNoodleOS env (st.new (AbsPath "/x")) >>= \case
        Left (NoodleOSError FileExists _) -> pure ()
        other -> expectationFailure (show other)

  it "answers naming paths outside the folder asked about are refused" do
    env <- defaultEnv
    cmd <- patched $ unlines
      [ "folder.METHODS['list'] = lambda p: [{'path': '/etc/passwd', 'type': 'file'}]"
      , "folder.METHODS['stat'] = lambda p: {'path': '/somewhere/else', 'type': 'file'}"
      ]
    withPlugin cmd [] \p -> withFolder \dir -> do
      Right t <- open env p dir
      Just st <- pure (targetStorage t)
      runNoodleOS env (st.ls (AbsPath "/")) >>= \case
        Left (NoodleOSError TargetError m) -> m `shouldContain` "bad answer"
        other -> expectationFailure (show other)
      runNoodleOS env (st.get (AbsPath "/a")) >>= \case
        Left (NoodleOSError TargetError m) -> m `shouldContain` "bad answer"
        other -> expectationFailure (show other)

  it "a plugin sees only the environment variables its config names" do
    env <- defaultEnv
    setEnv "NOODLEOS_TEST_ALLOWED" "1"
    setEnv "NOODLEOS_TEST_SECRET" "2"
    cmd <- patched "import os; folder.METHODS['target/open'] = lambda p: {'name': 'env', 'location': ','.join(sorted(os.environ))}"
    let seenWith allowed = withPlugin cmd allowed \p -> do
          Right t <- open env p "/"
          pure (maybe [] (txt_splitOn "," . (.location)) (targetDisplay t))
    -- With nothing named: only PATH, HOME and what the interpreter sets for
    -- itself (LC_CTYPE, Nix's PYTHONNOUSERSITE, …). Naming one adds just it.
    bare   <- seenWith []
    named  <- seenWith ["NOODLEOS_TEST_ALLOWED"]
    filter (`elem` ["NOODLEOS_TEST_ALLOWED", "NOODLEOS_TEST_SECRET"]) bare `shouldBe` []
    filter (`notElem` bare) named `shouldBe` ["NOODLEOS_TEST_ALLOWED"]

  it "a download given up on doesn't hold up the plugin's other answers" do
    env <- defaultEnv
    withPlugin examplePlugin [] \p -> withFolder \dir -> do
      Right t <- open env p dir
      Just st <- pure (targetStorage t)
      -- More frames than noodleOS keeps waiting for a reader.
      BS.writeFile (dir </> "big.bin") (BS.replicate (24 * 1024 * 1024) 7)
      info <- run env (st.get (AbsPath "/big.bin"))
      -- Read the start, wait while more piles up behind it, then walk away:
      -- as a browser does with a thumbnail scrolled out of view.
      start <- run env (st.readStream info Nothing Nothing >>= liftIO . runConduitRes . (.| (headC <* liftIO (threadDelay 1000000))))
      fmap (BS.take 1) start `shouldBe` Just "\7"
      listed <- timeout 10000000 (run env (map (.path) <$> st.ls (AbsPath "/")))
      listed `shouldBe` Just [AbsPath "/big.bin"]

  it "a running plugin answers the heartbeat" do
    withPlugin examplePlugin [] \p -> do
      threadDelay 1000000
      readTVarIO p.answered >>= (`shouldSatisfy` isJust)

  it "a target that's signed in to: kept signed out, signed in from the browser, and what that made is kept" do
    env <- defaultEnv
    -- The example plugin, wanting a sign-in: its targets open only with the credential it gave.
    cmd <- patched $ unlines
      [ "plain_open = folder.METHODS['target/open']"
      , "def open_target(p):"
      , "    if p.get('credential') != {'token': 'ok'}:"
      , "        raise folder.Fail('sign_in', 'Sign in to use this folder')"
      , "    return plain_open(p)"
      , "def begin(p):"
      , "    return {'url': 'https://signin.example/auth?back=' + p['redirect'] + '&state=s1'}"
      , "def finish(p):"
      , "    if p['query'].get('state') != 's1' or p['query'].get('code') != 'c1':"
      , "        raise folder.Fail('denied', 'that answer is not for this sign-in')"
      , "    return {'credential': {'token': 'ok'}}"
      , "plain_init = folder.METHODS['initialize']"
      , "def init(p):"
      , "    m = plain_init(p); m['supports']['signIn'] = True; return m"
      , "folder.METHODS.update({'initialize': init, 'target/open': open_target, 'auth/begin': begin, 'auth/finish': finish})"
      ]
    withPlugin cmd [] \p -> withFolder \dir -> do
      writeFile (dir </> "a.txt") "a"
      let settings = map_singleton "root" (TString (txt_pack dir))
          listing t = runNoodleOS env (maybe (pure []) (\st -> map (.path) <$> st.ls (AbsPath "/")) (targetStorage t))
          location = \case
            Left (HTTPError e) -> (errHTTPCode e, lookup "Location" (errHeaders e))
            _                  -> (0, Nothing)
      -- Nobody signed in: it's there, and says what it needs instead of opening.
      Right t <- runLogT "test" env.logger LogAttention (openTargetAtStartup [p] "folder" settings)
      listing t >>= \case
        Left (NoodleOSError SignInNeeded why) -> why `shouldBe` "Sign in to use this folder"
        other -> expectationFailure (show other)
      let tid  = getTargetId t
          path = "/targets/" <> txt_encode (toText tid)
      atomically (writeTVar env.targets [(tid, t)])
      sid <- run env ((.sessionId) <$> Session.newSession)
      -- To where one signs in, told to come back here as the browser knows it.
      start <- runNoodleOS env (TargetSignIn.targetSignIn tid sid ConfirmLogin Http (Just "files.test:5000"))
      location start `shouldBe` (303, Just ("https://signin.example/auth?back=http://files.test:5000" <> path <> "/signed-in&state=s1"))
      -- An answer the plugin doesn't take changes nothing.
      wrong <- runNoodleOS env (TargetSignIn.targetSignedIn tid sid ConfirmLogin (Just "nope") (Just "s1") Nothing)
      fst (location wrong) `shouldNotBe` 303
      (env.store.collection TargetCredentials).get (toText tid) `shouldReturn` Nothing
      -- The right one: back to the target, which is connected now, and the credential is kept.
      back <- runNoodleOS env (TargetSignIn.targetSignedIn tid sid ConfirmLogin (Just "c1") (Just "s1") Nothing)
      location back `shouldBe` (303, Just ("/?target=" <> txt_encode (toText tid)))
      Just signedIn <- lookup tid <$> readTVarIO env.targets
      listing signedIn `shouldReturn` Right [AbsPath "/a.txt"]
      (.name) <$> targetDisplay signedIn `shouldBe` Just "noodleos-sidecar-test"
      (env.store.collection TargetCredentials).get (toText tid) `shouldReturn` Just (Aeson.object [ "token" Aeson..= ("ok" :: Text) ])
      -- Opened again (after a restart, say), it goes along.
      Right again <- runLogT "test" env.logger LogAttention (openTarget [p] "folder" settings)
      listing again `shouldReturn` Right [AbsPath "/a.txt"]

  it "a plugin that crashes is started again, its targets reopened" do
    env <- defaultEnv
    -- Crashes on the first list after starting; the restarted one has the flag file.
    tmp <- getTemporaryDirectory
    let flag = tmp </> "noodleos-test-crashed"
    removePathForcibly flag
    cmd <- patched $ unlines
      [ "import os"
      , "orig = folder.METHODS['list']"
      , "def crashing(p):"
      , "    if not os.path.exists(" <> show flag <> "):"
      , "        open(" <> show flag <> ", 'w').close(); os._exit(1)"
      , "    return orig(p)"
      , "folder.METHODS['list'] = crashing"
      ]
    withPlugin cmd [] \p -> withFolder \dir -> do
      Right t <- open env p dir
      Just st <- pure (targetStorage t)
      runNoodleOS env (st.ls (AbsPath "/")) >>= \case
        Left (NoodleOSError TargetError m) -> m `shouldContain` "The plugin \"folder\" (a program noodleOS runs) isn't running"
        other -> expectationFailure (show other)
      threadDelay 2500000   -- restarted after 1 s
      r <- runNoodleOS env (st.ls (AbsPath "/"))
      either show (const "listed") r `shouldBe` "listed"

  it "a plugin that can is asked what changed since last time; one that can't is walked" do
    withPlugin examplePlugin [] \p -> withFolder \dir -> do
      env <- defaultEnv
      createDirectoryIfMissing True (dir </> "sub")
      Right t <- open env p dir
      Since ask _ <- pure (targetChanges t :: ChangeSource NoodleOS)
      (start, none) <- run env (ask Nothing)
      none `shouldBe` []
      threadDelay 20000
      writeFile (dir </> "sub" </> "new.txt") "x"
      (next, found) <- run env (ask (Just start))
      found `shouldBe` [Dirty (AbsPath "/sub")]
      -- From there on: nothing more.
      threadDelay 20000
      (_, later) <- run env (ask (Just next))
      later `shouldBe` []
    cmd <- patched $ unlines
      [ "plain_init = folder.METHODS['initialize']"
      , "def init(p):"
      , "    m = plain_init(p); m['supports']['changes'] = False; return m"
      , "folder.METHODS.update({'initialize': init})"
      ]
    withPlugin cmd [] \p -> withFolder \dir -> do
      env <- defaultEnv
      Right t <- open env p dir
      case targetChanges t :: ChangeSource NoodleOS of
        NoSignal -> pure ()
        _        -> expectationFailure "a plugin that doesn't say it can was asked for changes"

  it "what a target's service sends to its webhook goes to its plugin, which says whether it's taken" do
    env <- defaultEnv
    cmd <- patched $ unlines
      [ "plain_init = folder.METHODS['initialize']"
      , "def init(p):"
      , "    m = plain_init(p); m['supports']['webhook'] = True; return m"
      , "def webhook(p):"
      , "    if p.get('authorization') != 'Bearer right' or p['body'] != {'hello': 1}:"
      , "        raise folder.Fail('denied', 'not from the service')"
      , "folder.METHODS.update({'initialize': init, 'webhook': webhook})"
      ]
    let status = \case
          Left (HTTPError e) -> errHTTPCode e
          Left _             -> 0
          Right _            -> 200
        hook tid auth = status <$> runNoodleOS env (TargetSignIn.targetWebhook tid auth (Aeson.object [ ("hello", Aeson.Number 1) ]))
    withPlugin cmd [] \p -> withFolder \dir -> do
      Right t <- open env p dir
      atomically (writeTVar env.targets [(getTargetId t, t)])
      hook (getTargetId t) (Just "Bearer right") `shouldReturn` 200
      hook (getTargetId t) (Just "Bearer wrong") `shouldReturn` 403
      hook (getTargetId t) Nothing               `shouldReturn` 403
    -- A plugin that takes none, and a target that isn't a plugin's: no such webhook.
    withPlugin examplePlugin [] \p -> withFolder \dir -> do
      Right t <- open env p dir
      atomically (writeTVar env.targets [(getTargetId t, t)])
      hook (getTargetId t) (Just "Bearer right") `shouldReturn` 404
  where
    both' (a, b) = [a, b]
    xs ^.. f = f xs
