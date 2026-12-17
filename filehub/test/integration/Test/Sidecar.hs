{-# LANGUAGE LambdaCase #-}
-- | Backend plugins, against the example plugin (examples/backend-plugin/folder.py)
-- and versions of it that misbehave.
module Test.Sidecar (spec) where

import Filehub.Prelude
import Conduit (runConduitRes, sinkLazy, yieldMany, (.|))
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.ClientPath (AbsPath(..))
import Data.File (File(..), FileContent(..), FileType(..), defaultFileWithContent)
import Data.DiskUsage (DiskUsage(..))
import Filehub.Backend (Backend(..), SomeBackend(..), lookupBackend, openTarget, openTargetAtStartup, targetDisplay, targetStorage, targetUsage, TargetDisplay(..))
import Filehub.Error (FilehubError(..), Error'(..))
import Filehub.Sidecar.Client (Plugin(..), PluginConfig(..), Manifest(..), Supports(..), startPlugin, stopPlugin)
import Filehub.Storage (Storage(..))
import Filehub.Types (Env(..))
import Log (runLogT, LogLevel(..))
import System.Directory (createDirectoryIfMissing, doesFileExist, getTemporaryDirectory, removePathForcibly)
import System.Environment (setEnv)
import System.FilePath ((</>))
import Control.Concurrent (threadDelay)
import Text.Toml (TomlValue(..))
import Target.Types (AnyTarget)
import Test.Hspec
import Filehub.Monad (Filehub, runFilehub)
import Util.Env (defaultEnv)


examplePlugin :: [String]
examplePlugin = ["python3", "../examples/backend-plugin/folder.py"]


-- | The examplePlugin plugin with some methods replaced (Python, appended to it).
patched :: String -> IO [String]
patched body = do
  tmp <- getTemporaryDirectory
  let path = tmp </> "filehub-test-plugin.py"
  writeFile path $ unlines
    [ "import sys; sys.path.insert(0, '../examples/backend-plugin')"
    , "import folder"
    , body
    , "folder.main()"
    ]
  pure ["python3", path]


withPlugin :: [String] -> [String] -> (Plugin -> IO a) -> IO a
withPlugin cmd env k = do
  started <- startPlugin (\_ -> pure ()) PluginConfig { typeName = "folder", command = cmd, env = env }
  case started of
    Left e  -> fail (txt_unpack e)
    Right p -> k p <* stopPlugin p


withFolder :: (FilePath -> IO a) -> IO a
withFolder k = do
  tmp <- getTemporaryDirectory
  let dir = tmp </> "filehub-sidecar-test"
  removePathForcibly dir
  createDirectoryIfMissing True dir
  k dir <* removePathForcibly dir


open :: Env -> Plugin -> FilePath -> IO (Either Text AnyTarget)
open env p dir = runLogT "test" env.logger LogAttention
  (openTarget [p] "folder" (map_singleton "root" (TString (txt_pack dir))))


run :: Env -> Filehub a -> IO a
run env act = runFilehub env act >>= either (fail . show) pure


spec :: Spec
spec = describe "Backend plugins" do
  it "the handshake makes a backend of the plugin's type" do
    withPlugin examplePlugin [] \p -> do
      p.manifest.label `shouldBe` "Folder (example plugin)"
      p.manifest.supports.folders `shouldBe` True
      fmap (\(SomeBackend b) -> b.name) (lookupBackend [p] "folder") `shouldBe` Just "folder"
      isNothing (lookupBackend [] "folder") `shouldBe` True

  it "a program that isn't there, or doesn't speak the protocol, is refused with a reason" do
    Left e1 <- startPlugin (\_ -> pure ()) PluginConfig { typeName = "x", command = ["/no/such/program"], env = [] }
    txt_unpack e1 `shouldContain` "can't start"
    Left e2 <- startPlugin (\_ -> pure ()) PluginConfig { typeName = "x", command = ["python3", "-c", "import time; time.sleep(60)"], env = [] }
    txt_unpack e2 `shouldContain` "handshake"

  it "the plugin checks the target's settings; its error is reported" do
    env <- defaultEnv
    withPlugin examplePlugin [] \p -> do
      r <- try @_ @FilehubError (open env p "/no/such/folder")
      either show (const "opened") r `shouldContain` "no such folder"

  it "at startup, a target that won't open is kept, not connected, and works once it can" do
    env <- defaultEnv
    withPlugin examplePlugin [] \p -> withFolder \dir -> do
      let later = dir </> "later"
      Right t <- runLogT "test" env.logger LogAttention
        (openTargetAtStartup [p] "folder" (map_singleton "root" (TString (txt_pack later))))
      fmap (.location) (targetDisplay t) `shouldSatisfy` maybe False ("not connected" `txt_isPrefixOf`)
      Just st <- pure (targetStorage t)
      runFilehub env (st.ls (AbsPath "/")) >>= \case
        Left (FilehubError TargetError m) -> m `shouldContain` "no such folder"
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
      (.name) <$> targetDisplay t `shouldBe` Just "filehub-sidecar-test"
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
      BS.take 2 (lBS_toStrict zipped) `shouldBe` "PK"   -- zipped by Filehub: the plugin doesn't
      usage <- run env (targetUsage t)
      fmap (\u -> u.used > 0) usage `shouldBe` Just True

  it "the plugin's errors come through as Filehub's" do
    env <- defaultEnv
    withPlugin examplePlugin [] \p -> withFolder \dir -> do
      Right t <- open env p dir
      Just st <- pure (targetStorage t)
      writeFile (dir </> "x") ""
      runFilehub env (st.get (AbsPath "/missing")) >>= \case
        Left (FilehubError InvalidPath m) -> m `shouldContain` "no such file"
        other -> expectationFailure (show other)
      runFilehub env (st.new (AbsPath "/x")) >>= \case
        Left (FilehubError FileExists _) -> pure ()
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
      runFilehub env (st.ls (AbsPath "/")) >>= \case
        Left (FilehubError TargetError m) -> m `shouldContain` "bad answer"
        other -> expectationFailure (show other)
      runFilehub env (st.get (AbsPath "/a")) >>= \case
        Left (FilehubError TargetError m) -> m `shouldContain` "bad answer"
        other -> expectationFailure (show other)

  it "a plugin sees only the environment variables its config names" do
    env <- defaultEnv
    setEnv "FILEHUB_TEST_ALLOWED" "1"
    setEnv "FILEHUB_TEST_SECRET" "2"
    cmd <- patched "import os; folder.METHODS['target/open'] = lambda p: {'name': 'env', 'location': ','.join(sorted(os.environ))}"
    let seenWith allowed = withPlugin cmd allowed \p -> do
          Right t <- open env p "/"
          pure (maybe [] (txt_splitOn "," . (.location)) (targetDisplay t))
    -- With nothing named: only PATH, HOME and what the interpreter sets for
    -- itself (LC_CTYPE, Nix's PYTHONNOUSERSITE, …). Naming one adds just it.
    bare   <- seenWith []
    named  <- seenWith ["FILEHUB_TEST_ALLOWED"]
    filter (`elem` ["FILEHUB_TEST_ALLOWED", "FILEHUB_TEST_SECRET"]) bare `shouldBe` []
    filter (`notElem` bare) named `shouldBe` ["FILEHUB_TEST_ALLOWED"]

  it "a plugin that crashes is started again, its targets reopened" do
    env <- defaultEnv
    -- Crashes on the first list after starting; the restarted one has the flag file.
    tmp <- getTemporaryDirectory
    let flag = tmp </> "filehub-test-crashed"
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
      runFilehub env (st.ls (AbsPath "/")) >>= \case
        Left (FilehubError TargetError m) -> m `shouldContain` "unavailable"
        other -> expectationFailure (show other)
      threadDelay 2500000   -- restarted after 1 s
      r <- runFilehub env (st.ls (AbsPath "/"))
      either show (const "listed") r `shouldBe` "listed"
  where
    both' (a, b) = [a, b]
    xs ^.. f = f xs
