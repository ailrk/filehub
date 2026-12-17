module BackendSpec (spec) where

import Filehub.Prelude
import Data.ClientPath (AbsPath(..), Root(..))
import Filehub.Backend (Backend(..), SomeBackend(..), TargetDisplay(..), Capabilities(..), backends, lookupBackend, openTarget, targetConfig, targetDisplay, targetRoot, targetCapabilities)
import Filehub.Config (Config(..), TargetConfig(..), Targets(..))
import Filehub.Config.Toml (parseConfigFile, serializeConfig)
import Log (runLogT, mkLogger, LogLevel(..))
import System.Directory (getHomeDirectory, getTemporaryDirectory, removeFile)
import System.FilePath ((</>))
import Test.Hspec
import Text.Toml (TomlValue(..))


spec :: Spec
spec = describe "Filehub.Backend" do
  it "lists each backend once, by the name a [[target]] table uses" do
    let names = [ b.name | SomeBackend b <- backends ]
    names `shouldBe` ["fs", "s3", "webdav"]
    for_ names \n -> fmap (\(SomeBackend b) -> b.name) (lookupBackend [] n) `shouldBe` Just n

  it "loads a [[target]] through its backend, and saves it back the same" do
    withConfigFile "[[target]]\ntype = \"fs\"\nroot = \"/srv/files\"\n" \path -> do
      cfg <- parseConfigFile (Just path)
      cfg.targets.unTargets `shouldBe` [TargetConfig "fs" (map_singleton "root" (TString "/srv/files"))]
      withConfigFile' "saved" (txt_unpack (serializeConfig cfg)) \path' -> do
        again <- parseConfigFile (Just path')
        again.targets.unTargets `shouldBe` cfg.targets.unTargets

  it "reads the state file's place from `state`, with $VARS expanded" do
    home <- getHomeDirectory
    withConfigFile "state = \"$HOME/filehub-test.db\"\n" \path -> do
      cfg <- parseConfigFile (Just path)
      cfg.stateFile `shouldBe` Just (home </> "filehub-test.db")

  it "refuses a built-in type's missing setting when the config loads" do
    withConfigFile "[[target]]\ntype = \"fs\"\n" \path ->
      void (parseConfigFile (Just path)) `shouldThrow` anyIOException

  it "refuses an unknown type when targets are opened (it may be a backend plugin's)" do
    -- Loads: plugins aren't started yet, and the dynamic config never names them.
    withConfigFile "[[target]]\ntype = \"ftp\"\nhost = \"x\"\n" \path ->
      void (parseConfigFile (Just path))
    logger <- mkLogger "" (\_ -> pure ())
    r <- runLogT "test" logger LogAttention (openTarget [] "ftp" (map_singleton "host" (TString "x")))
    either (txt_unpack) (const "opened") r `shouldContain` "no [[backend_plugin]] provides it"

  it "opens a filesystem target, and answers for it without looking inside" do
    tmp <- getTemporaryDirectory
    logger <- mkLogger "" (\_ -> pure ())
    Right t <- runLogT "test" logger LogAttention (openTarget [] "fs" (map_singleton "root" (TString (txt_pack tmp))))
    targetRoot t `shouldBe` Root (AbsPath tmp)
    fmap (.location) (targetDisplay t) `shouldBe` Just (txt_pack tmp)
    fmap (.symlinks) (targetCapabilities t) `shouldBe` Just True
    targetConfig t `shouldBe` Just ("fs", map_singleton "root" (TString (txt_pack tmp)))
    Left _ <- runLogT "test" logger LogAttention (openTarget [] "nope" mempty)
    pure ()

  it "takes a WebDAV username from the URL, and never saves a password" do
    logger <- mkLogger "" (\_ -> pure ())
    Right t <- runLogT "test" logger LogAttention
      (openTarget [] "webdav" (map_singleton "url" (TString "https://me@example.com:pw@cloud.test/dav/files/")))
    targetConfig t `shouldBe` Just ("webdav", map_fromList
      [ ("url", TString "https://cloud.test/dav/files"), ("username", TString "me@example.com") ])
  where
    withConfigFile :: String -> (FilePath -> IO a) -> IO a
    withConfigFile = withConfigFile' "loaded"

    withConfigFile' :: String -> String -> (FilePath -> IO a) -> IO a
    withConfigFile' name body k = do
      tmp <- getTemporaryDirectory
      let path = tmp </> ("filehub-backend-spec-" <> name <> ".toml")
      writeFile path body
      r <- k path
      removeFile path
      pure r
