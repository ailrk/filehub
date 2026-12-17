-- | Regression tests for the filesystem storage and its handlers: path safety,
-- data loss, and operations that used to fail. Each test is one bug that was
-- reproduced by hand before it was fixed.
module Test.Api.Storage (spec) where

import NoodleOS.Prelude
import Control.Concurrent (threadDelay)
import Control.Exception (IOException)
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as LBS
import NoodleOS.Server qualified as NoodleOS
import Network.HTTP.Types (renderSimpleQuery, methodGet, methodPost, methodDelete, Header)
import Network.HTTP.Types.Status (statusCode)
import Network.Wai.Test (SResponse (..))
import System.Directory
import System.FilePath ((</>))
import Test.Hspec
import Test.Hspec.Wai
import UnliftIO.Process (readProcess)
import Util.Env (root, defaultEnv)


spec :: Spec
spec = before setup . after_ teardown . with (NoodleOS.application <$> defaultEnv) $ do

  describe "paths outside the root are refused" do
    it "serve, download: ../ cannot read outside the root" do
      for_ ["/serve?file=..%2Fnoodleos-test-outside%2Fsecret&target=" <> targetParam, "/download?file=..%2Fnoodleos-test-outside%2Fsecret&target=" <> targetParam] \url -> do
        res <- tget url
        liftIO do
          statusOf res `shouldSatisfy` (>= 400)
          LBS.toStrict (simpleBody res) `shouldNotSatisfy` BC.isInfixOf "SECRET"

    it "update: ../ cannot overwrite a file outside the root" do
      _ <- tform "/files/update" [("path", "../noodleos-test-outside/secret"), ("content", "pwned")]
      liftIO $ readFile (outside </> "secret") `shouldReturn` "SECRET"

    it "cd: ../ cannot enter a folder outside the root" do
      res <- tget "/cd?dir=..%2Fnoodleos-test-outside"
      liftIO $ statusOf res `shouldSatisfy` (>= 400)

    it "cd: the root itself can be entered (the breadcrumb's first item)" do
      _ <- tget "/cd?dir=dir1"
      tget "/cd?dir=." `shouldRespondWith` 200

    it "delete: ../ cannot delete outside the root, directly or through selected rows" do
      _ <- tdelete "/files/delete?file=..%2Fnoodleos-test-outside%2Fsecret"
      _ <- tform "/table/select" [("selected", "../noodleos-test-outside/secret")]
      _ <- tdelete "/files/delete?selected"
      liftIO do
        threadDelay 500000
        doesFileExist (outside </> "secret") `shouldReturn` True

    it "symlinks resolving outside the root are refused; inside the root they work" do
      -- through a linked folder, and a link straight to an outside file
      for_ ["/serve?file=link-out%2Fsecret", "/serve?file=link-secret", "/download?file=link-secret&target=" <> targetParam] \url -> do
        out <- tget url
        liftIO do
          statusOf out `shouldBe` 400
          LBS.toStrict (simpleBody out) `shouldNotSatisfy` BC.isInfixOf "SECRET"
      _ <- tform "/files/update" [("path", "link-secret"), ("content", "pwned")]
      liftIO $ readFile (outside </> "secret") `shouldReturn` "SECRET"
      inside <- tget "/serve?file=link-in"
      liftIO do
        statusOf inside `shouldBe` 200
        simpleBody inside `shouldBe` "test content"

  describe "/serve needs to know the target" do
    it "from ?target=, or from the X-NoodleOS-TargetId header" do
      byQuery <- request methodGet ("/serve?file=a&target=" <> targetParam) [] ""
      liftIO $ (statusOf byQuery, simpleBody byQuery) `shouldBe` (200, "test content")
      byHeader <- tget "/serve?file=a"
      liftIO $ (statusOf byHeader, simpleBody byHeader) `shouldBe` (200, "test content")

    it "with neither, or an unknown target, it's a 400 (no silent default)" do
      none <- request methodGet "/serve?file=a" [] ""
      liftIO $ statusOf none `shouldBe` 400
      unknown <- request methodGet "/serve?file=a&target=22222222-35ad-49bb-b118-8e8fc24abf80" [] ""
      liftIO $ statusOf unknown `shouldBe` 400

  describe "paste never loses data" do
    it "cutting a folder into its own subfolder is refused and the folder survives" do
      _ <- tget "/files/cut?file=dir2"
      _ <- tget "/cd?dir=dir2%2Fsubdir"
      _ <- tpost "/files/paste" ""
      liftIO do
        threadDelay 1000000
        doesFileExist (root </> "dir2/subdir/y") `shouldReturn` True

    it "a name conflict gets a new name instead of overwriting" do
      liftIO $ writeFile (root </> "dir1/a") "already here"
      _ <- tget "/files/copy?file=a"
      _ <- tget "/cd?dir=dir1"
      _ <- tpost "/files/paste" ""
      liftIO do
        doesFileExist (root </> "dir1/a (1)") `eventually` "dir1/a (1) to appear"
        readFile (root </> "dir1/a") `shouldReturn` "already here"

    it "copying into the same folder makes a copy; cutting there does nothing" do
      _ <- tget "/files/copy?file=a"
      _ <- tpost "/files/paste" ""
      liftIO $ doesFileExist (root </> "a (1)") `eventually` "a (1) to appear"
      _ <- tget "/files/cut?file=b"
      _ <- tpost "/files/paste" ""
      liftIO do
        threadDelay 1000000
        doesFileExist (root </> "b") `shouldReturn` True
        doesFileExist (root </> "b (1)") `shouldReturn` False

  describe "moving folders" do
    it "keeps symlinks as symlinks and doesn't loop on a link back up" do
      _ <- tform "/files/move" [("src", "loop"), ("tgt", "dir1")]
      liftIO do
        pathIsSymbolicLink (root </> "dir1/loop/up") `eventually'` "dir1/loop/up to be a symlink"
        doesDirectoryExist (root </> "dir1/loop/up/loop") `shouldReturn` True  -- through the link, not a copy
        doesPathExist (root </> "loop") `shouldReturn` False

  describe "operations that used to fail" do
    it "renames a folder" do
      _ <- tform "/files/rename" [("old", "dir1"), ("new", "renamed")]
      liftIO do
        doesFileExist (root </> "renamed/x") `shouldReturn` True
        doesPathExist (root </> "dir1") `shouldReturn` False

    it "refuses to rename onto an existing name with a 400" do
      res <- tform "/files/rename" [("old", "a"), ("new", "dir1")]
      liftIO do
        statusOf res `shouldBe` 400
        doesFileExist (root </> "a") `shouldReturn` True

    it "deletes a broken symlink" do
      _ <- tdelete "/files/delete?file=broken"
      liftIO $ (not <$> pathIsSymbolicLink' (root </> "broken")) `eventually` "broken to be gone"

    it "deletes a symlink to a folder without touching the folder" do
      _ <- tdelete "/files/delete?file=link-out"
      liftIO do
        (not <$> pathIsSymbolicLink' (root </> "link-out")) `eventually` "link-out to be gone"
        doesFileExist (outside </> "secret") `shouldReturn` True

    it "downloads a selection that includes a folder" do
      res <- tget ("/download?file=dir1&file=a&target=" <> targetParam)
      liftIO do
        statusOf res `shouldBe` 200
        LBS.take 2 (simpleBody res) `shouldBe` "PK"
        LBS.toStrict (simpleBody res) `shouldSatisfy` BC.isInfixOf "dir1/x"

    it "keeps a file's permissions when saving it, and creates uploads as 644" do
      liftIO $ setMode "a" "640"
      _ <- tform "/files/update" [("path", "a"), ("content", "edited")]
      liftIO $ modeOf "a" `shouldReturn` "640"
      _ <- request methodPost "/upload" (testTargetHeader <> [("Content-Type", "multipart/form-data; boundary=XX")]) multipart
      liftIO $ doesFileExist (root </> "up.txt") `eventually` "up.txt to be uploaded"
      liftIO $ modeOf "up.txt" `shouldReturn` "644"

    it "saving through a symlink writes the file it points to" do
      _ <- tform "/files/update" [("path", "link-in"), ("content", "through the link")]
      liftIO do
        pathIsSymbolicLink (root </> "link-in") `shouldReturn` True
        readFile (root </> "a") `shouldReturn` "through the link"

    it "zips of a folder skip symlinks instead of following them outside the root" do
      liftIO $ createDirectoryLink outside (root </> "dir1/out")
      -- One folder: entries relative to it. Several items: relative to the root.
      for_ [("/download?file=dir1&target=" <> targetParam, "x"), ("/download?file=dir1&file=a&target=" <> targetParam, "dir1/x")] \(url, entry) -> do
        res <- tget url
        liftIO do
          statusOf res `shouldBe` 200
          LBS.toStrict (simpleBody res) `shouldSatisfy` BC.isInfixOf entry
          LBS.toStrict (simpleBody res) `shouldNotSatisfy` BC.isInfixOf "SECRET"

    it "quotes the download file name" do
      liftIO $ writeFile (root </> "a b.txt") "x"
      res <- tget ("/download?file=a%20b.txt&target=" <> targetParam)
      liftIO $ lookup "Content-Disposition" (simpleHeaders res)
        `shouldBe` Just "attachment; filename=\"a b.txt\"; filename*=UTF-8''a%20b.txt"
  where
    multipart = LBS.fromStrict . BC.pack $ concat
      [ "--XX\r\nContent-Disposition: form-data; name=\"file\"; filename=\"up.txt\"\r\n"
      , "Content-Type: text/plain\r\n\r\nuploaded\r\n--XX--\r\n" ]


outside :: FilePath
outside = "/tmp/noodleos-test-outside"


targetParam :: ByteString
targetParam = "11111111-35ad-49bb-b118-8e8fc24abf80"


-- | The root holds: a, b, dir1/x, dir2/subdir/y, plus
--   link-in  -> a                      (a symlink inside the root)
--   link-out -> /tmp/noodleos-test-outside (a folder outside the root)
--   link-secret -> /tmp/noodleos-test-outside/secret (a file outside the root)
--   broken   -> a path that doesn't exist
--   loop/up  -> ..                     (a link back up the tree)
setup :: IO ()
setup = do
  for_ ["a", "b", "dir1/x", "dir2/subdir/y"] \f -> do
    createDirectoryIfMissing True (root </> takeDirectory' f)
    writeFile (root </> f) "test content"
  createDirectoryIfMissing True outside
  writeFile (outside </> "secret") "SECRET"
  createFileLink (root </> "a") (root </> "link-in")
  createDirectoryLink outside (root </> "link-out")
  createFileLink (outside </> "secret") (root </> "link-secret")
  createFileLink (root </> "does-not-exist") (root </> "broken")
  createDirectoryIfMissing True (root </> "loop")
  createDirectoryLink ".." (root </> "loop/up")
  where
    takeDirectory' f = case break (== '/') (reverse f) of
      (_, '/':dir) -> reverse dir
      _            -> ""


teardown :: IO ()
teardown = do
  removePathForcibly root
  removePathForcibly outside


testTargetHeader :: [Header]
testTargetHeader = [("X-NoodleOS-TargetId", "11111111-35ad-49bb-b118-8e8fc24abf80"), ("HX-Request", "true")]

tget :: ByteString -> WaiSession st SResponse
tget path = request methodGet path testTargetHeader ""

tpost :: ByteString -> LBS.ByteString -> WaiSession st SResponse
tpost path = request methodPost path testTargetHeader

tdelete :: ByteString -> WaiSession st SResponse
tdelete path = request methodDelete path testTargetHeader ""

tform :: ByteString -> [(ByteString, ByteString)] -> WaiSession st SResponse
tform path params =
  request methodPost path
    (testTargetHeader <> [("Content-Type", "application/x-www-form-urlencoded")])
    (LBS.fromStrict $ renderSimpleQuery False params)

statusOf :: SResponse -> Int
statusOf = statusCode . simpleStatus

modeOf :: FilePath -> IO String
modeOf f = filter (/= '\n') <$> readProcess "stat" ["-c", "%a", root </> f] ""

setMode :: FilePath -> String -> IO ()
setMode f mode = void $ readProcess "chmod" [mode, root </> f] ""

-- | Like pathIsSymbolicLink, but False when the path doesn't exist.
pathIsSymbolicLink' :: FilePath -> IO Bool
pathIsSymbolicLink' p = pathIsSymbolicLink p `catch` \(_ :: IOException) -> pure False

-- | Wait up to ~5 s for a background task to make the check true.
eventually :: IO Bool -> String -> IO ()
eventually check what = go (50 :: Int)
  where
    go 0 = expectationFailure ("timed out waiting for " <> what)
    go n = check >>= \ok -> unless ok (threadDelay 100000 >> go (n - 1))

eventually' :: IO Bool -> String -> IO ()
eventually' check = eventually (check `catch` \(_ :: IOException) -> pure False)
