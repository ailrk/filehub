-- | The SFTP plugin against OpenSSH's own sftp-server, run directly (no
-- network, no sign-in: what `ssh host -s sftp` would hand the plugin), on a
-- folder made for the test.
module Main (main) where

import Control.Exception (try)
import Control.Monad (forM_, void)
import Data.Aeson (Value(..), object, (.=))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Pair)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.IORef
import Data.List (sort)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Vector qualified as V
import NoodleOS.SFTP.Client (alive, connect, disconnect)
import NoodleOS.SFTP.Plugin (Env(..), newEnv, plugin, sshCommand, Settings(..))
import NoodleOS.Sidecar.Plugin (Call(..), Plugin(..), PluginError(..))
import System.Directory
import System.FilePath ((</>))
import System.Posix.Files (createSymbolicLink)
import Test.Hspec


-- | Where sftp-server is: distributions differ.
serverProgram :: IO (Maybe FilePath)
serverProgram = do
  found <- mapM (\p -> (\there -> if there then Just p else Nothing) <$> doesFileExist p)
    [ "/usr/lib/ssh/sftp-server", "/usr/lib/openssh/sftp-server", "/usr/libexec/openssh/sftp-server", "/usr/libexec/sftp-server" ]
  pure (foldr (\a b -> maybe b Just a) Nothing found)


data World = World { run :: Text -> [Pair] -> IO Value, upload :: Text -> [ByteString] -> IO Value
                   , download :: Text -> [Pair] -> IO ByteString, dir :: FilePath }


-- | A target on a new folder, and ways to ask things of it.
withWorld :: FilePath -> (World -> IO a) -> IO a
withWorld server k = do
  tmp <- getTemporaryDirectory
  let dir = tmp </> "noodleos-sftp-test"
  removePathForcibly dir
  createDirectoryIfMissing True dir
  env0 <- newEnv
  let p = plugin env0 { command = const (server, []) }
      call method params send receive = p.handle Call { method, params = object ([ "target" .= ("t" :: Text) ] <> params), send, receive }
      run method params = call method params (\_ -> pure ()) (pure Nothing)
      upload path pieces = do
        left <- newIORef pieces
        call "write" [ "path" .= path ] (\_ -> pure ()) (atomicModifyIORef' left \case { [] -> ([], Nothing); (x : xs) -> (xs, Just x) })
      download path params = do
        got <- newIORef []
        _ <- call "read" ([ "path" .= path ] <> params) (\b -> modifyIORef' got (b :)) (pure Nothing)
        BS.concat . reverse <$> readIORef got
  _ <- run "target/open" [ "config" .= object [ "host" .= ("example" :: Text), "folder" .= dir ] ]
  k World { run, upload, download, dir } <* run "target/close" [] <* removePathForcibly dir


field :: Text -> Value -> Maybe Value
field k = \case { Object o -> KeyMap.lookup (Key.fromText k) o; _ -> Nothing }

paths :: Value -> [Text]
paths = \case
  Array xs -> sort [ p | x <- V.toList xs, Just (String p) <- [field "path" x] ]
  _ -> []

refusedAs :: IO a -> IO Text
refusedAs act = (try act) >>= \case
  Left (PluginError kind _) -> pure kind
  Right _ -> pure "done"


main :: IO ()
main = serverProgram >>= \case
  Nothing -> putStrLn "no sftp-server here: nothing tested"
  Just server -> hspec (spec server)


spec :: FilePath -> Spec
spec server = describe "The SFTP plugin" do
  it "opens a folder there, and refuses one that isn't" do
    withWorld server \w -> do
      opened <- w.run "target/open" [ "config" .= object [ "host" .= ("files.example" :: Text), "user" .= ("ann" :: Text), "folder" .= w.dir ] ]
      field "name" opened `shouldBe` Just (String "noodleos-sftp-test")
      field "location" opened `shouldBe` Just (String ("sftp://ann@files.example" <> T.pack w.dir))
      refusedAs (w.run "target/open" [ "config" .= object [ "host" .= ("x" :: Text), "folder" .= (w.dir </> "nope") ] ]) `shouldReturn` "invalid_path"
      -- A host that would be read as an option of ssh's isn't one.
      refusedAs (w.run "target/open" [ "config" .= object [ "host" .= ("-oProxyCommand=x" :: Text) ] ]) `shouldReturn` "invalid_path"

  it "makes, lists, reads and writes files" do
    withWorld server \w -> do
      made <- w.run "newFolder" [ "path" .= ("/docs" :: Text) ]
      field "type" made `shouldBe` Just (String "dir")
      file <- w.run "newFile" [ "path" .= ("/docs/a.txt" :: Text) ]
      (field "type" file, field "size" file, field "mime" file) `shouldBe` (Just (String "file"), Just (Number 0), Just (String "text/plain"))
      refusedAs (w.run "newFile" [ "path" .= ("/docs/a.txt" :: Text) ]) `shouldReturn` "exists"
      -- More than is written or read at once, in pieces of odd sizes.
      let big = BS.pack (take (700 * 1024 + 13) (cycle [0 .. 250]))
      _ <- w.upload "/docs/big.bin" [ BS.take 300000 big, BS.drop 300000 big ]
      BS.readFile (w.dir </> "docs" </> "big.bin") >>= (`shouldBe` big)
      doesFileExist (w.dir </> "docs" </> "big.bin.noodleos-part") `shouldReturn` False
      w.download "/docs/big.bin" [] >>= (`shouldBe` big)
      w.download "/docs/big.bin" [ "offset" .= (200000 :: Int), "length" .= (150000 :: Int) ] >>= (`shouldBe` BS.take 150000 (BS.drop 200000 big))
      w.download "/docs/big.bin" [ "offset" .= BS.length big ] >>= (`shouldBe` "")
      -- Written again, it's replaced.
      _ <- w.upload "/docs/big.bin" [ "short" ]
      w.download "/docs/big.bin" [] >>= (`shouldBe` "short")
      listed <- w.run "list" [ "path" .= ("/docs" :: Text) ]
      paths listed `shouldBe` [ "/docs/a.txt", "/docs/big.bin" ]
      stat <- w.run "stat" [ "path" .= ("/docs/big.bin" :: Text) ]
      (field "size" stat, field "link" stat) `shouldBe` (Just (Number 5), Just (String "none"))
      refusedAs (w.run "stat" [ "path" .= ("/docs/none" :: Text) ]) `shouldReturn` "not_found"
      refusedAs (w.run "list" [ "path" .= ("/docs/a.txt" :: Text) ]) `shouldReturn` "not_found"

  it "shows a link as what it points to, or as broken, and copies it as a link" do
    withWorld server \w -> do
      createDirectory (w.dir </> "real")
      writeFile (w.dir </> "real" </> "f.txt") "hello"
      createSymbolicLink (w.dir </> "real") (w.dir </> "to-folder")
      createSymbolicLink "real/f.txt" (w.dir </> "to-file")
      createSymbolicLink "gone" (w.dir </> "dangling")
      let about path = w.run "stat" [ "path" .= (path :: Text) ] >>= \v -> pure (field "type" v, field "link" v, field "size" v)
      about "/to-folder" `shouldReturn` (Just (String "dir"), Just (String "link"), Nothing)
      about "/to-file" `shouldReturn` (Just (String "file"), Just (String "link"), Just (Number 5))
      about "/dangling" `shouldReturn` (Just (String "file"), Just (String "broken"), Nothing)
      -- Through the link, as noodleOS browses.
      paths <$> w.run "list" [ "path" .= ("/to-folder" :: Text) ] `shouldReturn` [ "/to-folder/f.txt" ]
      _ <- w.run "copyLink" [ "from" .= ("/to-file" :: Text), "to" .= ("/again" :: Text) ]
      getSymbolicLinkTarget (w.dir </> "again") `shouldReturn` "real/f.txt"
      refusedAs (w.run "copyLink" [ "from" .= ("/real/f.txt" :: Text), "to" .= ("/x" :: Text) ]) `shouldReturn` "invalid_path"

  it "renames, moves and deletes, and won't write over what's there" do
    withWorld server \w -> do
      forM_ [ "a", "b", "b/deep" ] \d -> createDirectory (w.dir </> d)
      forM_ [ "a/one.txt", "b/two.txt", "b/deep/three.txt" ] \f -> writeFile (w.dir </> f) "x"
      _ <- w.run "rename" [ "path" .= ("/a/one.txt" :: Text), "name" .= ("uno.txt" :: Text) ]
      doesFileExist (w.dir </> "a" </> "uno.txt") `shouldReturn` True
      refusedAs (w.run "rename" [ "path" .= ("/a/uno.txt" :: Text), "name" .= ("../up" :: Text) ]) `shouldReturn` "invalid_path"
      _ <- w.run "move" [ "moves" .= [ ("/a/uno.txt" :: Text, "/b/uno.txt" :: Text) ] ]
      doesFileExist (w.dir </> "b" </> "uno.txt") `shouldReturn` True
      writeFile (w.dir </> "a" </> "two.txt") "mine"
      refusedAs (w.run "move" [ "moves" .= [ ("/a/two.txt" :: Text, "/b/two.txt" :: Text) ] ]) `shouldReturn` "exists"
      readFile (w.dir </> "b" </> "two.txt") `shouldReturn` "x"
      -- A folder goes with everything in it; a link to a folder goes alone.
      createSymbolicLink (w.dir </> "a") (w.dir </> "b" </> "link-to-a")
      _ <- w.run "delete" [ "path" .= ("/b" :: Text) ]
      doesDirectoryExist (w.dir </> "b") `shouldReturn` False
      doesFileExist (w.dir </> "a" </> "two.txt") `shouldReturn` True
      refusedAs (w.run "delete" [ "path" .= ("/" :: Text) ]) `shouldReturn` "denied"

  it "keeps to its folder" do
    withWorld server \w -> do
      refusedAs (w.run "stat" [ "path" .= ("/../etc/passwd" :: Text) ]) `shouldReturn` "invalid_path"
      refusedAs (w.run "list" [ "path" .= ("/a/../.." :: Text) ]) `shouldReturn` "invalid_path"
      refusedAs (void (w.upload "/../outside" [ "x" ])) `shouldReturn` "invalid_path"

  it "says how full the disk is" do
    withWorld server \w -> do
      usage <- w.run "usage" []
      case (field "used" usage, field "total" usage) of
        (Just (Number used), Just (Number total)) -> (used >= 0, total > used) `shouldBe` (True, True)
        other -> expectationFailure (show other)

  it "starts a session again when one ended" do
    session <- connect server []
    alive session `shouldReturn` True
    disconnect session
    alive session `shouldReturn` False

  it "takes a port as text (what Settings sends) or as a number (what a config file may have)" do
    tmp  <- getTemporaryDirectory
    env0 <- newEnv
    let p = plugin env0 { command = const (server, []) }
        open port = p.handle Call
          { method = "target/open", send = \_ -> pure (), receive = pure Nothing
          , params = object [ "target" .= ("ported" :: Text), "config" .= object [ "host" .= ("example" :: Text), "folder" .= tmp, "port" .= (port :: Value) ] ] }
    refusedAs (open (Number 2222))   `shouldReturn` "done"
    refusedAs (open (String "2222")) `shouldReturn` "done"
    refusedAs (open (String "ssh"))  `shouldNotReturn` "done"
    refusedAs (open (Bool True))     `shouldNotReturn` "done"

  it "asks ssh for the SFTP subsystem, never for a password" do
    let settings = Settings { host = "files.example", user = Just "ann", port = Just 2222, folder = Nothing, identity = Just "/keys/id" }
    sshCommand settings `shouldBe` ("ssh", [ "-oBatchMode=yes", "-p", "2222", "-i", "/keys/id", "-s", "--", "ann@files.example", "sftp" ])
    sshCommand settings { user = Nothing, port = Nothing, identity = Nothing } `shouldBe` ("ssh", [ "-oBatchMode=yes", "-s", "--", "files.example", "sftp" ])
