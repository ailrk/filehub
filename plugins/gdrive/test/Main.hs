-- | The Google Drive plugin against a fake Drive (FakeDrive): every request
-- of the protocol, the naming of Drive's files as paths, sign-in, and
-- recovering from what Google does when it's busy.
module Main (main) where

import Control.Concurrent.STM
import Control.Exception (try)
import Control.Monad (forM_, void)
import Data.Aeson (Value(..), object, (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Pair)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base64.URL qualified as B64
import Data.IORef
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import FakeDrive
import NoodleOS.GDrive.Plugin (Env(..), newEnv, plugin)
import NoodleOS.Sidecar.Plugin (Call(..), Plugin(..), PluginError(..))
import NoodleOS.Sidecar.Protocol
import Network.HTTP.Client (defaultManagerSettings, newManager)
import Network.Wai.Handler.Warp (testWithApplication)
import Network.Wai.Handler.Warp qualified as Warp
import System.Directory (doesFileExist, getTemporaryDirectory, findExecutable)
import System.Environment (getEnvironment, lookupEnv)
import System.FilePath ((</>))
import System.IO (hClose, hFlush)
import System.Exit (ExitCode(..))
import System.Process
import Test.Hspec


data World = World { fake :: Fake, env :: Env, port :: Int, creds :: FilePath }


withWorld :: (World -> IO a) -> IO a
withWorld k = do
  fake <- newFake
  seed fake
  testWithApplication (pure (app fake)) \port -> do
    atomically (writeTVar fake.port port)
    manager <- newManager defaultManagerSettings
    env0 <- newEnv manager
    let here = "http://127.0.0.1:" <> show port
        env = env0 { base = here, chunkSize = 256 * 1024, signInAt = (here <> "/auth", here <> "/token") }
    creds <- credentialsFile port "user" (authorizedUser port "good")
    k World { fake, env, port, creds }


authorizedUser :: Int -> Text -> Value
authorizedUser port refresh = object
  [ "type" .= ("authorized_user" :: Text), "client_id" .= ("cid" :: Text), "client_secret" .= ("secret" :: Text)
  , "refresh_token" .= refresh, "token_uri" .= ("http://127.0.0.1:" <> T.pack (show port) <> "/token") ]


credentialsFile :: Int -> String -> Value -> IO FilePath
credentialsFile port name v = do
  tmp <- getTemporaryDirectory
  let path = tmp </> ("noodleos-gdrive-test-" <> show port <> "-" <> name <> ".json")
  BS.writeFile path (BS.toStrict (Aeson.encode v))
  pure path


-- | A request, as noodleOS would send it; what it sent back, and its answer.
request :: World -> Text -> [Pair] -> [ByteString] -> IO (Either PluginError Value, ByteString)
request w method params upload = do
  sent <- newIORef ""
  chunks <- newIORef upload
  let call = Call
        { method
        , params = object (("target" .= ("t1" :: Text)) : params)
        , send = \b -> modifyIORef' sent (<> b)
        , receive = atomicModifyIORef' chunks \case
            (c : cs) -> (cs, Just c)
            []       -> ([], Nothing)
        }
  r <- try ((plugin w.env).handle call)
  (r,) <$> readIORef sent


ok :: World -> Text -> [Pair] -> IO Value
ok w m ps = request w m ps [] >>= either (fail . show) pure . fst

failsWith :: World -> Text -> [Pair] -> IO PluginError
failsWith w m ps = request w m ps [] >>= either pure (fail . ("expected an error, got " <>) . show) . fst

openWith :: World -> [Pair] -> IO (Either PluginError Value)
openWith w settings = fst <$> request w "target/open" [ "config" .= object settings ] []

open :: World -> IO Value
open w = openWith w [ "credentials" .= w.creds ] >>= either (fail . show) pure


names :: Value -> [Text]
names = \case
  Array xs -> [ n | Object o <- foldr (:) [] xs, Just (String p) <- [KeyMap.lookup "path" o], let n = last (T.splitOn "/" p) ]
  _ -> []

field :: Text -> Value -> Maybe Value
field k = \case
  Object o -> KeyMap.lookup (Key.fromText k) o
  _ -> Nothing

entry :: Text -> Value -> Maybe Value
entry n = \case
  Array xs -> foldr (\v acc -> if (field "path" v >>= \case String p -> Just (last (T.splitOn "/" p)); _ -> Nothing) == Just n then Just v else acc) Nothing xs
  _ -> Nothing


-- | Runs the tests; with NOODLEOS_FAKE_DRIVE=<port>, serves the fake Drive
-- instead (seeded, signing in anyone), to try noodleOS against by hand.
main :: IO ()
main = lookupEnv "NOODLEOS_FAKE_DRIVE" >>= \case
  Just p -> do
    fake <- newFake
    seed fake
    atomically (writeTVar fake.port (read p))
    putStrLn ("fake Google Drive on http://127.0.0.1:" <> p <> " (token_uri: http://127.0.0.1:" <> p <> "/token)")
    Warp.run (read p) (app fake)
  Nothing -> tests


tests :: IO ()
tests = hspec do
  describe "signing in and opening a target" do
    it "opens My Drive with an authorized_user file, named for the account" do
      withWorld \w -> do
        v <- open w
        field "name" v `shouldBe` Just (String "My Drive")
        field "location" v `shouldBe` Just (String "gdrive://me@example.com/My Drive")

    it "opens a folder given by its link, or a shared drive" do
      withWorld \w -> do
        Right v <- openWith w [ "credentials" .= w.creds, "folder" .= ("https://drive.google.com/drive/folders/docsid?usp=sharing" :: Text) ]
        field "name" v `shouldBe` Just (String "docs")
        Right d <- openWith w [ "credentials" .= w.creds, "shared_drive" .= ("teamid" :: Text), "folder" .= ("" :: Text) ]
        field "name" d `shouldBe` Just (String "Team")
        ok w "usage" [] `shouldReturn` object []    -- shared drives have no quota

    it "refuses what isn't a folder, a credentials file, or a working sign-in, saying why" do
      withWorld \w -> do
        Left e1 <- openWith w [ "credentials" .= w.creds, "folder" .= ("innerid" :: Text) ]
        (e1.kind, e1.message) `shouldBe` ("invalid_path", "inner.txt isn't a folder")
        Left e2 <- openWith w [ "credentials" .= ("/no/such/file.json" :: Text) ]
        e2.kind `shouldBe` "invalid_path"
        revoked <- credentialsFile w.port "revoked" (authorizedUser w.port "revoked")
        Left e3 <- openWith w [ "credentials" .= revoked ]
        (e3.kind, e3.message) `shouldBe` ("denied", "Google refused the credentials: invalid_grant: Token has been expired or revoked.")
        Left e4 <- openWith w [ "credentials" .= w.creds, "folder" .= ("bad id!" :: Text) ]
        e4.kind `shouldBe` "invalid_path"
        client <- credentialsFile w.port "client" (object [ "installed" .= object [ "client_id" .= ("x" :: Text), "client_secret" .= ("y" :: Text) ] ])
        Left e5 <- openWith w [ "credentials" .= client ]
        T.unpack e5.message `shouldContain` "is an OAuth client file"

    it "signs in as a service account with a signed JWT, acting as the subject" do
      openssl <- findExecutable "openssl"
      case openssl of
        Nothing -> pendingWith "needs openssl to make a key"
        Just _ -> withWorld \w -> do
          pem <- readCreateProcess (proc "openssl" ["genpkey", "-algorithm", "RSA", "-pkeyopt", "rsa_keygen_bits:2048"]) { std_err = NoStream } ""
          sa <- credentialsFile w.port "sa" (object
            [ "type" .= ("service_account" :: Text), "client_email" .= ("bot@proj.iam.gserviceaccount.com" :: Text)
            , "private_key_id" .= ("k1" :: Text), "private_key" .= pem
            , "token_uri" .= ("http://127.0.0.1:" <> T.pack (show w.port) <> "/token") ])
          Right _ <- openWith w [ "credentials" .= sa, "subject" .= ("alice@example.com" :: Text) ]
          [jwt] <- readTVarIO w.fake.assertions
          (h, payload) <- case T.splitOn "." jwt of { [a, b, _] -> pure (a, b); _ -> fail "not a JWT" }
          let decode64 t = Aeson.decodeStrict (B64.decodeLenient (TE.encodeUtf8 t)) :: Maybe Value
          (decode64 h >>= field "alg") `shouldBe` Just (String "RS256")
          let claims = fromMaybe Null (decode64 payload)
          map (`field` claims) ["iss", "sub", "scope", "aud"] `shouldBe` map (Just . String)
            [ "bot@proj.iam.gserviceaccount.com", "alice@example.com", "https://www.googleapis.com/auth/drive"
            , "http://127.0.0.1:" <> T.pack (show w.port) <> "/token" ]

  describe "Drive as paths" do
    it "lists a folder across pages, naming files as a file system would" do
      withWorld \w -> do
        _ <- open w
        root <- ok w "list" [ "path" .= ("/" :: Text) ]
        names root `shouldMatchList` ["docs", "Report.docx", "huge.docx", "photo.jpg", "photo (~photo2id).jpg", "a∕b", "to-docs"]
        (entry "Report.docx" root >>= field "mime") `shouldBe` Just (String "application/vnd.openxmlformats-officedocument.wordprocessingml.document")
        (entry "to-docs" root >>= field "type", entry "to-docs" root >>= field "link") `shouldBe` (Just (String "dir"), Just (String "link"))
        (entry "photo.jpg" root >>= field "size") `shouldBe` Just (Number 5)
        (entry "docs" root >>= field "type") `shouldBe` Just (String "dir")

    it "finds files by path, through shortcuts too; not what isn't there" do
      withWorld \w -> do
        _ <- open w
        v <- ok w "stat" [ "path" .= ("/to-docs/inner.txt" :: Text) ]
        (field "path" v, field "size" v) `shouldBe` (Just (String "/to-docs/inner.txt"), Just (Number 6))
        (.kind) <$> failsWith w "stat" [ "path" .= ("/nope" :: Text) ] `shouldReturn` "not_found"
        (.kind) <$> failsWith w "stat" [ "path" .= ("/docs/../.." :: Text) ] `shouldReturn` "invalid_path"
        void (ok w "stat" [ "path" .= ("/a∕b" :: Text) ])

  describe "reading" do
    it "reads a file, or a range of it" do
      withWorld \w -> do
        _ <- open w
        (_, whole) <- request w "read" [ "path" .= ("/photo (~photo2id).jpg" :: Text), "stream" .= (1 :: Int) ] []
        whole `shouldBe` "second"
        (_, part) <- request w "read" [ "path" .= ("/docs/inner.txt" :: Text), "offset" .= (1 :: Int), "length" .= (3 :: Int), "stream" .= (1 :: Int) ] []
        part `shouldBe` "nsi"
        (_, past) <- request w "read" [ "path" .= ("/docs/inner.txt" :: Text), "offset" .= (100 :: Int), "stream" .= (1 :: Int) ] []
        past `shouldBe` ""

    it "exports a Google Doc, ranges cut from the export; too big ones are refused" do
      withWorld \w -> do
        _ <- open w
        (_, bytes) <- request w "read" [ "path" .= ("/Report.docx" :: Text), "stream" .= (1 :: Int) ] []
        bytes `shouldBe` "exported Report as application/vnd.openxmlformats-officedocument.wordprocessingml.document"
        (_, part) <- request w "read" [ "path" .= ("/Report.docx" :: Text), "offset" .= (9 :: Int), "length" .= (6 :: Int), "stream" .= (1 :: Int) ] []
        part `shouldBe` "Report"
        e <- failsWith w "read" [ "path" .= ("/huge.docx" :: Text), "stream" .= (1 :: Int) ]
        e.kind `shouldBe` "unsupported"

  describe "writing" do
    it "uploads in chunks, new files and new contents for old ones" do
      withWorld \w -> do
        _ <- open w
        let big = BS.pack (take (700 * 1024 + 3) (cycle [0 .. 250]))
        (r, _) <- request w "write" [ "path" .= ("/docs/big.bin" :: Text), "stream" .= (1 :: Int) ] (chunksOf 100000 big)
        either (fail . show) (const (pure ())) r
        Just f <- fileNamed w.fake "big.bin"
        (f.content == big, f.parents) `shouldBe` (True, ["docsid"])
        (_, back) <- request w "read" [ "path" .= ("/docs/big.bin" :: Text), "stream" .= (1 :: Int) ] []
        (back == big) `shouldBe` True
        (r2, _) <- request w "write" [ "path" .= ("/docs/big.bin" :: Text), "stream" .= (1 :: Int) ] ["new"]
        either (fail . show) (const (pure ())) r2
        Just f2 <- fileNamed w.fake "big.bin"
        (f2.fid, f2.content) `shouldBe` (f.fid, "new")
        (r3, _) <- request w "write" [ "path" .= ("/empty.txt" :: Text), "stream" .= (1 :: Int) ] []
        either (fail . show) (const (pure ())) r3
        fmap (.content) <$> fileNamed w.fake "empty.txt" `shouldReturn` Just ""

    it "resumes an upload whose chunk was cut off, from what Drive kept" do
      withWorld \w -> do
        _ <- open w
        atomically (writeTVar w.fake.chunkFaults 2)
        let big = BS.pack (take (600 * 1024) (cycle [1 .. 200]))
        (r, _) <- request w "write" [ "path" .= ("/resumed.bin" :: Text), "stream" .= (1 :: Int) ] (chunksOf 65536 big)
        either (fail . show) (const (pure ())) r
        Just f <- fileNamed w.fake "resumed.bin"
        (f.content == big) `shouldBe` True

    it "won't overwrite a Google Doc or a folder" do
      withWorld \w -> do
        _ <- open w
        (Left e1, _) <- request w "write" [ "path" .= ("/Report.docx" :: Text), "stream" .= (1 :: Int) ] ["x"]
        e1.kind `shouldBe` "denied"
        (Left e2, _) <- request w "write" [ "path" .= ("/docs" :: Text), "stream" .= (1 :: Int) ] ["x"]
        e2.kind `shouldBe` "exists"

  describe "changing things" do
    it "makes files and folders, once" do
      withWorld \w -> do
        _ <- open w
        v <- ok w "newFolder" [ "path" .= ("/docs/new" :: Text) ]
        (field "path" v, field "type" v) `shouldBe` (Just (String "/docs/new"), Just (String "dir"))
        f <- ok w "newFile" [ "path" .= ("/docs/new/n.txt" :: Text) ]
        field "mime" f `shouldBe` Just (String "text/plain")
        names <$> ok w "list" [ "path" .= ("/docs/new" :: Text) ] `shouldReturn` ["n.txt"]
        (.kind) <$> failsWith w "newFolder" [ "path" .= ("/docs/new" :: Text) ] `shouldReturn` "exists"

    it "renames and moves; a Google Doc keeps its extension out of its name" do
      withWorld \w -> do
        _ <- open w
        void (ok w "rename" [ "path" .= ("/Report.docx" :: Text), "name" .= ("Summary.docx" :: Text) ])
        fmap (.name) <$> fileNamed w.fake "Summary" `shouldReturn` Just "Summary"
        void (ok w "move" [ "moves" .= [[ "/photo.jpg" :: Text, "/docs/p.jpg" ]] ])
        Just p <- fileNamed w.fake "p.jpg"
        p.parents `shouldBe` ["docsid"]
        names <$> ok w "list" [ "path" .= ("/" :: Text) ] >>= (`shouldContain` ["photo.jpg"])   -- the other one has the name now
        (.kind) <$> failsWith w "rename" [ "path" .= ("/a∕b" :: Text), "name" .= ("docs" :: Text) ] `shouldReturn` "exists"
        (.kind) <$> failsWith w "rename" [ "path" .= ("/" :: Text), "name" .= ("x" :: Text) ] `shouldReturn` "denied"

    it "deletes to the trash, or for good when trash = false" do
      withWorld \w -> do
        _ <- open w
        void (ok w "delete" [ "path" .= ("/a∕b" :: Text) ])
        x <- Map.lookup "slashid" <$> readTVarIO w.fake.files
        fmap (.trashed) x `shouldBe` Just True
        Right _ <- openWith w [ "credentials" .= w.creds, "trash" .= False ]
        void (ok w "delete" [ "path" .= ("/docs/inner.txt" :: Text) ])
        Map.member "innerid" <$> readTVarIO w.fake.files `shouldReturn` False

    it "copies a shortcut as a new shortcut to the same place" do
      withWorld \w -> do
        _ <- open w
        void (ok w "copyLink" [ "from" .= ("/to-docs" :: Text), "to" .= ("/docs/again" :: Text) ])
        Just s <- fileNamed w.fake "again"
        (s.target, s.parents) `shouldBe` (Just "docsid", ["docsid"])

    it "tells the space used, and the quota" do
      withWorld \w -> do
        _ <- open w
        ok w "usage" [] `shouldReturn` object [ "used" .= (1234 :: Int), "total" .= (10000 :: Int) ]

  describe "when Google is busy, or the token runs out" do
    it "waits and tries again on 429 and 5xx" do
      withWorld \w -> do
        _ <- open w
        atomically (writeTVar w.fake.faults [429, 503])
        names <$> ok w "list" [ "path" .= ("/docs" :: Text) ] `shouldReturn` ["inner.txt"]

    it "gets a new token when Google stops taking the old one" do
      withWorld \w -> do
        _ <- open w
        issuedBefore <- readTVarIO w.fake.issued
        atomically (writeTVar w.fake.valid [])
        void (ok w "stat" [ "path" .= ("/docs" :: Text) ])
        readTVarIO w.fake.issued `shouldReturn` (issuedBefore + 1)

  describe "the program" do
    it "signs in from noodleOS: an address to sign in at, then a credential for what comes back" do
      withWorld \w -> do
        client <- credentialsFile w.port "client" (object [ "installed" .= object [ "client_id" .= ("cid" :: Text), "client_secret" .= ("secret" :: Text) ] ])
        let settings = object [ "client" .= client ]
            redirect = "http://localhost:5000/targets/t1/signed-in" :: Text
            begin = ok w "auth/begin" [ "config" .= settings, "redirect" .= redirect ] >>= \v -> case field "url" v of
              Just (String url) -> pure url
              other -> fail (show other)
            stateOf url = T.takeWhile (/= '&') (snd (T.breakOnEnd "state=" url))
            finish query = fst <$> request w "auth/finish" [ "config" .= settings, "query" .= object query ] []
        -- With a client and nobody signed in, opening says what's needed.
        Left needs <- openWith w [ "client" .= client ]
        needs.kind `shouldBe` "sign_in"
        url <- begin
        forM_ [ "/auth?", "client_id=cid", "redirect_uri=http%3A%2F%2Flocalhost%3A5000%2Ftargets%2Ft1%2Fsigned-in", "code_challenge=", "access_type=offline" ] \part ->
          (part, part `T.isInfixOf` url) `shouldBe` (part, True)
        -- An answer that isn't this sign-in's is refused, and ends it.
        Left wrong <- finish [ "code" .= ("the-code" :: Text), "state" .= ("someone-else" :: Text) ]
        wrong.kind `shouldBe` "denied"
        Left over <- finish [ "code" .= ("the-code" :: Text), "state" .= stateOf url ]
        T.unpack over.message `shouldContain` "no sign-in was under way"
        -- Google's refusal, and its code traded for the credential.
        url2 <- begin
        Left refused <- finish [ "error" .= ("access_denied" :: Text), "state" .= stateOf url2 ]
        T.unpack refused.message `shouldContain` "access_denied"
        url3 <- begin
        Right answer <- finish [ "code" .= ("the-code" :: Text), "state" .= stateOf url3 ]
        Just credential <- pure (field "credential" answer)
        field "refresh_token" credential `shouldBe` Just (String "good")
        -- Which opens the target, handed back by noodleOS.
        Right opened <- fst <$> request w "target/open" [ "config" .= settings, "credential" .= credential ] []
        field "name" opened `shouldBe` Just (String "My Drive")

    -- What others do to the Drive (NoodleOS.GDrive.Changes): Drive's feed names files; noodleOS is told folders.
    describe "says what changed since it was last asked" do
      let paths v = case field "changes" v of
            Just (Array xs) -> [ (p, field "below" c == Just (Bool True)) | c <- foldr (:) [] xs, Just (String p) <- [field "path" c] ]
            _               -> []
          cursorOf v = case field "cursor" v of { Just (String c) -> c; _ -> "" }
          since w cursor = ok w "changes/since" [ "cursor" .= cursor ]
          start w = cursorOf <$> ok w "changes/since" []
          file i name ps = FFile i name "text/plain" ps "x" epoch False Nothing

      it "nothing, from where it starts" do
        withWorld \w -> do
          _ <- open w
          v <- ok w "changes/since" []
          paths v `shouldBe` []
          since w (cursorOf v) >>= (`shouldBe` []) . paths

      it "the folder a new file is in; and no more the next time" do
        withWorld \w -> do
          _ <- open w
          _ <- ok w "list" [ "path" .= ("/" :: Text) ]
          from <- start w
          elsewhere w.fake ["n1"] (Map.insert "n1" (file "n1" "new.txt" ["docsid"]))
          v <- since w from
          paths v `shouldBe` [("/docs", False)]
          since w (cursorOf v) >>= (`shouldBe` []) . paths
          -- And the listing it kept of that folder is let go of.
          names <$> ok w "list" [ "path" .= ("/docs" :: Text) ] >>= (`shouldMatchList` ["inner.txt", "new.txt"])

      it "both folders of a file that moved, and the folder of one that's gone" do
        withWorld \w -> do
          _ <- open w
          _ <- ok w "list" [ "path" .= ("/" :: Text) ]
          _ <- ok w "list" [ "path" .= ("/docs" :: Text) ]
          from <- start w
          elsewhere w.fake ["innerid"] (Map.adjust (\x -> x { parents = ["rootid"] }) "innerid")
          v <- since w from
          paths v `shouldMatchList` [("/docs", False), ("/", False)]
          elsewhere w.fake ["innerid"] (Map.delete "innerid")
          since w (cursorOf v) >>= (`shouldBe` [("/", False)]) . paths

      it "everything under a folder that appeared, and many changes over several pages" do
        withWorld \w -> do
          _ <- open w
          from <- start w
          elsewhere w.fake ["f1", "f2", "f3", "f4", "f5"] \m -> foldr (\x -> Map.insert x.fid x) m
            [ FFile "f1" "moved-in" folder ["rootid"] "" epoch False Nothing
            , file "f2" "a.txt" ["f1"], file "f3" "b.txt" ["f1"], file "f4" "c.txt" ["docsid"], file "f5" "d.txt" ["docsid"] ]
          v <- since w from
          paths v `shouldMatchList` [("/", False), ("/moved-in", False), ("/docs", False), ("/moved-in", True)]

      it "a folder it never listed, by asking where it is; nothing for what's outside the target" do
        withWorld \w -> do
          Right _ <- openWith w [ "credentials" .= w.creds, "folder" .= ("docsid" :: Text) ]
          from <- start w
          elsewhere w.fake ["deepid", "d1", "o1"] \m -> foldr (\x -> Map.insert x.fid x) m
            [ FFile "deepid" "deep" folder ["docsid"] "" epoch False Nothing, file "d1" "in-deep.txt" ["deepid"], file "o1" "outside.txt" ["rootid"] ]
          v <- since w from
          paths v `shouldMatchList` [("/", False), ("/deep", False), ("/deep", True)]

      it "everything, when Drive won't go on from the cursor" do
        withWorld \w -> do
          _ <- open w
          v <- since w ("9999" :: Text)
          paths v `shouldBe` [("/", True)]
          since w (cursorOf v) >>= (`shouldBe` []) . paths

    it "speaks the protocol on stdin and stdout" do
      -- cabal puts it on PATH; Setup (Nix) leaves it where it was built.
      onPath <- findExecutable "noodleos-gdrive"
      built <- doesFileExist "dist/build/noodleos-gdrive/noodleos-gdrive"
      exe <- case onPath of
        Just p -> pure p
        Nothing | built -> pure "dist/build/noodleos-gdrive/noodleos-gdrive"
        Nothing -> fail "can't find the noodleos-gdrive program"
      withWorld \w -> do
        envNow <- getEnvironment
        (Just i, Just o, _, ph) <- createProcess (proc exe [])
          { std_in = CreatePipe, std_out = CreatePipe
          , env = Just (("NOODLEOS_GDRIVE_API", "http://127.0.0.1:" <> show w.port) : envNow) }
        buf <- newIORef ""
        let sendReq rid m p = BS.hPut i (encodeFrame (JsonFrame (encodeMessage (Request rid m p)))) >> hFlush i
            recv = do
              b <- readIORef buf
              case decodeFrame b of
                Right (Just (JsonFrame body, rest)) -> writeIORef buf rest >> either (fail . show) pure (messageFromJSON body)
                Right (Just (_, rest)) -> writeIORef buf rest >> recv
                Right Nothing -> BS.hGetSome o 65536 >>= \more -> if BS.null more then fail "closed" else writeIORef buf (b <> more) >> recv
                Left e -> fail (show e)
        sendReq 1 "initialize" (object [ "protocol" .= (1 :: Int) ])
        Response 1 (Right m) <- recv
        field "label" m `shouldBe` Just (String "Google Drive")
        sendReq 2 "target/open" (object [ "target" .= ("t" :: Text), "config" .= object [ "credentials" .= w.creds ] ])
        Response 2 (Right _) <- recv
        sendReq 3 "list" (object [ "target" .= ("t" :: Text), "path" .= ("/docs" :: Text) ])
        Response 3 (Right v) <- recv
        names v `shouldBe` ["inner.txt"]
        hClose i
        waitForProcess ph >>= (`shouldBe` ExitSuccess)
  where
    chunksOf n bs
      | BS.null bs = []
      | otherwise  = let (a, b) = BS.splitAt n bs in a : chunksOf n b

