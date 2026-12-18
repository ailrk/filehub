module StoreSpec (spec) where

import NoodleOS.Prelude
import Data.Aeson (Value(..), object, (.=))
import Data.Time.Clock (getCurrentTime)
import NoodleOS.Store (Store(..), Collection(..), Log(..), CollectionName(..))
import NoodleOS.Store.SQLite qualified as SQLite
import System.Directory (getTemporaryDirectory, removeFile, doesFileExist)
import System.FilePath ((</>))
import Database.SQLite.Simple qualified as Sqlite
import Test.Hspec
import Data.ClientPath (ClientPath(..))
import Data.UUID qualified as UUID
import NoodleOS.History qualified as History
import NoodleOS.Session.Types (SessionId(..), sessionKey)
import NoodleOS.Target.Types (TargetId(..))


tid :: TargetId
tid = TargetId UUID.nil


spec :: Spec
spec = describe "NoodleOS.Store.SQLite" do
  it "keeps documents by key: put, replace, delete, list in order" do
    s <- SQLite.open ":memory:"
    let c = s.collection SharedLinks
    c.put "b" (Number 1)
    c.put "a" (String "x")
    c.put "b" (Number 2)
    c.get "b" `shouldReturn` Just (Number 2)
    c.list `shouldReturn` [("b", Number 2), ("a", String "x")]
    c.delete "b"
    c.get "b" `shouldReturn` Nothing
    s.close

  it "replaces collections all at once" do
    s <- SQLite.open ":memory:"
    (s.collection Targets).put "old" Null
    s.replace [(Targets, [("t1", object ["type" .= ("fs" :: Text)])]), (Settings, [("theme", String "dark")])]
    (s.collection Targets).list `shouldReturn` [("t1", object ["type" .= ("fs" :: Text)])]
    (s.collection Settings).get "theme" `shouldReturn` Just (String "dark")
    s.close

  it "logs in order, gives the latest, trims the oldest" do
    s <- SQLite.open ":memory:"
    now <- getCurrentTime
    for_ [1 .. 10 :: Int] \n -> s.history.append now (Number (fromIntegral n))
    s.history.recent 3 `shouldReturn` map Number [8, 9, 10]
    s.history.trim 4
    s.history.recent 100 `shouldReturn` map Number [7, 8, 9, 10]
    s.close

  it "history lasts: a restart keeps the entries, numbering on, no session id in them" do
    s <- SQLite.open ":memory:"
    h1 <- History.newHistory s.history
    let Just sidUuid = UUID.fromText "5e55105e-0000-4000-8000-000000000001"
        sid = SessionId sidUuid
    for_ [1 .. 3 :: Int] \n -> do
      eid <- History.nextId h1
      now <- getCurrentTime
      History.addEntry h1 History.HistoryEntry
        { entryId = eid, timestamp = now, session = sessionKey sid, user = Just "someone", succeeded = True
        , operation = History.OpRename tid (ClientPath "/a") (ClientPath ("/b" <> show n)) }
    h2 <- History.newHistory s.history
    entries <- History.getHistory h2
    map (.operation) entries `shouldBe` [ History.OpRename tid (ClientPath "/a") (ClientPath ("/b" <> show n)) | n <- [3, 2, 1 :: Int] ]
    map (.user) entries `shouldBe` replicate 3 (Just "someone")   -- whose each was is kept too
    History.nextId h2 `shouldReturn` 3
    raw <- s.history.recent 10
    any (txt_isInfixOf (UUID.toText sidUuid) . txt_show) raw `shouldBe` False
    s.close

  it "a state file lasts, with auto_vacuum on and its schema version set" do
    tmp <- getTemporaryDirectory
    let path = tmp </> "noodleos-store-spec.db"
    exists <- doesFileExist path
    when exists (removeFile path)
    s1 <- SQLite.open path
    (s1.collection Sessions).put "k" (String "v")
    s1.close
    s2 <- SQLite.open path
    (s2.collection Sessions).get "k" `shouldReturn` Just (String "v")
    s2.close
    conn <- Sqlite.open path
    Sqlite.query_ conn "PRAGMA auto_vacuum" `shouldReturn` [Sqlite.Only (1 :: Int)]   -- FULL
    Sqlite.query_ conn "PRAGMA user_version" `shouldReturn` [Sqlite.Only (13 :: Int)]
    Sqlite.close conn
    removeFile path
