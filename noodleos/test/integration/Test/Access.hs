{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
-- | Grants, enforced at a session's storage (NoodleOS.Access).
module Test.Access (spec) where

import NoodleOS.Prelude
import Data.ByteString qualified as B
import Data.ByteString.Lazy qualified as LB
import Data.ClientPath (AbsPath(..), ClientPath(..), Root(..))
import NoodleOS.Server.Handler (ConfirmLogin(..), ConfirmReadOnly(..))
import NoodleOS.Server.File qualified as File
import NoodleOS.History qualified as Record
import UnliftIO (tryAny)
import NoodleOS.History (HistoryEntry(..))
import NoodleOS.History (Operation(..), recordHistory)
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Foldable (toList)
import Data.List (sort)
import NoodleOS.Server.Admin qualified as Admin
import Data.Aeson.Key qualified as Key
import NoodleOS.Auth.Simple qualified as Auth.Simple
import NoodleOS.Room qualified as Room
import NoodleOS.Types (LoginForm(..), UpdatedFile(..))
import NoodleOS.Server.People qualified as People
import NoodleOS.Server.Profile qualified as Profile
import NoodleOS.Avatar (Avatar(..))
import NoodleOS.Avatar qualified as Avatar
import NoodleOS.Room.Types (Room(..))
import NoodleOS.Server.Presence qualified as Presence
import NoodleOS.Server.Workspace qualified as Workspace
import NoodleOS.Server.History qualified as History
import NoodleOS.Server.SharedLink (linkStorage)
import NoodleOS.SharedLink (SharedLink(..), SharedLinkType(..), createSharedLink)
import Lucid (renderBS)
import Data.File (File(..), FileContent(..), defaultFileWithContent)
import Data.Set qualified as Set
import NoodleOS.Access (Access(..), Grant(..), Right(..), User(..), allows, visible, within)
import NoodleOS.Auth.Types (AuthId, PasswordHash(..), authIdKey)
import NoodleOS.Error (NoodleOSError(..), Error'(..))
import NoodleOS.Monad (NoodleOS, runNoodleOS)
import NoodleOS.Session qualified as Session
import NoodleOS.Session.Types (Session(..), SessionId)
import NoodleOS.Storage (Storage(..))
import NoodleOS.Types (Env(..))
import NoodleOS.Users qualified as Users
import NoodleOS.Setup qualified as Setup
import System.Directory (createDirectoryIfMissing, createDirectoryLink, createFileLink, removePathForcibly)
import Data.Maybe (fromJust)
import Data.UUID qualified as UUID
import NoodleOS.Target.File (Target(..))
import NoodleOS.Target.Types (AnyTarget(..), TargetId(..))
import Test.Hspec
import Util.Env (defaultEnv, root, tid)


run :: Env -> NoodleOS a -> IO a
run env act = runNoodleOS env act >>= either (fail . show) pure

deniedIn :: Env -> NoodleOS a -> IO Bool
deniedIn env act = runNoodleOS env act <&> \case
  Left (NoodleOSError PermissionDenied _) -> True
  _ -> False


-- | An Env that asks for logins (with one admin, "root"), and a folder to work in:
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
  -- An admin exists: noodleOS asks who you are (without users or a secret, everyone may do everything).
  atomically (writeTVar env0.users (map_fromList
    [(admin, User { name = "root", email = Nothing, provider = Nothing, password = Nothing, admin = True, isRoot = True, grants = [] })]))
  pure (env0 { loginRequired = True, setupSecret = Just "test-setup-secret" }, admin)


-- | A session logged in as a user with these grants on the test target.
sessionOf :: Env -> Text -> [(FilePath, [Right])] -> IO SessionId
sessionOf env name grants = run env do
  let aid = Users.passwordUserId name
  Users.putUser aid User { name, email = Nothing, provider = Nothing, password = Nothing, admin = False, isRoot = False
                         , grants = [ Grant { target = tid, path, rights = Set.fromList rs } | (path, rs) <- grants ] }
  s <- Session.newSession
  Session.modifySession s.sessionId \s' -> pure (s' :: Session) { authId = Just aid }
  pure s.sessionId


storageOf :: Env -> SessionId -> IO (Storage NoodleOS)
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

  it "a request that names no target lands on one the user sees" do
    (env, _) <- setup
    -- Another target, listed first, that the user holds nothing in.
    let other = TargetId (fromJust (UUID.fromString "00000000-35ad-49bb-b118-8e8fc24abf80"))
    atomically (modifyTVar' env.targets
      ((other, AnyTarget FileBackend { targetId = other, targetName = Nothing, root = Root (AbsPath root) }) :))
    reader <- sessionOf env "reader" [("/docs", [List])]
    run env (Session.firstTargetId reader) `shouldReturn` tid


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
    -- Write adds; replacing what's there destroys it, which takes delete too.
    deniedIn env (st.write defaultFileWithContent { path = AbsPath (root <> "docs/a.txt"), content = FileContentRaw "gone" }) `shouldReturn` True
    readFile (root <> "docs/a.txt") `shouldReturn` "a"
    editor <- sessionOf env "editor" [("docs", [List, Read, Write, Delete])]
    stE <- storageOf env editor
    deniedIn env (stE.write defaultFileWithContent { path = AbsPath (root <> "docs/a.txt"), content = FileContentRaw "new" }) `shouldReturn` False

  it "a symlink in a granted folder doesn't lead out of the grant" do
    (env, _) <- setup
    createFileLink (root <> "private/secret.txt") (root <> "docs/shortcut.txt")
    createDirectoryLink (root <> "private") (root <> "docs/way-out")
    sid <- sessionOf env "reader" [("docs", [List, Read])]
    st <- storageOf env sid
    -- The links are there to see, but not to follow.
    names <- run env (map (.path) <$> st.ls (AbsPath (root <> "docs")))
    length names `shouldBe` 3
    link <- run env (st.get (AbsPath (root <> "docs/shortcut.txt")))
    deniedIn env (st.readStream link Nothing Nothing) `shouldReturn` True
    deniedIn env (st.download (AbsPath (root <> "docs/shortcut.txt"))) `shouldReturn` True
    deniedIn env (st.ls (AbsPath (root <> "docs/way-out"))) `shouldReturn` True
    run env (st.isDirectory (AbsPath (root <> "docs/way-out"))) `shouldReturn` False
    -- A file that's really in the grant still reads.
    f <- run env (st.get (AbsPath (root <> "docs/a.txt")))
    deniedIn env (st.readStream f Nothing Nothing) `shouldReturn` False
    -- Deleting a link deletes the link, wherever it points: allowed with the
    -- right in its own folder, and what it pointed to is untouched.
    cleaner <- sessionOf env "cleaner" [("docs", [List, Delete])]
    stC <- storageOf env cleaner
    deniedIn env (stC.delete (AbsPath (root <> "docs/shortcut.txt"))) `shouldReturn` False
    deniedIn env (stC.delete (AbsPath (root <> "docs/way-out"))) `shouldReturn` False
    readFile (root <> "private/secret.txt") `shouldReturn` "s"

  it "a grant on a folder that is a symlink covers what it leads to" do
    (env, _) <- setup
    createDirectoryLink (root <> "private") (root <> "alias")
    sid <- sessionOf env "viaLink" [("alias", [List, Read])]
    st <- storageOf env sid
    inside <- run env (map (.path) <$> st.ls (AbsPath (root <> "alias")))
    inside `shouldBe` [AbsPath (root <> "alias/secret.txt")]
    f <- run env (st.get (AbsPath (root <> "alias/secret.txt")))
    deniedIn env (st.readStream f Nothing Nothing) `shouldReturn` False

  it "a share link can do no more than its maker, and goes with their right" do
    (env, _) <- setup
    writeFile (root <> "docs/b.txt") "b"
    createFileLink (root <> "private/secret.txt") (root <> "docs/shortcut.txt")
    sharer <- sessionOf env "sharer" [("docs", [List, Read, Share])]
    Just target <- lookup tid <$> readTVarIO env.targets
    let maker = Users.passwordUserId "sharer"
        linkTo path = do
          st   <- storageOf env sharer
          file <- run env (st.get (AbsPath path))
          (\l -> (l :: SharedLink) { creator = Just maker }) <$> createSharedLink file tid Indefinite True Nothing
    link <- linkTo (root <> "docs")
    st   <- run env (linkStorage link target)
    -- The folder, and what's in it: nothing beside it, nothing a symlink leads to.
    inside <- run env (map (.path) <$> st.ls (AbsPath (root <> "docs")))
    length inside `shouldBe` 3
    deniedIn env (st.ls (AbsPath root)) `shouldReturn` False        -- the way down only…
    run env (map (.path) <$> st.ls (AbsPath root)) `shouldReturn` [AbsPath (root <> "docs")]
    deniedIn env (st.get (AbsPath (root <> "private/secret.txt"))) `shouldReturn` True
    shortcut <- run env (st.get (AbsPath (root <> "docs/shortcut.txt")))
    deniedIn env (st.readStream shortcut Nothing Nothing) `shouldReturn` True
    -- Read only, whatever its maker may do.
    deniedIn env (st.delete (AbsPath (root <> "docs/b.txt"))) `shouldReturn` True
    -- A link to one file is that file.
    one <- linkTo (root <> "docs/a.txt")
    stOne <- run env (linkStorage one target)
    deniedIn env (stOne.get (AbsPath (root <> "docs/b.txt"))) `shouldReturn` True
    -- The right taken away: the link stops working. Given back: it works again.
    let refused l = runNoodleOS env (linkStorage l target) <&> \case { Left (HTTPError _) -> True; _ -> False }
    _ <- sessionOf env "sharer" [("docs", [List, Read])]
    refused link `shouldReturn` True
    _ <- sessionOf env "sharer" [("docs", [List, Read, Share])]
    refused link `shouldReturn` False
    -- Its maker removed: gone for good.
    run env (Users.removeUser maker)
    refused link `shouldReturn` True
    -- A link without a maker (made without logins, or before makers): as before.
    refused link { creator = Nothing } `shouldReturn` False

  it "history: a user sees their own operations, an admin everyone's and whose" do
    (env, admin) <- setup
    alice <- sessionOf env "alice" [("docs", [List, Read, Write])]
    bob   <- sessionOf env "bob"   [("docs", [List, Read, Write])]
    adminSession <- run env do
      s <- Session.newSession
      Session.modifySession s.sessionId \s' -> pure (s' :: Session) { authId = Just admin }
      pure s.sessionId
    run env do
      recordHistory alice (OpNewFile tid (ClientPath "docs%2Falices.txt")) True
      recordHistory bob   (OpNewFile tid (ClientPath "docs%2Fbobs.txt")) True
    let shown sid = LB.toStrict . renderBS <$> run env (History.history sid ConfirmLogin)
        has needle page = needle `B.isInfixOf` page
    a <- shown alice
    (has "alices.txt" a, has "bobs.txt" a) `shouldBe` (True, False)
    b <- shown bob
    (has "alices.txt" b, has "bobs.txt" b) `shouldBe` (False, True)
    all' <- shown adminSession
    (has "alices.txt" all', has "bobs.txt" all', has ">alice<" all', has ">bob<" all') `shouldBe` (True, True, True, True)

  it "an admin sees where a user is signed in, and can log them out everywhere" do
    (env, admin) <- setup
    carol <- sessionOf env "carol" [("docs", [List])]
    adminSession <- run env do
      s <- Session.newSession
      Session.modifySession s.sessionId \s' -> pure (s' :: Session) { authId = Just admin }
      pure s.sessionId
    let key = authIdKey (Users.passwordUserId "carol")
        sessionsIn state = LB.toStrict (Aeson.encode state)
    signedIn <- run env (Admin.adminState adminSession ConfirmLogin)
    ("\"sessions\":[{" `B.isInfixOf` sessionsIn signedIn) `shouldBe` True
    -- Not for anyone but an admin.
    deniedIn env (Admin.adminLogoutUser key carol ConfirmLogin) `shouldReturn` True
    signedOut <- run env (Admin.adminLogoutUser key adminSession ConfirmLogin)
    ("\"sessions\":[]" `B.isInfixOf` sessionsIn signedOut) `shouldBe` True
    -- Their name is what they log in with: it can't be changed under them.
    let renamed = Aeson.object [ "id" Aeson..= key, "name" Aeson..= ("caroline" :: Text), "admin" Aeson..= False ]
    runNoodleOS env (Admin.adminPutUser adminSession ConfirmLogin renamed) >>= \case
      Left (HTTPError _) -> pure ()
      other -> expectationFailure ("renaming went through: " <> either show (const "accepted") other)
    -- Logged out, but still a user with their grants.
    gone <- runNoodleOS env (Session.makeStorageForTargetId carol tid)
    either (const True) (const False) gone `shouldBe` True
    users <- readTVarIO env.users
    map_member (Users.passwordUserId "carol") users `shouldBe` True

  it "presence: tabs on the same document see where each other is; others don't" do
    (env, _) <- setup
    one   <- sessionOf env "dana" [("docs", [List])]
    two   <- run env do   -- the same user, in another browser
      s <- Session.newSession
      Session.modifySession s.sessionId \s' -> pure (s' :: Session) { authId = Just (Users.passwordUserId "dana") }
      pure s.sessionId
    other <- sessionOf env "eve" [("docs", [List])]
    let at sid tab ws win = run env (Presence.putPresence sid ConfirmLogin (Aeson.object
          [ "tab" Aeson..= (tab :: Text), "workspace" Aeson..= (ws :: Text), "window" Aeson..= (win :: Maybe Text) ]))
        tabsIn v = sort [ t | Aeson.Object o <- peersOf v, Just (Aeson.String t) <- [KeyMap.lookup "tab" o] ]
        peersOf v = case v of { Aeson.Object o | Just (Aeson.Array ps) <- KeyMap.lookup "peers" o -> toList ps; _ -> [] }
    _ <- at one "tab-1" "default" (Just "w1")
    both <- at two "tab-2" "other" Nothing
    tabsIn both `shouldBe` ["tab-1", "tab-2"]
    -- Where the first one is, as the second hears it.
    (LB.toStrict (Aeson.encode both) & B.isInfixOf "\"window\":\"w1\"") `shouldBe` True
    -- Another user's document is another room.
    alone <- at other "tab-3" "default" Nothing
    tabsIn alone `shouldBe` ["tab-3"]
    -- Leaving is at once.
    left <- run env (Presence.putPresence one ConfirmLogin (Aeson.object [ "tab" Aeson..= ("tab-1" :: Text), "leave" Aeson..= True ]))
    tabsIn left `shouldBe` ["tab-2"]

  it "a room: one document for everyone on it, and they see each other" do
    (env, _) <- setup
    ann  <- sessionOf env "ann"  [("docs", [List])]
    ben  <- sessionOf env "ben"  [("docs", [List])]
    cleo <- sessionOf env "cleo" [("docs", [List])]
    let idOf = Users.passwordUserId
        docOf v = case v of { Aeson.Object o -> KeyMap.lookup "doc" o; _ -> Nothing }
        workspacesOf v = sort [ Key.toText k | Aeson.Object o <- [v], Just (Aeson.Object st) <- [KeyMap.lookup "state" o]
                              , Just (Aeson.Object ws) <- [KeyMap.lookup "workspaces" st], k <- KeyMap.keys ws ]
        aDoc name = Aeson.object [ "version" Aeson..= (2 :: Int), "workspaces" Aeson..= Aeson.object
          [ Key.fromText name Aeson..= Aeson.object
              [ "alive" Aeson..= reg (Aeson.Bool True), "name" Aeson..= reg (Aeson.String name) ] ] ]
        reg v = Aeson.object [ "value" Aeson..= v, "stamp" Aeson..= Aeson.object
          [ "wall" Aeson..= (1 :: Int), "counter" Aeson..= (0 :: Int), "replica" Aeson..= ("r" :: Text) ] ]
        get sid = run env (Workspace.getWorkspaceState sid ConfirmLogin)
        put sid doc v = runNoodleOS env (Workspace.putWorkspaceState sid ConfirmLogin doc v)
    -- On their own, each has their own document.
    Right _ <- put ann Nothing (aDoc "anns")
    workspacesOf <$> get ben `shouldReturn` []
    own <- docOf <$> get ann
    -- Ann and Ben in one room: the same document, another than either's own.
    run env (Room.moveTo (idOf "ann") (Just "family") >> Room.moveTo (idOf "ben") (Just "family"))
    shared <- docOf <$> get ann
    (shared == own, shared) `shouldBe` (False, shared)
    docOf <$> get ben `shouldReturn` shared
    Right _ <- put ann Nothing (aDoc "plans")
    workspacesOf <$> get ben `shouldReturn` ["plans"]
    -- Ann's own desktop didn't come along, and nobody else has the shared one.
    workspacesOf <$> get cleo `shouldReturn` []
    -- A page still on Ann's own document can't push into the shared one.
    Just (Aeson.String ownId) <- pure own
    put ann (Just ownId) (aDoc "stale") >>= \case
      Left (HTTPError _) -> pure ()
      other -> expectationFailure ("a push to the wrong document went through: " <> either show (const "accepted") other)
    workspacesOf <$> get ben `shouldReturn` ["plans"]
    -- They see each other; Cleo, elsewhere, sees neither.
    let at sid tab = run env (Presence.putPresence sid ConfirmLogin (Aeson.object [ "tab" Aeson..= (tab :: Text), "workspace" Aeson..= ("plans" :: Text) ]))
        namesIn v = sort [ n | Aeson.Object o <- [v], Just (Aeson.Array ps) <- [KeyMap.lookup "peers" o]
                             , Aeson.Object q <- toList ps, Just (Aeson.String n) <- [KeyMap.lookup "name" q] ]
    _ <- at ann "t-ann"
    namesIn <$> at ben "t-ben" `shouldReturn` ["Signed-in user", "Signed-in user"]
    length . namesIn <$> at cleo "t-cleo" `shouldReturn` 1
    -- Taken off it: back on her own, as she left it.
    run env (Room.moveTo (idOf "ann") Nothing)
    workspacesOf <$> get ann `shouldReturn` ["anns"]

  it "rooms: an admin makes them and adds people; whoever was added goes in and out, and has what it grants while there" do
    (env, admin) <- setup
    boss <- run env do
      s <- Session.newSession
      Session.modifySession s.sessionId \s' -> pure (s' :: Session) { authId = Just admin }
      pure s.sessionId
    ann  <- sessionOf env "ann"  []
    ben  <- sessionOf env "ben"  [("/private", [List])]
    let idOf = Users.passwordUserId
        key  = authIdKey . idOf
        goTo sid room = runNoodleOS env (People.putRoom sid ConfirmLogin (Aeson.object [ "room" Aeson..= (room :: Maybe Text) ]))
        makeRoom sid name grants = runNoodleOS env (Admin.adminPutRoom sid ConfirmLogin
          (Aeson.object [ "name" Aeson..= (name :: Text), "grants" Aeson..= (grants :: [Grant]) ]))
        addTo sid room who = runNoodleOS env (Admin.adminAddToRoom room (key who) sid ConfirmLogin)
        takeOut sid room who = runNoodleOS env (Admin.adminRemoveFromRoom room (key who) sid ConfirmLogin)
        refused = \case { Left (NoodleOSError PermissionDenied _) -> True; Left (HTTPError _) -> True; _ -> False }
        roomOf who = map_lookup (idOf who) <$> readTVarIO env.roomOccupants
        roomsOf v = sort [ r | Aeson.Object o <- [v], Just (Aeson.Array rs) <- [KeyMap.lookup "rooms" o]
                             , Aeson.Object q <- toList rs, Just (Aeson.String r) <- [KeyMap.lookup "name" q] ]
        sees sid = do
          st <- storageOf env sid
          either (const []) (sort . map (.path)) <$> runNoodleOS env (st.ls (AbsPath root))
        docs = Grant { target = tid, path = "docs", rights = Set.fromList [List, Read] }
    -- Only an admin makes a room; nobody goes to one that isn't there.
    refused <$> makeRoom ann "den" [docs] `shouldReturn` True
    refused <$> goTo ann (Just "den") `shouldReturn` True
    Right _ <- makeRoom boss " den " [docs]
    -- Not added, Ann can't go in, and isn't shown the room. In her own, with no grants, she sees nothing.
    refused <$> goTo ann (Just "den") `shouldReturn` True
    roomOf "ann" `shouldReturn` Nothing
    sees ann `shouldReturn` []
    roomsOf <$> run env (People.peopleState ann ConfirmLogin) `shouldReturn` []
    roomsOf <$> run env (People.peopleState boss ConfirmLogin) `shouldReturn` ["den"]
    -- Nobody adds themselves or a friend: that's the admin's. Nor to a room that isn't there.
    refused <$> addTo ann "den" "ann" `shouldReturn` True
    refused <$> addTo ben "den" "ann" `shouldReturn` True
    refused <$> addTo boss "attic" "ann" `shouldReturn` True
    -- Added, she's still in her own, until she goes: then she has what the room grants.
    Right _ <- addTo boss "den" "ann"
    roomsOf <$> run env (People.peopleState ann ConfirmLogin) `shouldReturn` ["den"]
    roomOf "ann" `shouldReturn` Nothing
    sees ann `shouldReturn` []
    Right _ <- goTo ann (Just "den")
    roomOf "ann" `shouldReturn` Just "den"
    sees ann `shouldReturn` [AbsPath (root <> "docs")]
    -- Who's in it now goes by who has it open: nobody yet, her once her tab says so, nobody when it closes.
    let insideDen = run env (People.peopleState boss ConfirmLogin) <&> \v ->
          [ k | Aeson.Object o <- [v], Just (Aeson.Array rs) <- [KeyMap.lookup "rooms" o], Aeson.Object q <- toList rs
              , Just (Aeson.Array ks) <- [KeyMap.lookup "inside" q], Aeson.String k <- toList ks ]
        tabOf sid leave = run env (Presence.putPresence sid ConfirmLogin (Aeson.object
          [ "tab" Aeson..= ("t-ann" :: Text), "leave" Aeson..= (leave :: Bool) ]))
    insideDen `shouldReturn` []
    _ <- tabOf ann False
    insideDen `shouldReturn` [key "ann"]
    _ <- tabOf ann True
    insideDen `shouldReturn` []
    -- Ben, there too, has that besides his own.
    Right _ <- addTo boss "den" "ben"
    Right _ <- goTo ben (Just "den")
    sees ben `shouldReturn` [AbsPath (root <> "docs"), AbsPath (root <> "private")]
    -- What the room grants changes for those in it, at once.
    Right _ <- makeRoom boss "den" []
    sees ann `shouldReturn` []
    Right _ <- makeRoom boss "den" [docs]
    -- Back in her own, out of its grants; and in again as she likes.
    Right _ <- goTo ann Nothing
    roomOf "ann" `shouldReturn` Nothing
    sees ann `shouldReturn` []
    Right _ <- goTo ann (Just "den")
    -- Taken out while there: back in her own, and she can't return.
    Right _ <- takeOut boss "den" "ann"
    roomOf "ann" `shouldReturn` Nothing
    sees ann `shouldReturn` []
    refused <$> goTo ann (Just "den") `shouldReturn` True
    -- An admin goes anywhere, added or not.
    Right _ <- goTo boss (Just "den")
    map_lookup admin <$> readTVarIO env.roomOccupants `shouldReturn` Just "den"
    -- The room removed: Ben is back on his own, with his own grants only, and what was on the room's desktop is gone.
    let reg v = Aeson.object [ "value" Aeson..= v, "stamp" Aeson..= Aeson.object
          [ "wall" Aeson..= (1 :: Int), "counter" Aeson..= (0 :: Int), "replica" Aeson..= ("r" :: Text) ] ]
        plans = Aeson.object [ "version" Aeson..= (2 :: Int), "workspaces" Aeson..= Aeson.object
          [ "plans" Aeson..= Aeson.object [ "alive" Aeson..= reg (Aeson.Bool True), "name" Aeson..= reg (Aeson.String "plans") ] ] ]
        stateOf v = case v of { Aeson.Object o -> KeyMap.lookup "state" o; _ -> Nothing }
    _ <- run env (Workspace.putWorkspaceState ben ConfirmLogin Nothing plans)
    _ <- run env (Admin.adminDeleteRoom "den" boss ConfirmLogin)
    roomOf "ben" `shouldReturn` Nothing
    sees ben `shouldReturn` [AbsPath (root <> "private")]
    Right _ <- makeRoom boss "den" []
    refused <$> goTo ben (Just "den") `shouldReturn` True
    Right _ <- addTo boss "den" "ben"
    Right _ <- goTo ben (Just "den")
    stateOf <$> run env (Workspace.getWorkspaceState ben ConfirmLogin) `shouldReturn` Just Aeson.Null

  it "a picture of oneself: a small JPEG, one's own to set, anyone's to see, gone with the user" do
    (env, admin) <- setup
    boss <- run env do
      s <- Session.newSession
      Session.modifySession s.sessionId \s' -> pure (s' :: Session) { authId = Just admin }
      pure s.sessionId
    ann <- sessionOf env "ann" []
    ben <- sessionOf env "ben" []
    let annKey  = authIdKey (Users.passwordUserId "ann")
        jpeg    = B.pack [0xFF, 0xD8, 0xFF, 0xE0, 1, 2, 3]
        refused r = case r of { Left (HTTPError _) -> True; _ -> False }
        pictureOf v = [ u | Aeson.Object o <- [v], Just (Aeson.Array ps) <- [KeyMap.lookup "people" o]
                          , Aeson.Object q <- toList ps, KeyMap.lookup "name" q == Just (Aeson.String "ann")
                          , Just (Aeson.String u) <- [KeyMap.lookup "avatar" q] ]
    -- Not a JPEG, or too much of one: not taken.
    refused <$> runNoodleOS env (Profile.putAvatar ann ConfirmLogin "<svg onload=alert(1)>") `shouldReturn` True
    refused <$> runNoodleOS env (Profile.putAvatar ann ConfirmLogin (jpeg <> B.replicate (300 * 1024) 0)) `shouldReturn` True
    refused <$> runNoodleOS env (Profile.avatar annKey ben ConfirmLogin) `shouldReturn` True
    -- Set: Ben sees it, at a URL that names the user and the version.
    _ <- run env (Profile.putAvatar ann ConfirmLogin jpeg)
    [url] <- pictureOf <$> run env (People.peopleState ben ConfirmLogin)
    (("/avatar/" <> annKey <> "?v=") `txt_isPrefixOf` url) `shouldBe` True
    _ <- run env (Profile.avatar annKey ben ConfirmLogin)
    fmap (.jpeg) . map_lookup (Users.passwordUserId "ann") <$> readTVarIO env.avatars `shouldReturn` Just jpeg
    -- Removed with the user.
    _ <- run env (Admin.adminDeleteUser annKey boss ConfirmLogin)
    refused <$> runNoodleOS env (Profile.avatar annKey ben ConfirmLogin) `shouldReturn` True

  it "one name, one person: a new user can't take a name someone has" do
    (env, admin) <- setup
    adminSession <- run env do
      s <- Session.newSession
      Session.modifySession s.sessionId \s' -> pure (s' :: Session) { authId = Just admin }
      pure s.sessionId
    visitor <- run env ((.sessionId) <$> Session.newSession)
    zedHash <- Users.hashPassword "zed-password"
    run env (Users.putUser (Users.passwordUserId "zed") User
      { name = "zed", email = Nothing, provider = Nothing, password = Just zedHash, admin = False, isRoot = False, grants = [] })
    either (const False) (const True) <$> run env (Auth.Simple.authenticateSession visitor (LoginForm "zed" "zed-password")) `shouldReturn` True
    -- A new user can't take a name someone has, whatever they sign in with, in any case.
    let adding v = runNoodleOS env (Admin.adminPutUser adminSession ConfirmLogin (Aeson.object v)) <&> \case
          Left (HTTPError _) -> "refused" :: String
          Left e             -> show e
          Right _            -> "added"
    adding [ "name" Aeson..= ("Root" :: Text), "email" Aeson..= ("someone@example.com" :: Text) ] `shouldReturn` "refused"
    adding [ "name" Aeson..= (" ZED" :: Text), "password" Aeson..= ("x" :: Text) ] `shouldReturn` "refused"
    adding [ "name" Aeson..= ("yan" :: Text), "email" Aeson..= ("yan@example.com" :: Text) ] `shouldReturn` "added"

  it "root: the first admin stays, and only root changes or removes another admin" do
    (env, root') <- setup
    let sessionAs aid = run env do
          s <- Session.newSession
          Session.modifySession s.sessionId \s' -> pure (s' :: Session) { authId = Just aid }
          pure s.sessionId
        idOf = Users.passwordUserId
        refused act = runNoodleOS env act <&> \case { Left (HTTPError _) -> True; _ -> False }
        change sid name admin password = Admin.adminPutUser sid ConfirmLogin (Aeson.object
          [ "id" Aeson..= authIdKey (idOf name), "name" Aeson..= (name :: Text), "admin" Aeson..= (admin :: Bool)
          , "password" Aeson..= (password :: Maybe Text) ])
        remove sid name = Admin.adminDeleteUser (authIdKey (idOf name)) sid ConfirmLogin
        adminNow name = fmap (.admin) . map_lookup (idOf name) <$> readTVarIO env.users
    boss <- sessionAs root'
    ann  <- sessionOf env "ann" []
    _    <- sessionOf env "ben" []
    _    <- sessionOf env "cleo" []
    -- Any admin makes an admin of someone who isn't one.
    _ <- run env (change boss "ann" True Nothing)
    _ <- run env (change ann "ben" True Nothing)
    adminNow "ben" `shouldReturn` Just True
    -- But another admin is root's to change: not their status, not their password, not whether they're there.
    refused (change ann "ben" False Nothing) `shouldReturn` True
    refused (change ann "ben" True (Just "mine now")) `shouldReturn` True
    refused (remove ann "ben") `shouldReturn` True
    refused (change ann "root" False Nothing) `shouldReturn` True
    refused (change ann "root" True (Just "mine now")) `shouldReturn` True
    refused (remove ann "root") `shouldReturn` True
    -- Those who aren't admins are any admin's to manage.
    _ <- run env (remove ann "cleo")
    adminNow "cleo" `shouldReturn` Nothing
    -- Root does all of it, and an admin may step down themselves.
    _ <- run env (change boss "ben" False Nothing)
    adminNow "ben" `shouldReturn` Just False
    _ <- run env (change ann "ann" False Nothing)
    adminNow "ann" `shouldReturn` Just False
    -- Root stays root, whoever asks.
    refused (change boss "root" False Nothing) `shouldReturn` True
    refused (remove boss "root") `shouldReturn` True
    (fmap (.isRoot) . map_lookup root' <$> readTVarIO env.users) `shouldReturn` Just True

  it "--recover lets the secret make one more admin; no users without logins" do
    (env, admin) <- setup
    adminSession <- run env do
      s <- Session.newSession
      Session.modifySession s.sessionId \s' -> pure (s' :: Session) { authId = Just admin }
      pure s.sessionId
    let refusedHttp act = runNoodleOS env act <&> \case { Left (HTTPError _) -> True; _ -> False }
        someone name = User { name, email = Nothing, provider = Nothing, password = Nothing, admin = False, isRoot = False, grants = [] }
        withSecret secret u = either id (const "made") <$> run env (Setup.setUp secret u)
    -- There is an admin: the secret does nothing…
    withSecret "test-setup-secret" (someone "rescue") { password = Just (PasswordHash "-") } `shouldReturn` "noodleOS is already set up"
    -- …unless noodleOS was started to recover: then it makes one more admin
    -- (not someone who's there already), once.
    atomically (writeTVar env.recovering True)
    withSecret "wrong" (someone "rescue") { password = Just (PasswordHash "-") } `shouldReturn` "That isn't the setup secret"
    withSecret "test-setup-secret" (someone "root") { password = Just (PasswordHash "-") } `shouldReturn` "Someone already has that name"
    withSecret "test-setup-secret" (someone "rescue") { password = Just (PasswordHash "-") } `shouldReturn` "made"
    (fmap (.admin) . map_lookup (Users.passwordUserId "rescue") <$> readTVarIO env.users) `shouldReturn` Just True
    withSecret "test-setup-secret" (someone "another") { password = Just (PasswordHash "-") } `shouldReturn` "noodleOS is already set up"
    -- Made with the secret, the new one is root too: the one whose password was forgotten can go.
    rescue <- run env do
      s <- Session.newSession
      Session.modifySession s.sessionId \s' -> pure (s' :: Session) { authId = Just (Users.passwordUserId "rescue") }
      pure s.sessionId
    refusedHttp (Admin.adminDeleteUser (authIdKey admin) rescue ConfirmLogin) `shouldReturn` False
    -- Without logins everyone is an admin, but can't make users: they'd lock everyone out.
    open <- defaultEnv
    anyone <- runNoodleOS open ((.sessionId) <$> Session.newSession) >>= either (fail . show) pure
    (runNoodleOS open (Admin.adminPutUser anyone ConfirmLogin (Aeson.object
      [ "name" Aeson..= ("x" :: Text), "password" Aeson..= ("y" :: Text) ])) <&> \case { Left (HTTPError _) -> True; _ -> False }) `shouldReturn` True

  it "a grant changed, or a user removed, takes effect at once" do
    (env, _) <- setup
    sid <- sessionOf env "temp" [("docs", [List])]
    st1 <- storageOf env sid
    deniedIn env (st1.ls (AbsPath (root <> "docs"))) `shouldReturn` False
    -- With a picture, and a place in a room: everything that hangs on an account.
    let temp = Users.passwordUserId "temp"
        hasPicture = map_member temp <$> readTVarIO env.avatars
        inRooms = any (Set.member temp . (.members)) . map_elems <$> readTVarIO env.rooms
    Right () <- run env (Avatar.set temp (B.pack [0xFF, 0xD8, 0xFF, 0x00]))
    run env (Room.saveRoom "den" [] >> void (Room.add "den" temp) >> Room.moveTo temp (Just "den"))
    (,) <$> hasPicture <*> inRooms `shouldReturn` (True, True)
    -- Removed, in one call: logged out everywhere, out of every room, their picture gone.
    run env (Users.removeUser temp)
    r <- runNoodleOS env (Session.makeStorageForTargetId sid tid)
    either (const True) (const False) r `shouldBe` True
    (,) <$> hasPicture <*> inRooms `shouldReturn` (False, False)
    map_member temp <$> readTVarIO env.roomOccupants `shouldReturn` False

  it "what's done to files is in the history, whether it worked or not" do
    (env, _) <- setup
    sid <- sessionOf env "ann" [("docs", [List, Read, Write, Delete])]
    let noted = map (\e -> (e.operation, e.succeeded)) <$> Record.getHistory env.history
        file  = ClientPath "/docs/a.txt"
    -- Saved from the editor: done, and noted.
    _ <- run env (File.updateFile sid ConfirmLogin ConfirmReadOnly (Just tid) (UpdatedFile file "new text"))
    readFile (root <> "docs/a.txt") `shouldReturn` "new text"
    noted `shouldReturn` [(Record.OpSave tid file, True)]
    -- Where she may not write, it isn't done, and that's noted too.
    let secret = ClientPath "/private/secret.txt"
    Left _ <- runNoodleOS env (File.updateFile sid ConfirmLogin ConfirmReadOnly (Just tid) (UpdatedFile secret "mine"))
    readFile (root <> "private/secret.txt") `shouldReturn` "s"
    (elem (Record.OpSave tid secret, False) <$> noted) `shouldReturn` True
    -- Whatever it fails with: not only noodleOS's own errors.
    Left _ <- tryAny (runNoodleOS env (Record.withHistory sid (Record.OpDelete tid [file]) (throwIO (userError "the disk is gone"))))
    (elem (Record.OpDelete tid [file], False) <$> noted) `shouldReturn` True

  it "a new password logs out whoever was signed in with the old one, wherever it's set from" do
    (env, _) <- setup
    sid <- sessionOf env "temp" [("docs", [List])]
    let temp = Users.passwordUserId "temp"
        signedIn = either (const False) (const True) <$> runNoodleOS env (Session.makeStorageForTargetId sid tid)
    Just user <- map_lookup temp <$> readTVarIO env.users
    -- Changed, but not the password: still signed in.
    run env (Users.putUser temp user { grants = [] })
    signedIn `shouldReturn` True
    run env (Users.putUser temp user { password = Just (PasswordHash "another") })
    signedIn `shouldReturn` False
