-- | WebDAV for noodleOS, as a backend plugin: a target is a folder on a
-- WebDAV server (NoodleOS.WebDAV.Dav says how it's talked to).
--
-- A folder's listing is kept for a few seconds, and forgotten when noodleOS
-- changes the folder.
--
-- What others change on the server is found from the folders' validators,
-- where the server has them (see `Entry`): asked what changed, the plugin
-- looks at the top folder's, and goes down only into folders whose validator
-- isn't the one noodleOS last listed them at. So a look at a server where
-- nothing changed is one request. A server without validators can't be asked
-- (`changes/since` is unsupported there), and noodleOS walks it instead.
module NoodleOS.WebDAV.Plugin
  ( Env(..)
  , newEnv
  , plugin
  ) where

import Control.Concurrent (forkIO)
import Control.Concurrent.STM
import Control.Exception (SomeException, finally, try)
import Control.Monad (forM, forM_, unless, void, when)
import Data.Aeson (FromJSON, Value(..), object, withObject, (.:), (.:?), (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.Types (Parser, parseEither)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time.Clock (NominalDiffTime, UTCTime, addUTCTime, getCurrentTime)
import Network.HTTP.Client (Manager)
import Network.HTTP.Client.TLS (newTlsManager)
import Network.Mime (defaultMimeLookup)
import NoodleOS.Sidecar.Plugin (Call(..), Host(..), Plugin(..), failWith)
import NoodleOS.Sidecar.Protocol (protocolVersion)
import NoodleOS.WebDAV.Dav
import System.Environment (lookupEnv)
import Text.Read (readMaybe)


data Env = Env
  { manager  :: Manager
  , cacheFor :: NominalDiffTime
  , targets  :: TVar (Map Text Target)
  }

data Target = Target
  { dav      :: Dav
  , listings :: TVar (Map Text (UTCTime, (Entry, [Entry])))   -- ^ by folder, for `cacheFor`
    -- | What noodleOS has of each folder: the validator it last listed the
    -- folder at, and whether everything under it was since found to be as
    -- noodleOS has it too (then the folder needn't be looked into again
    -- until its validator moves).
  , known    :: TVar (Map Text (Text, Bool))
  , changed  :: TVar (Set Text)    -- ^ folders found changed, not yet told of
  , looking  :: TVar Bool          -- ^ a look for changes is under way
  }


newEnv :: IO Env
newEnv = do
  manager <- newTlsManager
  targets <- newTVarIO Map.empty
  pure Env { manager, cacheFor = 10, targets }


manifest :: Value
manifest = object
  [ "protocol" .= protocolVersion
  , "label"    .= ("WebDAV" :: Text)
  , "icon"     .= ("bxs-server" :: Text)
  , "fields"   .=
      [ field "url"          "URL"               "https://host/dav/folder" True
      , field "username"     "Username"          "username (optional)" False
      , field "password_env" "Password variable" "the environment variable with the password (default: NOODLEOS_WEBDAV_PASSWORD)" False
      ]
  , "supports" .= object [ "folders" .= True, "symlinks" .= False, "usage" .= True, "zip" .= False, "concurrent" .= True, "changes" .= True ]
  ]
  where
    field :: Text -> Text -> Text -> Bool -> Value
    field key label placeholder required = object [ "key" .= key, "label" .= label, "placeholder" .= placeholder, "required" .= required ]


plugin :: Env -> Host -> Plugin
plugin env host = Plugin { manifest, concurrency = 16, handle = handle env host }


handle :: Env -> Host -> Call -> IO Value
handle env host c = case c.method of
  "target/open"  -> openTarget env c.params
  "target/close" -> do
    tid <- param "target"
    atomically (modifyTVar' env.targets (Map.delete tid))
    pure Null
  "stat" -> within \t -> do
    path <- param "path"
    info <$> (stat t.dav path >>= maybe (failWith "not_found" "no such file") pure)
  "list" -> within \t -> do
    path <- param "path"
    (self, entries) <- listing env t path
    -- noodleOS has the folder as of this validator, now.
    forM_ self.validator \v -> atomically $ modifyTVar' t.known \m ->
      Map.insert (normalize path) (v, maybe False (\(was, whole) -> whole && was == v) (Map.lookup (normalize path) m)) m
    pure (Aeson.toJSON (map info entries))
  "read" -> within \t -> do
    path   <- param "path"
    offset <- fromMaybe 0 <$> optional "offset"
    len    <- optional "length"
    readBytes t.dav path offset len c.send
    pure Null
  "write" -> within \t -> do
    path <- param "path"
    size <- optional "size"
    put t.dav path size c.receive `finally` forget t path
    pure Null
  "newFile" -> within \t -> do
    path  <- param "path"
    taken <- isJust <$> stat t.dav path
    when taken (failWith "exists" "a file with that name already exists")
    put t.dav path (Just 0) (pure Nothing) `finally` forget t path
    info <$> (stat t.dav path >>= maybe (failWith "internal" "the server doesn't show the file it took") pure)
  "newFolder" -> within \t -> do
    path <- param "path"
    makeFolder t.dav path `finally` forget t path
    info <$> (stat t.dav path >>= maybe (failWith "internal" "the server doesn't show the folder it made") pure)
  "move" -> within \t -> do
    moves <- param "moves" :: IO [(Text, Text)]
    forM_ moves \(from, to) -> do
      when (normalize from == "/") (failWith "denied" "won't move the whole folder")
      move t.dav from to `finally` (forget t from >> forget t to)
    pure Null
  "rename" -> within \t -> do
    path <- param "path"
    name <- param "name"
    when (T.null name || T.any (== '/') name || name `elem` [".", ".."]) (failWith "invalid_path" "not a name")
    when (normalize path == "/") (failWith "denied" "won't rename the whole folder")
    let to = parentOf path <> "/" <> name
    unless (normalize to == normalize path) (move t.dav path to `finally` (forget t path >> forget t to))
    pure Null
  "delete" -> within \t -> do
    path <- param "path"
    when (normalize path == "/") (failWith "denied" "won't delete the whole folder")
    remove t.dav path `finally` forget t path
    pure Null
  "usage" -> within \t -> quota t.dav >>= \case
    Just (used, total) -> pure (object ([ "used" .= used ] <> [ "total" .= x | Just x <- [total] ]))
    Nothing            -> pure (object [])
  "changes/since" -> do
    tid <- param "target"
    within \t -> optional "cursor" >>= changesSince env host tid t
  other -> failWith "unsupported" ("unknown method " <> other)
  where
    param :: FromJSON a => Text -> IO a
    param k = either (\e -> failWith "invalid_path" ("bad request: " <> T.pack e)) pure
      (parseEither (withObject "params" (.: Key.fromText k)) c.params)

    optional :: FromJSON a => Text -> IO (Maybe a)
    optional k = either (\e -> failWith "invalid_path" ("bad request: " <> T.pack e)) pure
      (parseEither (withObject "params" (.:? Key.fromText k)) c.params)

    within :: (Target -> IO Value) -> IO Value
    within k = do
      tid <- param "target"
      Map.lookup tid <$> readTVarIO env.targets >>= maybe (failWith "unavailable" "that target isn't open") k


-- | A folder's own entry and those in it: kept for a little while.
listing :: Env -> Target -> Text -> IO (Entry, [Entry])
listing env t dir = do
  now    <- getCurrentTime
  cached <- Map.lookup (normalize dir) <$> readTVarIO t.listings
  case cached of
    Just (at, found) | addUTCTime env.cacheFor at > now -> pure found
    _ -> do
      found <- children t.dav dir >>= maybe (failWith "not_found" "no such folder") pure
      unless (fst found).folder (failWith "not_found" "not a folder")
      atomically $ modifyTVar' t.listings \m ->
        Map.insert (normalize dir) (now, found) (Map.filter (\(at, _) -> addUTCTime env.cacheFor at > now) m)
      pure found


-- | Forget what's kept of a path and of the folder it's in, after changing it.
forget :: Target -> Text -> IO ()
forget t path = atomically (modifyTVar' t.listings (Map.delete (normalize path) . Map.delete (parentOf path)))


parentOf :: Text -> Text
parentOf path = normalize (T.dropWhileEnd (/= '/') (normalize path))


info :: Entry -> Value
info e = object $
  [ "path" .= e.path
  , "type" .= (if e.folder then "dir" else "file" :: Text)
  , "mime" .= (if e.folder then "inode/directory" else TE.decodeUtf8Lenient (defaultMimeLookup e.path))
  , "link" .= ("none" :: Text)
  ]
  <> [ "size"  .= s | Just s <- [e.size] ]
  <> [ "mtime" .= m | Just m <- [e.modified] ]


-- | The answer to `changes/since`: the folders found changed since it was
-- last asked, and a look for more is started (what it finds is told of the
-- next time; noodleOS is nudged to ask as soon as there's something).
-- Asked with no cursor, noodleOS is about to walk the target: nothing to say.
changesSince :: Env -> Host -> Text -> Target -> Maybe Text -> IO Value
changesSince env host tid t cursor = do
  top <- stat t.dav "/" >>= maybe (failWith "unavailable" "the folder isn't there") pure
  when (top.validator == Nothing) do
    failWith "unsupported" "this server's folders don't tell when something under them changes"
  let answer :: Int -> [Text] -> Value
      answer n found = object [ "cursor" .= T.pack (show n), "changes" .= [ object [ "path" .= p ] | p <- found ] ]
  case cursor of
    Nothing -> pure (answer 0 [])
    Just at -> do
      found <- atomically (stateTVar t.changed (\found -> (found, Set.empty)))
      -- Told of changes, noodleOS lists those folders next: a look before it
      -- has would find them changed again. So the next look waits a turn.
      start <- if Set.null found then atomically (stateTVar t.looking (\going -> (not going, True))) else pure False
      when start $ void $ forkIO do
        (void (try (look top) :: IO (Either SomeException Bool)))
          `finally` atomically (writeTVar t.looking False)
        more <- not . Set.null <$> readTVarIO t.changed
        when more (host.changed tid)
      pure (answer (maybe 0 (+ 1) (readMaybe (T.unpack at))) (Set.toList found))
  where
    -- Is this folder, and all under it, as noodleOS has it? One that isn't
    -- is noted as changed, and looked into.
    look :: Entry -> IO Bool
    look folder = do
      has <- Map.lookup folder.path <$> readTVarIO t.known
      case (folder.validator, has) of
        (Just now, Just (was, True)) | now == was -> pure True
        _ -> do
          let listed = folder.validator /= Nothing && folder.validator == fmap fst has
          unless listed (atomically (modifyTVar' t.changed (Set.insert folder.path)))
          (_, entries) <- listing env t folder.path
          below <- and <$> forM (filter (.folder) entries) look
          -- Everything under it is as noodleOS has it: until its validator moves, it needn't be looked into.
          let whole = listed && below
          when whole $ atomically $ modifyTVar' t.known (Map.adjust (\(v, _) -> (v, Just v == folder.validator)) folder.path)
          pure whole


openTarget :: Env -> Value -> IO Value
openTarget env params = do
  (tid, settings) <- either (\e -> failWith "invalid_path" ("bad request: " <> T.pack e)) pure
    (parseEither (withObject "params" \o -> (,) <$> o .: "target" <*> (o .: "config" >>= settingsOf)) params)
  let (url, urlUser) = splitUser (T.dropWhileEnd (== '/') settings.url)
      username       = settings.username <|> urlUser
  password <- lookupEnv (T.unpack (fromMaybe "NOODLEOS_WEBDAV_PASSWORD" settings.passwordEnv))
  let dav = Dav { url, manager = env.manager
                , credentials = (\u -> (TE.encodeUtf8 u, maybe "" (TE.encodeUtf8 . T.pack) password)) <$> username }
  -- Look now: a wrong URL or login is said here, not on first use.
  top <- stat dav "/" >>= maybe (failWith "invalid_path" ("no such folder on the server: " <> url)) pure
  unless top.folder (failWith "invalid_path" (url <> " isn't a folder"))
  target <- Target dav <$> newTVarIO Map.empty <*> newTVarIO Map.empty <*> newTVarIO Set.empty <*> newTVarIO False
  atomically (modifyTVar' env.targets (Map.insert tid target))
  pure (object [ "name" .= lastSegment url, "location" .= url ])
  where
    a <|> b = maybe b Just a
    -- "https://host/dav/files/me" -> "me"; a bare host stays the host.
    lastSegment u = case reverse (filter (not . T.null) (T.splitOn "/" (snd (T.breakOn "://" u)))) of
      (s : _) -> s
      []      -> u
    -- "https://alice@host/dav" -> ("https://host/dav", Just "alice"). A
    -- password there ("alice:pw@") is dropped: it belongs in the environment.
    splitUser u = case T.breakOn "://" u of
      (scheme, rest) | not (T.null rest) ->
        let (authority, path) = T.breakOn "/" (T.drop 3 rest)
            -- The last "@" ends the user: a username may be an email address.
            (hostR, atUserR)  = T.breakOn "@" (T.reverse authority)
         in if T.null atUserR
              then (u, Nothing)
              else ( scheme <> "://" <> T.reverse hostR <> path
                   , Just (fst (T.breakOn ":" (T.reverse (T.drop 1 atUserR)))) )
      _ -> (u, Nothing)


data Settings = Settings
  { url         :: Text
  , username    :: Maybe Text
  , passwordEnv :: Maybe Text
  }

settingsOf :: Value -> Parser Settings
settingsOf = withObject "config" \o -> Settings <$> o .: "url" <*> (nonEmpty <$> o .:? "username") <*> (nonEmpty <$> o .:? "password_env")
  where nonEmpty = (>>= \t -> if T.null t then Nothing else Just t)
