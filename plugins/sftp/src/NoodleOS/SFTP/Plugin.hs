-- | SFTP for noodleOS, as a backend plugin: a target is a folder on a machine
-- reached over SSH.
--
-- OpenSSH does the connecting: `ssh` is run for each target, with the keys,
-- agent, known hosts and ~/.ssh/config of whoever runs noodleOS. It's never
-- asked for a password (there's nobody at a terminal to type one): sign-in is
-- by key. The session is started when first needed, and again if it ends.
module NoodleOS.SFTP.Plugin
  ( Env(..)
  , Settings(..)
  , newEnv
  , plugin
  , sshCommand
  ) where

import Control.Concurrent.MVar (MVar, modifyMVar, newMVar, readMVar)
import Control.Concurrent.STM
import Control.Exception (catch, onException, throwIO, try)
import Control.Monad (forM, forM_, unless, when)
import Data.Aeson (FromJSON, Value(..), object, withObject, (.:), (.:?), (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.Types (parseEither)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.Encoding.Error qualified as TE
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Data.Word (Word32, Word8)
import Network.Mime (defaultMimeLookup)
import NoodleOS.SFTP.Client
import NoodleOS.SFTP.Wire
import NoodleOS.Sidecar.Plugin (Call(..), Plugin(..), PluginError(..), failWith)
import NoodleOS.Sidecar.Protocol (protocolVersion)


data Env = Env
  { targets :: TVar (Map Text Target)
  , command :: Settings -> (FilePath, [String])   -- ^ the program that speaks SFTP for a target (`sshCommand`)
  }

-- | A target's settings: where, and as whom.
data Settings = Settings
  { host     :: Text
  , user     :: Maybe Text
  , port     :: Maybe Int
  , folder   :: Maybe Text     -- ^ the folder there; the home folder if none is named
  , identity :: Maybe Text     -- ^ a private key file, besides those ssh tries anyway
  }

data Target = Target
  { settings :: Settings
  , root     :: ByteString             -- ^ the folder, absolute, as the server names it
  , session  :: MVar (Maybe Session)   -- ^ started when needed
  }


newEnv :: IO Env
newEnv = do
  targets <- newTVarIO Map.empty
  pure Env { targets, command = sshCommand }


-- | `ssh`, asking for the SFTP subsystem. BatchMode: it fails instead of
-- asking for a password or whether to trust a host it hasn't seen.
sshCommand :: Settings -> (FilePath, [String])
sshCommand s = ("ssh", [ "-oBatchMode=yes" ]
  <> maybe [] (\p -> [ "-p", show p ]) s.port
  <> maybe [] (\i -> [ "-i", T.unpack i ]) s.identity
  <> [ "-s", "--", T.unpack (maybe "" (<> "@") s.user <> s.host), "sftp" ])


manifest :: Value
manifest = object
  [ "protocol" .= protocolVersion
  , "label"    .= ("SFTP" :: Text)
  , "icon"     .= ("bx-terminal" :: Text)
  , "fields"   .=
      [ field "host"     "Host"       "files.example.com (or a Host from ~/.ssh/config)" True
      , field "user"     "User"       "the user there (default: as ssh would)" False
      , field "port"     "Port"       "22" False
      , field "folder"   "Folder"     "/srv/files (default: the home folder)" False
      , field "identity" "Key file"   "a private key, e.g. /etc/noodleos/id_ed25519 (default: as ssh would)" False
      ]
  , "supports" .= object [ "folders" .= True, "symlinks" .= True, "usage" .= True, "zip" .= False, "concurrent" .= True ]
  ]
  where
    field :: Text -> Text -> Text -> Bool -> Value
    field key label placeholder required = object [ "key" .= key, "label" .= label, "placeholder" .= placeholder, "required" .= required ]


plugin :: Env -> Plugin
plugin env = Plugin { manifest, concurrency = 16, handle = \c -> handle env c `catch` (throwIO . sftpError) }


-- | What went wrong, as noodleOS shows it.
sftpError :: SftpError -> PluginError
sftpError = \case
  Refused code said
    | code == statusNoSuchFile       -> PluginError "not_found" "no such file"
    | code == statusPermissionDenied -> PluginError "denied" "the server doesn't allow that"
    | otherwise                      -> PluginError "internal" ("the server refused: " <> if T.null said then "error " <> T.pack (show code) else said)
  Gone why -> PluginError "unavailable" ("SFTP: " <> why)


handle :: Env -> Call -> IO Value
handle env c = case c.method of
  "target/open"  -> openTarget env c.params
  "target/close" -> do
    tid <- param "target"
    closed <- atomically (stateTVar env.targets (\m -> (Map.lookup tid m, Map.delete tid m)))
    forM_ closed \t -> readMVar t.session >>= mapM_ disconnect
    pure Null
  "stat" -> within \t s -> do
    path <- param "path"
    at   <- remote t path
    info s path at =<< attrsOf s (LStat at)
  "list" -> within \t s -> do
    path <- param "path"
    at   <- remote t path
    dir  <- attrsOf s (Stat at)
    unless (fileType dir == Directory) (failWith "not_found" "not a folder")
    entries <- listDir s at
    Aeson.toJSON <$> forM entries \(name, a) -> info s (child path (text name)) (at </> name) a
  "read" -> within \t s -> do
    at     <- param "path" >>= remote t
    offset <- fromMaybe 0 <$> optional "offset"
    len    <- optional "length"
    readBytes s at offset len c.send
    pure Null
  "write" -> within \t s -> do
    at <- param "path" >>= remote t
    -- Written beside it and put in place when whole, where the server can
    -- do that in one step: a failed upload then leaves what was there.
    if supports s posixRename
      then do
        let part = at <> ".noodleos-part"
        writeBytes s part Replacing c.receive `onException` (try (expectOk s (Remove part)) :: IO (Either SftpError ()))
        expectOk s (Extended posixRename [part, at])
      else writeBytes s at Replacing c.receive
    pure Null
  "newFile" -> within \t s -> create t s \at -> writeBytes s at Creating (pure Nothing)
  "newFolder" -> within \t s -> create t s (expectOk s . MkDir)
  "copyLink" -> within \t s -> do
    from <- param "from" >>= remote t
    to   <- param "to" >>= remote t
    target <- ask s (ReadLink from) >>= \case
      Names ((target, _) : _) -> pure target
      Status _ _              -> failWith "invalid_path" "not a link"
      _                       -> failWith "internal" "the server answered with something else"
    taken s to
    expectOk s (SymLink to target)
    pure Null
  "move" -> within \t s -> do
    moves <- param "moves" :: IO [(Text, Text)]
    forM_ moves \(from, to) -> do
      src <- remote t from
      dst <- remote t to
      when (src == t.root) (failWith "denied" "won't move the whole folder")
      taken s dst
      expectOk s (Rename src dst)
    pure Null
  "rename" -> within \t s -> do
    name <- param "name"
    validName name
    path <- param "path"
    src  <- remote t path
    when (src == t.root) (failWith "denied" "won't rename the whole folder")
    let dst = BS.dropWhileEnd (/= slash) src <> TE.encodeUtf8 name
    unless (dst == src) do
      taken s dst
      expectOk s (Rename src dst)
    pure Null
  "delete" -> within \t s -> do
    at <- param "path" >>= remote t
    when (at == t.root) (failWith "denied" "won't delete the whole folder")
    a <- attrsOf s (LStat at)
    remove s at a
    pure Null
  "usage" -> within \t s ->
    if not (supports s statVfs) then pure (object []) else
      ask s (Extended statVfs [t.root]) >>= \case
        ExtendedReply bytes | Just v <- decodeStatVfs bytes ->
          pure (object [ "used" .= ((v.blocks - v.blocksFree) * v.fragmentSize), "total" .= (v.blocks * v.fragmentSize) ])
        _ -> pure (object [])
  other -> failWith "unsupported" ("unknown method " <> other)
  where
    param :: FromJSON a => Text -> IO a
    param k = either (\e -> failWith "invalid_path" ("bad request: " <> T.pack e)) pure
      (parseEither (withObject "params" (.: Key.fromText k)) c.params)

    optional :: FromJSON a => Text -> IO (Maybe a)
    optional k = either (\e -> failWith "invalid_path" ("bad request: " <> T.pack e)) pure
      (parseEither (withObject "params" (.:? Key.fromText k)) c.params)

    -- With the target named, and its session (started if there's none).
    within :: (Target -> Session -> IO Value) -> IO Value
    within k = do
      tid <- param "target"
      t <- Map.lookup tid <$> readTVarIO env.targets >>= maybe (failWith "unavailable" "that target isn't open") pure
      sessionOf env t >>= k t

    -- Something new at the request's path: refused if the path is taken.
    create :: Target -> Session -> (ByteString -> IO ()) -> IO Value
    create t s make = do
      path <- param "path"
      at   <- remote t path
      taken s at
      make at
      info s path at =<< attrsOf s (LStat at)


posixRename, statVfs :: ByteString
posixRename = "posix-rename@openssh.com"
statVfs     = "statvfs@openssh.com"


-- | The target's session: the one there is, or a new one if it ended.
sessionOf :: Env -> Target -> IO Session
sessionOf env t = modifyMVar t.session \current -> do
  live <- maybe (pure False) alive current
  case current of
    Just s | live -> pure (current, s)
    _ -> do
      s <- uncurry connect (env.command t.settings)
      pure (Just s, s)


openTarget :: Env -> Value -> IO Value
openTarget env params = do
  (tid, cfg) <- either (\e -> failWith "invalid_path" (T.pack e)) pure $
    parseEither (withObject "params" \o -> (,) <$> o .: "target" <*> o .: "config") params
  settings <- either (\e -> failWith "invalid_path" ("bad settings: " <> T.pack e)) pure (parseEither settingsParser cfg)
  -- Given to ssh as arguments: nothing that would read as one of its options.
  forM_ (settings.host : maybe [] pure settings.user) \word ->
    when (T.null word || "-" `T.isPrefixOf` word || T.any (`elem` [' ', '\n', '@']) word) (failWith "invalid_path" ("not a host or user: " <> word))
  s <- uncurry connect (env.command settings)
  root <- (`onException` disconnect s) do
    root <- ask s (RealPath (maybe "." TE.encodeUtf8 settings.folder)) >>= \case
      Names ((at, _) : _) -> pure at
      Status code _ | code == statusNoSuchFile -> failWith "invalid_path" "no such folder there"
      _ -> failWith "internal" "the server didn't say where that folder is"
    -- (The server names a path that isn't there, too: asking what's at it tells.)
    (try (attrsOf s (Stat root)) :: IO (Either SftpError Attrs)) >>= \case
      Right a | fileType a == Directory -> pure root
      Right _ -> failWith "invalid_path" (text root <> " isn't a folder")
      Left (Refused code _) | code == statusNoSuchFile -> failWith "invalid_path" "no such folder there"
      Left e -> throwIO e
  session <- newMVar (Just s)
  replaced <- atomically (stateTVar env.targets (\m -> (Map.lookup tid m, Map.insert tid Target { settings, root, session } m)))
  forM_ replaced \old -> readMVar old.session >>= mapM_ disconnect
  let name = case BS.spanEnd (/= slash) root of
        (_, base) | not (BS.null base) -> text base
        _ -> settings.host
  pure (object [ "name" .= name, "location" .= ("sftp://" <> maybe "" (<> "@") settings.user <> settings.host <> text root) ])
  where
    settingsParser = withObject "settings" \o -> do
      host     <- T.strip <$> o .: "host"
      user     <- blank <$> o .:? "user"
      -- As text (what Settings sends) or as a number (what a config file may well have).
      portText <- o .:? "port" >>= \case
        Just (Number n) -> pure (Just (T.pack (show (truncate n :: Int))))
        Just (String t) -> pure (blank (Just t))
        Nothing         -> pure Nothing
        Just Null       -> pure Nothing
        Just _          -> fail "port: not a port number"
      folder   <- blank <$> o .:? "folder"
      identity <- blank <$> o .:? "identity"
      port <- forM portText \p -> case reads (T.unpack p) of
        [(n, "")] | n > 0 && n < (65536 :: Int) -> pure n
        _ -> fail "port: not a port number"
      pure Settings { host, user, port, folder, identity }
    blank = (>>= \t -> if T.null (T.strip t) then Nothing else Just (T.strip t))


------------------------------------------------------------
-- Paths, and what's said of a file

slash :: Word8
slash = 47


text :: ByteString -> Text
text = TE.decodeUtf8With TE.lenientDecode


(</>) :: ByteString -> ByteString -> ByteString
dir </> name
  | BS.null dir || BS.last dir == slash = dir <> name
  | otherwise                           = dir <> BS.singleton slash <> name


-- | noodleOS's path ("/a/b", from the target's folder) as the server's. A
-- path that would climb out of the folder is refused.
remote :: Target -> Text -> IO ByteString
remote t path = do
  let names = filter (not . T.null) (T.splitOn "/" path)
  when (any (`elem` [".", ".."]) names) (failWith "invalid_path" "outside the folder")
  pure (foldl (</>) t.root (map TE.encodeUtf8 names))


child :: Text -> Text -> Text
child dir name = case T.dropWhileEnd (== '/') dir of
  ""   -> "/" <> name
  dir' -> dir' <> "/" <> name


validName :: Text -> IO ()
validName name =
  when (T.null name || name `elem` [".", ".."] || T.any (== '/') name) (failWith "invalid_path" "not a name")


-- | Refuse if there's something at the path already.
taken :: Session -> ByteString -> IO ()
taken s at = (try (attrsOf s (LStat at)) :: IO (Either SftpError Attrs)) >>= \case
  Right _ -> failWith "exists" "that name is taken"
  Left (Refused code _) | code == statusNoSuchFile -> pure ()
  Left e -> throwIO e


-- | A file or a link is removed; a folder with everything in it.
remove :: Session -> ByteString -> Attrs -> IO ()
remove s at a
  | fileType a == Directory = do
      entries <- listDir s at
      forM_ entries \(name, inside) -> remove s (at </> name) inside
      expectOk s (RmDir at)
  | otherwise = expectOk s (Remove at)


-- | What noodleOS is told of a file: `a` is what's at the path itself. A
-- link is shown as what it points to, or as broken.
info :: Session -> Text -> ByteString -> Attrs -> IO Value
info s path at a
  | fileType a == Link = (try (attrsOf s (Stat at)) :: IO (Either SftpError Attrs)) >>= \case
      Right target -> pure (described target "link")
      Left _       -> pure (described a { size = Nothing } "broken")
  | otherwise = pure (described a "none")
  where
    described :: Attrs -> Text -> Value
    described of' link =
      let isDir = fileType of' == Directory
      in object $
        [ "path" .= path
        , "type" .= (if isDir then "dir" else "file" :: Text)
        , "mime" .= (if isDir then "inode/directory" else text (defaultMimeLookup (T.takeWhileEnd (/= '/') path)))
        , "link" .= link
        ]
        <> [ "size"  .= n | not isDir, Just n <- [of'.size] ]
        <> [ "mtime" .= time m | Just m <- [of'.mtime] ]
        <> [ "atime" .= time m | Just m <- [of'.atime] ]

    time :: Word32 -> String
    time = formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ" . posixSecondsToUTCTime . fromIntegral
