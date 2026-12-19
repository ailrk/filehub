-- | The Google Drive backend plugin: the protocol's requests
-- (NoodleOS.Sidecar.Plugin), answered with Drive's API.
module NoodleOS.GDrive.Plugin
  ( Env(..)
  , newEnv
  , plugin
  , manifest
  ) where

import Control.Concurrent (QSem, newQSem)
import Control.Concurrent.STM (TVar, atomically, modifyTVar', newTVarIO, readTVarIO, stateTVar)
import Control.Exception (IOException, try)
import Control.Monad (forM_, unless, void, when)
import Data.Aeson (FromJSON, Value(Null, Bool, String), object, (.=), (.:), (.:?), withObject)
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.Types (Parser, parseEither, parseMaybe)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as LBS
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time.Clock (NominalDiffTime)
import NoodleOS.GDrive.Auth
import NoodleOS.GDrive.Changes (changesSince)
import NoodleOS.GDrive.Files
import Prelude hiding (id)
import NoodleOS.GDrive.Http
import NoodleOS.GDrive.Login (Client, SignIn, authorizeUrl, clientFrom, exchange, googleSignIn, newSignIn)
import NoodleOS.GDrive.Target
import NoodleOS.GDrive.Upload
import NoodleOS.Sidecar.Plugin (Call(..), Plugin(..), failWith)
import NoodleOS.Sidecar.Protocol (protocolVersion)
import Network.HTTP.Client (Manager, BodyReader, Response, brRead, responseBody, responseStatus)
import Network.HTTP.Types (Status(..))
import Network.Mime (defaultMimeLookup)
import System.Environment (lookupEnv)


data Env = Env
  { manager   :: Manager
  , base      :: String          -- ^ Google's API; NOODLEOS_GDRIVE_API overrides it (tests)
  , slots     :: QSem            -- ^ calls to Google at once, for every target
  , chunkSize :: Int
  , cacheFor  :: NominalDiffTime
  , targets   :: TVar (Map Text Target)
  , signInAt  :: (String, String)                           -- ^ where to sign in, and where a code is traded (Google's; tests have their own)
  , signIns   :: TVar (Map Text (SignIn, BS.ByteString))    -- ^ sign-ins under way, by target, each with where Google sends the browser back
  }


newEnv :: Manager -> IO Env
newEnv manager = do
  base <- fromMaybe "https://www.googleapis.com" <$> lookupEnv "NOODLEOS_GDRIVE_API"
  slots <- newQSem 8
  targets <- newTVarIO Map.empty
  signIns <- newTVarIO Map.empty
  pure Env { manager, base, slots, chunkSize = defaultChunkSize, cacheFor = 20, targets, signInAt = googleSignIn, signIns }


manifest :: Value
manifest = object
  [ "protocol" .= protocolVersion
  , "label"    .= ("Google Drive" :: Text)
  , "icon"     .= ("bxl-google" :: Text)
  , "fields"   .=
      [ field "client"       "OAuth client file" "/etc/noodleos/client.json, to sign in from here (Cloud console: Desktop app)" False
      , field "credentials"  "Credentials file" "or a credentials file: a service account's, or one noodleos-gdrive login made" False
      , field "folder"       "Folder"           "a folder's link or id (default: all of My Drive)" False
      , field "shared_drive" "Shared drive"     "a shared drive's link or id" False
      , field "subject"      "Act as"           "service accounts: the user to act as" False
      ]
  , "supports" .= object [ "folders" .= True, "symlinks" .= True, "usage" .= True, "zip" .= False, "concurrent" .= True, "signIn" .= True, "changes" .= True ]
  ]
  where
    field :: Text -> Text -> Text -> Bool -> Value
    field key label placeholder required = object [ "key" .= key, "label" .= label, "placeholder" .= placeholder, "required" .= required ]


plugin :: Env -> Plugin
plugin env = Plugin { manifest, concurrency = 16, handle = handle env }


handle :: Env -> Call -> IO Value
handle env c = case c.method of
  "target/open"  -> openTarget env c.params
  "target/close" -> do
    tid <- param "target"
    atomically (modifyTVar' env.targets (Map.delete tid))
    pure Null
  -- Signing in from noodleOS (NoodleOS.GDrive.Login): where to send the
  -- browser, and then what Google sent back, for the credential.
  "auth/begin" -> do
    tid      <- param "target"
    redirect <- TE.encodeUtf8 <$> param "redirect"
    client   <- param "config" >>= clientOf
    signIn   <- newSignIn
    atomically (modifyTVar' env.signIns (Map.insert tid (signIn, redirect)))
    pure (object [ "url" .= TE.decodeUtf8 (authorizeUrl (fst env.signInAt) client redirect signIn) ])
  "auth/finish" -> do
    tid    <- param "target"
    client <- param "config" >>= clientOf
    query  <- param "query" :: IO (Map Text Text)
    (signIn, redirect) <- atomically (stateTVar env.signIns (\m -> (Map.lookup tid m, Map.delete tid m)))
      >>= maybe (failWith "denied" "no sign-in was under way for this target: start again") pure
    let sent = [ (TE.encodeUtf8 k, Just (TE.encodeUtf8 v)) | (k, v) <- Map.toList query ]
    exchange env.manager (snd env.signInAt) client redirect signIn sent >>= \case
      Left why         -> failWith "denied" (T.pack why)
      Right credential -> pure (object [ "credential" .= credential ])
  -- What changed since noodleOS last asked, from Drive's feed (NoodleOS.GDrive.Changes).
  "changes/since" -> withTarget \t -> optional "cursor" >>= changesSince t
  "stat"      -> withTarget \t -> do
    path <- param "path"
    l <- splitPath path >>= resolveOr "no such file" t
    pure (info path l.entry)
  "list"      -> withTarget \t -> do
    path <- param "path"
    l <- splitPath path >>= resolveOr "no such folder" t
    unless (l.entry.kind == Folder) (failWith "not_found" "not a folder")
    es <- listing t l.entry.content
    pure (Aeson.toJSON [ info (child path e.name) e | e <- es ])
  "read"      -> withTarget \t -> do
    path   <- param "path"
    offset <- fromMaybe 0 <$> optional "offset"
    len    <- optional "length"
    l <- splitPath path >>= resolveOr "no such file" t
    readContents t l.entry offset len c.send
    pure Null
  "write"     -> withTarget \t -> do
    (folder, name) <- param "path" >>= splitPath >>= inFolder t
    existing <- findIn t folder name
    let mime = TE.decodeUtf8 (defaultMimeLookup name)
    dest <- case existing of
      Nothing -> pure (NewFile name folder)
      Just e -> case e.kind of
        Blob     -> pure (Replace e.content)
        Folder   -> failWith "exists" (name <> " is a folder")
        Native _ -> failWith "denied" (name <> " is a Google Docs file: it can't be overwritten, only replaced after deleting it")
        Hidden   -> failWith "denied" name
    void (upload t.api t.chunkSize dest mime c.receive)
    forgetListings t [folder]
    pure Null
  "newFile"   -> withTarget \t -> create t (\name -> [ "mimeType" .= TE.decodeUtf8 (defaultMimeLookup name) ])
  "newFolder" -> withTarget \t -> create t (const [ "mimeType" .= folderMime ])
  "copyLink"  -> withTarget \t -> do
    from <- param "from" >>= splitPath >>= resolveOr "no such link" t
    target <- case from.entry.object.shortcut of
      Just (target, _) | from.entry.link -> pure target
      _ -> failWith "invalid_path" "not a shortcut"
    (folder, name) <- param "to" >>= splitPath >>= inFolder t
    taken t folder name
    void $ newObject t.api (object [ "name" .= name, "parents" .= [folder], "mimeType" .= shortcutMime, "shortcutDetails" .= object [ "targetId" .= target ] ])
    forgetListings t [folder]
    pure Null
  "move"      -> withTarget \t -> do
    moves <- param "moves" :: IO [(Text, Text)]
    forM_ moves \(from, to) -> do
      src <- splitPath from >>= resolveOr "no such file" t
      srcParent <- maybe (failWith "denied" "won't move the whole folder") pure src.parent
      (folder, name) <- splitPath to >>= inFolder t
      taken t folder name
      let rename = [ "name" .= driveName src.entry name | name /= src.entry.name ]
          parents = [ ("addParents", Just (TE.encodeUtf8 folder)) | folder /= srcParent ]
                 <> [ ("removeParents", Just (TE.encodeUtf8 srcParent)) | folder /= srcParent ]
      patch t.api src.entry.object.id parents (object rename)
      forgetListings t [srcParent, folder]
    pure Null
  "rename"    -> withTarget \t -> do
    name <- param "name"
    validName name
    src <- param "path" >>= splitPath >>= resolveOr "no such file" t
    parent <- maybe (failWith "denied" "won't rename the whole folder") pure src.parent
    unless (name == src.entry.name) do
      taken t parent name
      patch t.api src.entry.object.id [] (object [ "name" .= driveName src.entry name ])
      forgetListings t [parent]
    pure Null
  "delete"    -> withTarget \t -> do
    src <- param "path" >>= splitPath >>= resolveOr "no such file" t
    parent <- maybe (failWith "denied" "won't delete the whole folder") pure src.parent
    if t.trash
      then patch t.api src.entry.object.id [] (object [ "trashed" .= True ])
      else void (call t.api "DELETE" ("/drive/v3/files/" <> T.unpack src.entry.object.id) [ ("supportsAllDrives", Just "true") ] NoBody)
    forgetListings t [parent, src.entry.content]
    pure Null
  "usage"     -> withTarget \t -> case t.drive of
    Just _  -> pure (object [])     -- a shared drive has no quota of its own
    Nothing -> do
      v <- callJSON t.api "GET" "/drive/v3/about" [ ("fields", Just "storageQuota(limit,usage)") ] NoBody
      let quota = parseMaybe (withObject "about" \o -> o .: "storageQuota" >>= withObject "quota" \q -> (,) <$> q .:? "usage" <*> q .:? "limit") v
          number = (>>= \s -> fst <$> BC.readInteger (TE.encodeUtf8 s))
      pure case quota of
        Just (used, limit) -> object ([ "used" .= fromMaybe 0 (number used) ] <> [ "total" .= l | Just l <- [number limit] ])
        Nothing -> object []
  other -> failWith "unsupported" ("unknown method " <> other)
  where
    param :: FromJSON a => Text -> IO a
    param k = either (\e -> failWith "invalid_path" ("bad request: " <> T.pack e)) pure
      (parseEither (withObject "params" (.: Key.fromText k)) c.params)

    optional :: FromJSON a => Text -> IO (Maybe a)
    optional k = either (\e -> failWith "invalid_path" ("bad request: " <> T.pack e)) pure
      (parseEither (withObject "params" (.:? Key.fromText k)) c.params)

    withTarget k = do
      tid <- param "target"
      Map.lookup tid <$> readTVarIO env.targets >>= maybe (failWith "unavailable" "that target isn't open") k

    create t extra = do
      path <- param "path"
      (folder, name) <- splitPath path >>= inFolder t
      taken t folder name
      o <- newObject t.api (object ([ "name" .= name, "parents" .= [folder] ] <> extra name))
      forgetListings t [folder]
      e <- maybe (failWith "internal" "Google Drive made something it won't show") pure (entryOf o)
      pure (info path (named name e))

    taken t folder name = do
      exists <- isJust <$> findIn t folder name
      when exists (failWith "exists" (name <> " already exists"))


-- | The folder a new path goes in, and its name.
inFolder :: Target -> [Text] -> IO (Text, Text)
inFolder t names = case reverse names of
  [] -> failWith "invalid_path" "that's the whole folder"
  (name : up) -> do
    validName name
    l <- resolveOr "no such folder" t (reverse up)
    unless (l.entry.kind == Folder) (failWith "invalid_path" "not in a folder")
    pure (l.entry.content, name)


child :: Text -> Text -> Text
child dir name = case T.dropWhileEnd (== '/') dir of
  ""  -> "/" <> name
  dir' -> dir' <> "/" <> name


info :: Text -> Entry -> Value
info path e = object $
  [ "path" .= path
  , "type" .= (if e.kind == Folder then "dir" else "file" :: Text)
  , "mime" .= mime
  , "link" .= (if e.link then "link" else "none" :: Text)
  ]
  <> [ "size"  .= s | e.kind == Blob, not e.link, Just s <- [e.object.size] ]
  <> [ "mtime" .= m | Just m <- [e.object.modified] ]
  <> [ "atime" .= a | Just a <- [e.object.viewed] ]
  where
    mime = case e.kind of
      Folder   -> "inode/directory"
      Native x -> x.mime
      _        -> maybe e.object.mimeType snd (if e.link then e.object.shortcut else Nothing)


newObject :: Api -> Value -> IO Object
newObject api meta = callJSON api "POST" "/drive/v3/files"
  [ ("fields", Just (TE.encodeUtf8 objectFields)), ("supportsAllDrives", Just "true") ] (JsonBody meta)


patch :: Api -> Text -> Query -> Value -> IO ()
patch api fid query meta = void $ call api "PATCH" ("/drive/v3/files/" <> T.unpack fid)
  ([ ("supportsAllDrives", Just "true"), ("fields", Just "id") ] <> query) (JsonBody meta)


-- | A file's bytes, from `offset`, at most `len` of them. A Google Doc is
-- exported (whole: Drive doesn't do ranges of exports).
readContents :: Target -> Entry -> Integer -> Maybe Integer -> (BS.ByteString -> IO ()) -> IO ()
readContents t e offset len send
  | len == Just 0 = pure ()
  | otherwise = case e.kind of
      Folder   -> failWith "invalid_path" "that's a folder"
      Hidden   -> failWith "unsupported" "this kind of Google file can't be downloaded"
      Native x -> callStream t.api "GET" ("/drive/v3/files/" <> T.unpack e.content <> "/export")
                    [ ("mimeType", Just (TE.encodeUtf8 x.mime)) ] NoBody [] (pump offset)
      Blob
        | not e.link, Just size <- e.object.size, offset >= size -> pure ()
        | otherwise -> callStream t.api "GET" ("/drive/v3/files/" <> T.unpack e.content)
            [ ("alt", Just "media"), ("supportsAllDrives", Just "true") ] NoBody range \resp ->
              -- 206: the range asked for; 200: all of it, to cut here.
              pump (if statusCode (responseStatus resp) == 206 then 0 else offset) resp
  where
    range
      | offset == 0, Nothing <- len = []
      | otherwise = [("Range", BC.pack ("bytes=" <> show offset <> "-" <> maybe "" (\l -> show (offset + l - 1)) len))]

    pump :: Integer -> Response BodyReader -> IO ()
    pump skip0 resp = do
      left <- newIORef (skip0, len)
      let loop = do
            chunk <- brRead (responseBody resp)
            (skip, want) <- readIORef left
            unless (BS.null chunk || want == Just 0) do
              let afterSkip = BS.drop (fromIntegral skip) chunk
                  piece = maybe afterSkip (\w -> BS.take (fromIntegral w) afterSkip) want
              unless (BS.null piece) (send piece)
              modifyIORef' left \_ ->
                ( max 0 (skip - fromIntegral (BS.length chunk))
                , subtract (fromIntegral (BS.length piece)) <$> want )
              loop
      loop


openTarget :: Env -> Value -> IO Value
openTarget env params = do
  (tid, cfg) <- either (\e -> failWith "invalid_path" (T.pack e)) pure $
    parseEither (withObject "params" \o -> (,) <$> o .: "target" <*> o .: "config") params
  settings <- either (\e -> failWith "invalid_path" ("bad settings: " <> T.pack e)) pure (parseEither settingsParser cfg)
  -- Who to be: a credentials file, or what a sign-in from noodleOS made (it
  -- keeps that, and sends it along). With neither, signing in is what's needed.
  signedIn <- either (\e -> failWith "invalid_path" (T.pack e)) pure (parseEither (withObject "params" (.:? "credential")) params)
  fromEnv  <- lookupEnv "GOOGLE_APPLICATION_CREDENTIALS"
  folder <- traverse (idFrom "folder") settings.folder
  drive  <- traverse (idFrom "shared_drive") settings.sharedDrive
  creds  <- case (T.unpack <$> settings.credentials, signedIn, fromEnv) of
    (Just path, _, _)            -> readCredentials path settings.subject
    (Nothing, Just credential, _) -> credentialsFrom "the sign-in noodleOS kept isn't usable" settings.subject credential
    (Nothing, Nothing, Just path) -> readCredentials path settings.subject
    (Nothing, Nothing, Nothing)
      | Just _ <- settings.client -> failWith "sign_in" "Sign in to Google to use this Drive"
      | otherwise -> failWith "invalid_path" "name an OAuth client file (client) to sign in from here, or a credentials file (credentials)"
  tokens <- newTokens env.manager creds
  let api = Api { manager = env.manager, base = env.base, token = accessToken tokens, forget = forgetToken tokens, slots = env.slots }
  _ <- accessToken tokens   -- signs in now: a bad credential is reported here, not on first use
  rootObj <- case (folder, drive) of
    (Just f, _) -> getObject api f
    (Nothing, Just d) -> do
      name <- callJSON api "GET" ("/drive/v3/drives/" <> T.unpack d) [ ("fields", Just "id,name") ] NoBody
                >>= either (failWith "internal" . T.pack) pure . parseEither (withObject "drive" (.: "name"))
      pure Object { id = d, name, mimeType = folderMime, size = Nothing, modified = Nothing, viewed = Nothing, created = Nothing, shortcut = Nothing }
    (Nothing, Nothing) -> getObject api "root"
  unless (rootObj.mimeType == folderMime) (failWith "invalid_path" (rootObj.name <> " isn't a folder"))
  about <- callJSON api "GET" "/drive/v3/about" [ ("fields", Just "user(emailAddress)") ] NoBody
  let account = fromMaybe (credentialName creds) $
        parseMaybe (withObject "about" \o -> o .: "user" >>= withObject "user" (.: "emailAddress")) about
  root <- maybe (failWith "internal" "the folder can't be shown") pure (entryOf rootObj)
  listings <- newTVarIO Map.empty
  places   <- newTVarIO Map.empty
  let target = Target { api, root = named "" root, drive, trash = settings.trash, chunkSize = env.chunkSize, account, cacheFor = env.cacheFor, listings, places }
  atomically (modifyTVar' env.targets (Map.insert tid target))
  pure (object [ "name" .= rootObj.name, "location" .= ("gdrive://" <> account <> "/" <> rootObj.name) ])
  where
    credentialName = \case
      ServiceAccount { email, subject } -> fromMaybe email subject
      AuthorizedUser {} -> "me"


data Settings = Settings
  { client      :: Maybe Text
  , credentials :: Maybe Text
  , folder      :: Maybe Text
  , sharedDrive :: Maybe Text
  , subject     :: Maybe Text
  , trash       :: Bool
  }


settingsParser :: Value -> Parser Settings
settingsParser = withObject "settings" \o -> do
  client      <- text o "client"
  credentials <- text o "credentials"
  folder      <- text o "folder"
  sharedDrive <- text o "shared_drive"
  subject     <- text o "subject"
  trash       <- o .:? "trash" >>= \case
    Nothing         -> pure True
    Just (Bool b)   -> pure b
    Just (String s) | T.toLower s `elem` ["false", "no", "0"] -> pure False
                    | otherwise -> pure True
    Just _          -> fail "trash: true or false"
  pure Settings { client, credentials, folder, sharedDrive, subject, trash }
  where
    -- An empty field is a field not given: Settings sends every field.
    text o k = (>>= \s -> if T.null (T.strip s) then Nothing else Just (T.strip s)) <$> o .:? k


-- | The OAuth client a target's settings name, to sign in with.
clientOf :: Value -> IO Client
clientOf cfg = do
  settings <- either (\e -> failWith "invalid_path" ("bad settings: " <> T.pack e)) pure (parseEither settingsParser cfg)
  path <- maybe (failWith "invalid_path" "client: name an OAuth client file to sign in with") (pure . T.unpack) settings.client
  bytes <- try (LBS.readFile path) >>= \case
    Left (_ :: IOException) -> failWith "invalid_path" ("can't read the OAuth client file " <> T.pack path)
    Right b -> pure b
  maybe (failWith "invalid_path" (T.pack path <> " isn't an OAuth client file (Cloud console → Credentials → OAuth client → Desktop app → Download JSON)")) pure (clientFrom bytes)


-- | An id, from an id or a link to it (…/folders/<id>, …/drive/<id>, ?id=<id>).
idFrom :: Text -> Text -> IO Text
idFrom what s =
  let afterKey k = T.takeWhile (\ch -> ch /= '/' && ch /= '?' && ch /= '&' && ch /= '#') . snd . T.breakOnEnd k
      candidate
        | "/folders/" `T.isInfixOf` s = afterKey "/folders/" s
        | "/drives/" `T.isInfixOf` s = afterKey "/drives/" s
        | "id=" `T.isInfixOf` s = afterKey "id=" s
        | otherwise = s
  in if validId candidate then pure candidate else failWith "invalid_path" (what <> ": not a link to, or the id of, a Google Drive folder")
