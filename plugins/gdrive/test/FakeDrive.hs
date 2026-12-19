-- | Enough of Google Drive (and its sign-in) to test against: files in memory,
-- listings in pages of two, resumable uploads, exports, and failures on cue.
module FakeDrive
  ( Fake(..)
  , FFile(..)
  , newFake
  , app
  , seed
  , fileNamed
  , elsewhere
  , epoch
  , folder
  ) where

import Control.Concurrent.STM
import Data.Aeson (Value(..), object, (.=), (.:?), withObject)
import Data.Aeson qualified as Aeson
import Data.Aeson.Types (parseMaybe)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as LBS
import Data.List (find, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time.Clock (UTCTime, addUTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Network.HTTP.Types
import Network.Wai
import Text.Read (readMaybe)


data FFile = FFile
  { fid      :: Text
  , name     :: Text
  , mime     :: Text
  , parents  :: [Text]
  , content  :: ByteString
  , created  :: UTCTime
  , trashed  :: Bool
  , target   :: Maybe Text     -- ^ a shortcut's
  } deriving Show


data Session = Session { dest :: Either (Text, [Text], Text) Text, received :: ByteString }


data Fake = Fake
  { files       :: TVar (Map Text FFile)
  , sessions    :: TVar (Map Int Session)
  , counter     :: TVar Int
  , faults      :: TVar [Int]            -- ^ statuses the next Drive calls answer with, instead
  , chunkFaults :: TVar Int              -- ^ upload chunks to take half of, then fail
  , valid       :: TVar [Text]           -- ^ access tokens that work
  , issued      :: TVar Int
  , assertions  :: TVar [Text]           -- ^ service account JWTs received
  , port        :: TVar Int
  , changed     :: TVar [Text]           -- ^ the feed of changes: the ids of what changed, oldest first
  }


newFake :: IO Fake
newFake = Fake <$> newTVarIO Map.empty <*> newTVarIO Map.empty <*> newTVarIO 0 <*> newTVarIO [] <*> newTVarIO 0
               <*> newTVarIO [] <*> newTVarIO 0 <*> newTVarIO [] <*> newTVarIO 0 <*> newTVarIO []


-- | Something done to the Drive from elsewhere: the files as they are after,
-- and the ids of what changed, for the feed.
elsewhere :: Fake -> [Text] -> (Map Text FFile -> Map Text FFile) -> IO ()
elsewhere f ids change = atomically do
  modifyTVar' f.files change
  modifyTVar' f.changed (<> ids)


epoch :: UTCTime
epoch = posixSecondsToUTCTime 1767225600


folder, doc, form, shortcut :: Text
folder   = "application/vnd.google-apps.folder"
doc      = "application/vnd.google-apps.document"
form     = "application/vnd.google-apps.form"
shortcut = "application/vnd.google-apps.shortcut"


-- | My Drive, with: docs/ (inner.txt), a Doc, a Form, two photo.jpg, a/b, and
-- a shortcut to docs.
seed :: Fake -> IO ()
seed f = atomically do
  let mk n (i, nm, m, ps, c, t) = (i, FFile i nm m ps c (addUTCTime n epoch) False t)
  writeTVar f.files $ Map.fromList $ zipWith mk [0 ..]
    [ ("rootid",  "My Drive",  folder, [], "", Nothing)
    , ("docsid",  "docs",      folder, ["rootid"], "", Nothing)
    , ("innerid", "inner.txt", "text/plain", ["docsid"], "inside", Nothing)
    , ("reportid", "Report",   doc, ["rootid"], "", Nothing)
    , ("hugeid",  "huge",      doc, ["rootid"], "", Nothing)
    , ("formid",  "Survey",    form, ["rootid"], "", Nothing)
    , ("photo1id", "photo.jpg", "image/jpeg", ["rootid"], "first", Nothing)
    , ("photo2id", "photo.jpg", "image/jpeg", ["rootid"], "second", Nothing)
    , ("slashid", "a/b",       "text/plain", ["rootid"], "slash", Nothing)
    , ("linkid",  "to-docs",   shortcut, ["rootid"], "", Just "docsid")
    ]


fileNamed :: Fake -> Text -> IO (Maybe FFile)
fileNamed f n = find (\x -> x.name == n && not x.trashed) . Map.elems <$> readTVarIO f.files


meta :: Map Text FFile -> FFile -> Value
meta all' x = object $
  [ "id" .= x.fid, "name" .= x.name, "mimeType" .= x.mime
  , "createdTime" .= x.created, "modifiedTime" .= x.created ]
  <> [ "size" .= T.pack (show (BS.length x.content)) | not ("application/vnd.google-apps" `T.isPrefixOf` x.mime) ]
  <> [ "shortcutDetails" .= object [ "targetId" .= t, "targetMimeType" .= maybe "" (.mime) (Map.lookup t all') ] | Just t <- [x.target] ]


json :: Status -> Value -> Response
json s v = responseLBS s [(hContentType, "application/json")] (Aeson.encode v)

driveErr :: Int -> Text -> Text -> Response
driveErr code reason msg = json (mkStatus code "") (object [ "error" .= object
  [ "code" .= code, "message" .= msg, "errors" .= [ object [ "reason" .= reason ] ] ] ])


app :: Fake -> Application
app f req respond = do
  body <- LBS.toStrict <$> strictRequestBody req
  let q k = join' (lookup k (queryString req))
      join' = maybe Nothing id
      bearer = lookup hAuthorization (requestHeaders req) >>= BS.stripPrefix "Bearer "
  case pathInfo req of
    ["token"] -> token body >>= respond
    path -> do
      ok <- maybe (pure False) (\b -> (TE.decodeUtf8 b `elem`) <$> readTVarIO f.valid) bearer
      fault <- atomically do
        fs <- readTVar f.faults
        case fs of
          (s : rest) | path /= ["upload", "session"] -> writeTVar f.faults rest >> pure (Just s)
          _ -> pure Nothing
      if | not ok -> respond (driveErr 401 "authError" "Invalid Credentials")
         | Just 429 <- fault -> respond (driveErr 429 "rateLimitExceeded" "slow down")
         | Just s <- fault -> respond (driveErr s "backendError" "oops")
         | otherwise -> route path (requestMethod req) q body (lookup "Range" (requestHeaders req)) (lookup "Content-Range" (requestHeaders req)) >>= respond
  where
    token body = do
      let form' = parseSimpleQuery body
      case (lookup "grant_type" form', lookup "refresh_token" form') of
        -- A sign-in's code, traded for a refresh token: the right code, with the verifier that goes with it.
        (Just "authorization_code", _)
          | lookup "code" form' == Just "the-code", Just v <- lookup "code_verifier" form', not (BS.null v) ->
              pure (json status200 (object [ "access_token" .= ("first" :: Text), "refresh_token" .= ("good" :: Text), "expires_in" .= (3600 :: Int) ]))
          | otherwise -> pure (json status400 (object [ "error" .= ("invalid_grant" :: Text) ]))
        (_, Just "revoked") -> pure (json status400 (object [ "error" .= ("invalid_grant" :: Text), "error_description" .= ("Token has been expired or revoked." :: Text) ]))
        _ -> do
          tok <- atomically do
            n <- (+ 1) <$> readTVar f.issued
            writeTVar f.issued n
            modifyTVar' f.valid (("tok" <> T.pack (show n)) :)
            mapM_ (\a -> modifyTVar' f.assertions (TE.decodeUtf8 a :)) (lookup "assertion" form')
            pure ("tok" <> T.pack (show n))
          pure (json status200 (object [ "access_token" .= tok, "expires_in" .= (3600 :: Int) ]))

    route path method q body range contentRange = case (method, path) of
      ("GET", ["drive", "v3", "about"]) -> pure $ json status200 (object
        [ "storageQuota" .= object [ "usage" .= ("1234" :: Text), "limit" .= ("10000" :: Text) ]
        , "user" .= object [ "emailAddress" .= ("me@example.com" :: Text) ] ])
      ("GET", ["drive", "v3", "drives", d]) -> pure (json status200 (object [ "id" .= d, "name" .= ("Team" :: Text) ]))
      ("GET", ["drive", "v3", "changes", "startPageToken"]) -> do
        n <- length <$> readTVarIO f.changed
        pure (json status200 (object [ "startPageToken" .= show n ]))
      -- Two changes a page; a token from further on than the feed goes is refused, as one too old is.
      ("GET", ["drive", "v3", "changes"]) -> do
        feed <- readTVarIO f.changed
        all' <- readTVarIO f.files
        let change i = object $ [ "fileId" .= i, "removed" .= Map.notMember i all' ]
              <> [ "file" .= object [ "parents" .= x.parents, "mimeType" .= x.mime, "trashed" .= x.trashed ] | Just x <- [Map.lookup i all'] ]
        pure case q "pageToken" >>= readMaybe . BC.unpack of
          Just from | from <= length feed ->
            json status200 (object ([ "changes" .= map change (take 2 (drop from feed)) ]
              <> if from + 2 < length feed then [ "nextPageToken" .= show (from + 2) ] else [ "newStartPageToken" .= show (length feed) ]))
          _ -> driveErr 400 "invalid" "Invalid Value"
      ("GET", ["drive", "v3", "files", i]) | q "fields" == Just "parents" -> withFile i \x _ ->
        pure (json status200 (object [ "parents" .= x.parents ]))
      ("GET", ["drive", "v3", "files"]) -> do
        all' <- readTVarIO f.files
        let qtext = maybe "" TE.decodeUtf8 (q "q")
            parent = T.takeWhile (/= '\'') (T.drop 1 qtext)
            kids = sortOn (.fid) [ x | x <- Map.elems all', parent `elem` x.parents, not x.trashed ]
            from = maybe 0 (read . BC.unpack) (q "pageToken")
            page = take 2 (drop from kids)
        pure $ json status200 (object ([ "files" .= map (meta all') page ] <> [ "nextPageToken" .= show (from + 2) | from + 2 < length kids ]))
      ("GET", ["drive", "v3", "files", i, "export"]) -> withFile i \x _ ->
        if x.name == "huge" then pure (driveErr 403 "exportSizeLimitExceeded" "This file is too large to be exported.")
        else pure (responseLBS status200 [] (LBS.fromStrict ("exported " <> TE.encodeUtf8 x.name <> " as " <> fromMaybe "" (q "mimeType"))))
      ("GET", ["drive", "v3", "files", i]) -> withFile i \x all' -> case q "alt" of
        Just "media" -> pure case range >>= BS.stripPrefix "bytes=" of
          Nothing -> responseLBS status200 [] (LBS.fromStrict x.content)
          Just r  -> let (a, b) = BC.break (== '-') r
                         start = read (BC.unpack a)
                         end = if BS.length b > 1 then read (BC.unpack (BS.drop 1 b)) else BS.length x.content - 1
                     in responseLBS status206 [] (LBS.fromStrict (BS.take (end - start + 1) (BS.drop start x.content)))
        _ -> pure (json status200 (meta all' x))
      ("POST", ["drive", "v3", "files"]) -> do
        let v = Aeson.decodeStrict body :: Maybe Value
            get' k = v >>= parseMaybe (withObject "m" (.:? k)) >>= id
            tgt = v >>= parseMaybe (withObject "m" \o -> o .:? "shortcutDetails" >>= maybe (pure Nothing) (withObject "s" (.:? "targetId")))
        x <- newFile (fromMaybe "" (get' "name")) (fromMaybe [] (get' "parents")) (fromMaybe "application/octet-stream" (get' "mimeType")) "" (tgt >>= id)
        all' <- readTVarIO f.files
        pure (json status200 (meta all' x))
      ("PATCH", ["drive", "v3", "files", i]) -> withFile i \x _ -> do
        let v = Aeson.decodeStrict body :: Maybe Value
            name' = v >>= parseMaybe (withObject "m" (.:? "name")) >>= id
            trashed' = v >>= parseMaybe (withObject "m" (.:? "trashed")) >>= id
            add = maybe [] (\p -> [TE.decodeUtf8 p]) (q "addParents")
            remove = maybe [] (\p -> [TE.decodeUtf8 p]) (q "removeParents")
            x' = x { name = fromMaybe x.name name', trashed = fromMaybe x.trashed trashed'
                   , parents = filter (`notElem` remove) x.parents <> add }
        atomically (modifyTVar' f.files (Map.insert i x'))
        pure (json status200 (object [ "id" .= i ]))
      ("DELETE", ["drive", "v3", "files", i]) -> withFile i \_ _ -> do
        atomically (modifyTVar' f.files (Map.delete i))
        pure (responseLBS status204 [] "")
      ("POST", ["upload", "drive", "v3", "files"]) -> do
        let v = Aeson.decodeStrict body :: Maybe Value
            get' k = v >>= parseMaybe (withObject "m" (.:? k)) >>= id
        startSession (Left (fromMaybe "" (get' "name"), fromMaybe [] (get' "parents"), "application/octet-stream"))
      ("PATCH", ["upload", "drive", "v3", "files", i]) -> withFile i \_ _ -> startSession (Right i)
      ("PUT", ["upload", "session", n]) -> chunk (read (T.unpack n)) body (fromMaybe "" contentRange)
      _ -> pure (driveErr 404 "notFound" ("no route " <> T.pack (show (method, path))))

    withFile i k = do
      all' <- readTVarIO f.files
      let i' = if i == "root" then "rootid" else i
      case Map.lookup i' all' of
        Just x | not x.trashed -> k x all'
        _ -> pure (driveErr 404 "notFound" ("File not found: " <> i))

    newFile name ps mime content tgt = atomically do
      n <- (+ 1) <$> readTVar f.counter
      writeTVar f.counter n
      let x = FFile ("new" <> T.pack (show n)) name mime ps content (addUTCTime (1000 + fromIntegral n) epoch) False tgt
      modifyTVar' f.files (Map.insert x.fid x)
      pure x

    startSession dest = do
      (n, p) <- atomically do
        n <- (+ 1) <$> readTVar f.counter
        writeTVar f.counter n
        modifyTVar' f.sessions (Map.insert n (Session dest ""))
        (n,) <$> readTVar f.port
      pure (responseLBS status200 [("Location", BC.pack ("http://127.0.0.1:" <> show p <> "/upload/session/" <> show n))] "")

    -- Content-Range: bytes a-b/total | bytes a-b/* | bytes */total | bytes */*
    chunk n body cr = do
      let spec = fromMaybe "" (BS.stripPrefix "bytes " cr)
          (r, totalS) = BC.break (== '/') spec
          total = if totalS == "/*" then Nothing else Just (read (BC.unpack (BS.drop 1 totalS)) :: Int)
          start = if r == "*" then Nothing else Just (read (BC.unpack (BC.takeWhile (/= '-') r)) :: Int)
      fail' <- atomically do
        c <- readTVar f.chunkFaults
        if c > 0 && not (BS.null body) then writeTVar f.chunkFaults (c - 1) >> pure True else pure False
      ms <- Map.lookup n <$> readTVarIO f.sessions
      case ms of
        Nothing -> pure (driveErr 404 "notFound" "no such upload")
        Just s
          | Just a <- start, a /= BS.length s.received -> pure (driveErr 400 "badRange" "chunk at the wrong offset")
          | otherwise -> do
              let taken = if fail' then BS.take (BS.length body `div` 2) body else body
                  s' = s { received = s.received <> taken }
              atomically (modifyTVar' f.sessions (Map.insert n s'))
              if | fail' -> pure (driveErr 503 "backendError" "dropped")
                 | Just t <- total, t == BS.length s'.received -> finish n s'
                 | otherwise -> pure (responseLBS (mkStatus 308 "Resume Incomplete")
                     [ ("Range", BC.pack ("bytes=0-" <> show (BS.length s'.received - 1))) | not (BS.null s'.received) ] "")

    finish n s = do
      atomically (modifyTVar' f.sessions (Map.delete n))
      x <- case s.dest of
        Left (name, ps, mime) -> newFile name ps mime s.received Nothing
        Right i -> atomically do
          modifyTVar' f.files (Map.adjust (\x -> x { content = s.received }) i)
          (Map.! i) <$> readTVar f.files
      all' <- readTVarIO f.files
      pure (json status200 (meta all' x))


