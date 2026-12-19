{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE LambdaCase #-}
-- | Files on a WebDAV server (RFC 4918), by plain HTTP: PROPFIND lists and
-- describes, GET reads (with Range), PUT writes, MOVE moves, DELETE deletes,
-- MKCOL makes a folder.
--
-- Paths are noodleOS's ("/a/b", from the target's root "/"), turned into URLs
-- under the target's folder and back: hrefs in answers may be full URLs or
-- server paths, and are percent-encoded.
module NoodleOS.Storage.WebDAV
  ( get
  , ls
  , readStream
  , write
  , mv
  , rename
  , delete
  , new
  , newFolder
  , download
  , isDirectory
  , doesExist
  , usage
  , reachable
    -- * Pure parts (for tests)
  , urlOf
  , pathOf
  , parseMultistatus
  , validator
  , parseValidator
  ) where

import NoodleOS.Prelude
import UnliftIO.Exception (tryAny)
import Conduit (ConduitT, ResourceT, bracketP, runResourceT, transPipe)
import Control.Monad.Trans.Resource (getInternalState, runInternalState)
import Data.ClientPath (AbsPath(..))
import Data.DiskUsage (DiskUsage(..))
import Data.File (File(..), FileContent(..), FileInfo, FileType(..), FileWithContent, IsLink(..))
import NoodleOS.Error (Error'(..), NoodleOSError(..))
import Network.HTTP.Client (Request, RequestBody(..), applyBasicAuth, httpLbs, method, parseRequest, requestBody, requestHeaders, responseBody, responseClose, responseOpen, responseStatus)
import Network.HTTP.Client.Conduit (bodyReaderSource, requestBodySource, requestBodySourceChunked)
import Network.HTTP.Types (Status(..), hRange)
import Network.HTTP.Types.URI (urlDecode, urlEncode)
import Network.Mime (defaultMimeLookup)
import Cache.Key (CacheKey, SomeCacheKey(..))
import Data.Typeable (Typeable)
import NoodleOS.Storage (MonadStorage)
import NoodleOS.Storage.CacheKey (CacheKind, storageKey)
import Control.Service.Cache (MonadCache(..))
import Data.ByteString.Builder qualified as Builder
import NoodleOS.Target.Types (targetIdBuilder)
import System.FilePath (takeDirectory, (</>))
import NoodleOS.Target.WebDAV (Target(..), WebDAV)
import Text.Read (readMaybe)
import Text.XML (def, parseLBS)
import Text.XML.Cursor (Cursor, content, fromDocument, laxElement, ($/), ($//), (&/))


------------------------------------------------------------
-- Operations

get :: MonadStorage m => Target WebDAV -> AbsPath -> m FileInfo
get dav path = stat dav path >>= maybe (throwIO (NoodleOSError InvalidPath "no such file")) pure


ls :: MonadStorage m => Target WebDAV -> AbsPath -> m [FileInfo]
ls dav dir = children dav dir >>= maybe (throwIO (NoodleOSError InvalidDir "no such folder")) pure


isDirectory :: MonadStorage m => Target WebDAV -> AbsPath -> m Bool
isDirectory dav path = maybe False ((== Dir) . (.content)) <$> stat dav path


doesExist :: MonadStorage m => Target WebDAV -> AbsPath -> m Bool
doesExist dav path = isJust <$> stat dav path


-- | The bytes from an offset, up to a length (an HTTP Range).
readStream :: MonadStorage m => Target WebDAV -> FileInfo -> Maybe Integer -> Maybe Integer -> m (ConduitT () ByteString (ResourceT IO) ())
readStream dav file mOff mLen = do
  req <- request dav "GET" file.path
  let range = case (mOff, mLen) of
        (Nothing, Nothing) -> []
        (off, len)         -> let from = fromMaybe 0 off
                               in [(hRange, txt_encode (txt_pack ("bytes=" <> show from <> "-" <> maybe "" (\l -> show (from + l - 1)) len)))]
      req' = req { requestHeaders = range <> requestHeaders req }
  pure $ bracketP (responseOpen req' dav.manager) responseClose \resp ->
    case statusCode (responseStatus resp) of
      s | s `elem` [200, 206] -> bodyReaderSource (responseBody resp)
      401 -> liftIO (throwIO (NoodleOSError TargetError "The WebDAV server refused the login: check the username and password"))
      _   -> liftIO (throwIO (NoodleOSError InvalidPath "no such file"))


-- | PUT, streamed: with its length when it's known, chunked when not.
write :: MonadStorage m => Target WebDAV -> FileWithContent -> m ()
write dav File { path, size, content = body } = do
  req <- request dav "PUT" path
  status <- case body of
    FileContentRaw bytes -> send dav req { requestBody = RequestBodyBS bytes }
    FileContentNull      -> send dav req { requestBody = RequestBodyBS "" }
    FileContentDir _     -> throwIO (NoodleOSError WriteError "a folder isn't written with PUT")
    FileContentConduit source -> liftIO $ runResourceT do
      -- The source lives in ResourceT (an open file, a download); run it in
      -- this one's state, so it's cleaned up when the upload is done.
      st <- getInternalState
      let source' = transPipe (`runInternalState` st) source
          body'   = maybe (requestBodySourceChunked source') (\n -> requestBodySource (fromIntegral n) source') size
      liftIO (statusCode . responseStatus <$> httpLbs req { requestBody = body' } dav.manager)
  forget dav path
  unless (status `elem` [200, 201, 204]) do
    throwIO (NoodleOSError WriteError [i|WebDAV PUT answered #{status}|])


mv :: MonadStorage m => Target WebDAV -> [(AbsPath, AbsPath)] -> m ()
mv dav = traverse_ \(from, to) -> move dav from to


rename :: MonadStorage m => Target WebDAV -> AbsPath -> String -> m ()
rename dav from@(AbsPath p) name = move dav from (AbsPath (takeDirectory p </> name))


delete :: MonadStorage m => Target WebDAV -> AbsPath -> m ()
delete dav path = do
  status <- send dav =<< request dav "DELETE" path
  forget dav path
  unless (status `elem` [200, 204, 404]) do
    throwIO (NoodleOSError WriteError [i|WebDAV DELETE answered #{status}|])


new :: MonadStorage m => Target WebDAV -> AbsPath -> m FileInfo
new dav path = do
  taken <- doesExist dav path
  when taken do throwIO (NoodleOSError FileExists "a file with that name already exists")
  status <- send dav . (\r -> r { requestBody = RequestBodyBS "" }) =<< request dav "PUT" path
  forget dav path
  unless (status `elem` [200, 201, 204]) do
    throwIO (NoodleOSError WriteError [i|WebDAV PUT answered #{status}|])
  get dav path


newFolder :: MonadStorage m => Target WebDAV -> AbsPath -> m FileInfo
newFolder dav path = do
  status <- send dav =<< request dav "MKCOL" path
  forget dav path
  case status of
    201 -> get dav path
    405 -> throwIO (NoodleOSError FileExists "a file with that name already exists")
    _   -> throwIO (NoodleOSError WriteError [i|WebDAV MKCOL answered #{status}|])


-- | A file as is. (A folder is zipped by NoodleOS.Storage.zipFolder: see the backend.)
download :: MonadStorage m => Target WebDAV -> AbsPath -> m (ConduitT () ByteString (ResourceT IO) ())
download dav path = do
  file <- get dav path
  case file.content of
    Regular -> readStream dav file Nothing Nothing
    Dir     -> throwIO (NoodleOSError InvalidPath "a folder is zipped, not downloaded as is")


-- | How full the server says the folder is (RFC 4331), when it says.
-- | Does the server answer for the folder? One request, nothing cached.
reachable :: MonadStorage m => Target WebDAV -> m Bool
reachable dav = either (const False) isJust <$> tryAny (propfind dav "0" (AbsPath "/"))


usage :: MonadStorage m => Target WebDAV -> m (Maybe DiskUsage)
usage dav = do
  req  <- request dav "PROPFIND" (AbsPath "/")
  resp <- liftIO $ httpLbs req { requestHeaders = [("Depth", "0"), ("Content-Type", "application/xml")] <> requestHeaders req
                               , requestBody = RequestBodyLBS quotaBody } dav.manager
  pure case parseLBS def (responseBody resp) of
    Right doc | statusCode (responseStatus resp) == 207 ->
      let num n = readMaybe . txt_unpack =<< listToMaybe (fromDocument doc $// laxElement n &/ content)
       in case (num "quota-used-bytes", num "quota-available-bytes") of
            (Just used, Just avail) | avail >= 0 -> Just DiskUsage { used = used, total = used + avail }
            (Just used, _)                       -> Just DiskUsage { used = used, total = 0 }
            _                                    -> Nothing
    _ -> Nothing
  where
    quotaBody = "<?xml version=\"1.0\"?><d:propfind xmlns:d=\"DAV:\"><d:prop><d:quota-used-bytes/><d:quota-available-bytes/></d:prop></d:propfind>"


move :: MonadStorage m => Target WebDAV -> AbsPath -> AbsPath -> m ()
move dav from to = do
  req    <- request dav "MOVE" from
  status <- send dav req { requestHeaders = [("Destination", txt_encode (urlOf dav.url to)), ("Overwrite", "F")] <> requestHeaders req }
  forget dav from >> forget dav to
  case status of
    _ | status `elem` [201, 204] -> pure ()
    412 -> throwIO (NoodleOSError FileExists "a file with that name already exists")
    _   -> throwIO (NoodleOSError WriteError [i|WebDAV MOVE answered #{status}|])


------------------------------------------------------------
-- Cache
--
-- A path's entry ("file") and a folder's entries ("dir") are kept for a few
-- seconds, as S3's are, and forgotten when noodleOS changes the path
-- (`forget`); changes made on the server by others show up when they expire.
-- Keys: see NoodleOS.Storage.CacheKey.

-- | A path's entry; Nothing when it isn't there.
stat :: MonadStorage m => Target WebDAV -> AbsPath -> m (Maybe FileInfo)
stat dav path = cached (davKey @"file" dav path) $
  (>>= listToMaybe) <$> propfind dav "0" path


-- | A folder's entries, not the folder itself; Nothing when it isn't there.
children :: MonadStorage m => Target WebDAV -> AbsPath -> m (Maybe [FileInfo])
children dav dir = cached (davKey @"dir" dav dir) $
  fmap (filter (\e -> e.path /= normalize dir)) <$> propfind dav "1" dir


cached :: MonadStorage m => Typeable a => CacheKey a -> m (Maybe a) -> m (Maybe a)
cached key fetch = cacheLookup key >>= \case
  Just hit -> pure (Just hit)
  Nothing  -> do
    answer <- fetch
    for_ answer (cacheInsert key [] (Just (time_fromSeconds 10)))
    pure answer


-- | Forget what's kept about a path and its folder, after changing it.
forget :: MonadStorage m => Target WebDAV -> AbsPath -> m ()
forget dav path =
  for_ [path, AbsPath (takeDirectory (coerce (normalize path)))] \p -> do
    cacheDelete (SomeCacheKey (davKey @"file" dav p))
    cacheDelete (SomeCacheKey (davKey @"dir"  dav p))


davKey :: forall s a. CacheKind s a => Target WebDAV -> AbsPath -> CacheKey a
davKey dav path = storageKey @s "dav" [targetIdBuilder dav.targetId] (Builder.string8 (coerce (normalize path)))


------------------------------------------------------------
-- HTTP

-- | Entries at a path (depth "0": the path itself; "1": and its children).
-- Nothing when the path isn't there.
propfind :: MonadStorage m => Target WebDAV -> ByteString -> AbsPath -> m (Maybe [FileInfo])
propfind dav depth path = do
  req  <- request dav "PROPFIND" path
  resp <- liftIO $ httpLbs req { requestHeaders = [("Depth", depth), ("Content-Type", "application/xml")] <> requestHeaders req
                               , requestBody = RequestBodyLBS propBody } dav.manager
  case statusCode (responseStatus resp) of
    207 -> case parseMultistatus dav.url (responseBody resp) of
      Right entries -> pure (Just entries)
      Left err      -> throwIO (NoodleOSError TargetError ("WebDAV: unreadable answer: " <> err))
    404 -> pure Nothing
    s   -> refused s
  where
    propBody = "<?xml version=\"1.0\"?><d:propfind xmlns:d=\"DAV:\"><d:prop>\
               \<d:resourcetype/><d:getcontentlength/><d:getlastmodified/></d:prop></d:propfind>"


-- | A folder's validator (NoodleOS.Storage.Changes): its ETag, on a server
-- where a folder's ETag moves whenever anything under it does. Nextcloud and
-- ownCloud promise that, and are known by having their own `fileid`; on any
-- other server a folder's ETag says nothing of what's deeper, so there's no
-- validator and the folder is listed. One request, nothing cached.
validator :: MonadStorage m => Target WebDAV -> AbsPath -> m (Maybe Text)
validator dav path = do
  req  <- request dav "PROPFIND" path
  resp <- liftIO $ httpLbs req { requestHeaders = [("Depth", "0"), ("Content-Type", "application/xml")] <> requestHeaders req
                               , requestBody = RequestBodyLBS body } dav.manager
  pure case statusCode (responseStatus resp) of
    207 -> parseValidator (responseBody resp)
    _   -> Nothing
  where
    body = "<?xml version=\"1.0\"?><d:propfind xmlns:d=\"DAV:\" xmlns:oc=\"http://owncloud.org/ns\"><d:prop>\
           \<d:getetag/><oc:fileid/></d:prop></d:propfind>"


-- | The ETag in an answer that also has a `fileid` (a property the server
-- doesn't have comes back empty, under a 404).
parseValidator :: LByteString -> Maybe Text
parseValidator body = do
  doc <- either (const Nothing) Just (parseLBS def body)
  let text n = listToMaybe (filter (not . txt_null) (fromDocument doc $// laxElement n &/ content))
  _ <- text "fileid"
  text "getetag"


-- | A PROPFIND answer (a multistatus), as files; hrefs under the target's URL.
parseMultistatus :: Text -> LByteString -> Either String [FileInfo]
parseMultistatus base body = case parseLBS def body of
  Right doc -> Right (mapMaybe (entry base) (fromDocument doc $// laxElement "response"))
  Left err  -> Left (show err)


-- | One <response> of a multistatus, as a file.
entry :: Text -> Cursor -> Maybe FileInfo
entry base c = do
  href <- listToMaybe (c $/ laxElement "href" &/ content)
  let path    = pathOf base href
      isDir   = not (null (c $// laxElement "resourcetype" &/ laxElement "collection"))
      text n  = listToMaybe (c $// laxElement n &/ content)
      mtime   = text "getlastmodified" >>= time_parse "%a, %d %b %Y %H:%M:%S GMT" . txt_unpack
  pure File
    { path     = path
    , atime    = Nothing
    , mtime    = mtime
    , size     = if isDir then Nothing else text "getcontentlength" >>= readMaybe . txt_unpack
    , mimetype = if isDir then "" else defaultMimeLookup (txt_pack (coerce path))
    , isLink   = NotLink
    , content  = if isDir then Dir else Regular
    }


request :: MonadStorage m => Target WebDAV -> ByteString -> AbsPath -> m Request
request dav verb path = do
  req <- liftIO (parseRequest (txt_unpack (urlOf dav.url path)))
  pure $ maybe id (uncurry applyBasicAuth) dav.credentials req { method = verb }


-- | Send, and answer with the status. A refused login is an error whatever
-- was asked, with a message that says so.
send :: MonadStorage m => Target WebDAV -> Request -> m Int
send dav req = do
  status <- liftIO (statusCode . responseStatus <$> httpLbs req dav.manager)
  when (status `elem` [401, 403]) (refused status)
  pure status


refused :: MonadStorage m => Int -> m a
refused = \case
  401 -> throwIO (NoodleOSError TargetError "The WebDAV server refused the login: check the username and password")
  403 -> throwIO (NoodleOSError TargetError "The WebDAV server doesn't allow that")
  s   -> throwIO (NoodleOSError TargetError [i|The WebDAV server answered #{s}|])


------------------------------------------------------------
-- Paths

-- | "/a b/c" under the target's folder, percent-encoded segment by segment.
urlOf :: Text -> AbsPath -> Text
urlOf base (AbsPath p) =
  base <> case filter (not . txt_null) (txt_splitOn "/" (txt_pack p)) of
    []   -> "/"
    segs -> txt_concat [ "/" <> txt_decode (urlEncode False (txt_encode s)) | s <- segs ]


-- | An href back to a noodleOS path: drop the scheme and host if it has them,
-- then the target's folder, and decode.
pathOf :: Text -> Text -> AbsPath
pathOf baseUrl href = normalize (AbsPath (txt_unpack (fromMaybe decoded (txt_stripPrefix base decoded))))
  where
    decode  = txt_decode . urlDecode False . txt_encode
    decoded = decode (serverPath href)
    base    = decode (serverPath baseUrl)
    -- "https://host:8080/dav/x" -> "/dav/x"; "/dav/x" stays.
    serverPath t = case txt_breakOn "://" t of
      (_, rest) | not (txt_null rest) -> let afterHost = txt_dropWhile (/= '/') (txt_drop 3 rest)
                                         in if txt_null afterHost then "/" else afterHost
      _                               -> t


-- | "/a/b/" and "a/b" are "/a/b"; the root is "/".
normalize :: AbsPath -> AbsPath
normalize (AbsPath p) = AbsPath ("/" <> txt_unpack (txt_intercalate "/" (filter (not . txt_null) (txt_splitOn "/" (txt_pack p)))))
