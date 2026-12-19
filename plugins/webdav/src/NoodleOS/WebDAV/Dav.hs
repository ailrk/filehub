-- | WebDAV, as much of it as a file manager needs: PROPFIND to look, GET and
-- PUT for contents, MKCOL, MOVE and DELETE. Works against anything that
-- speaks it: Nextcloud and ownCloud, a NAS, Apache's mod_dav, rclone serve.
--
-- Paths are as noodleOS has them: "/a b/c" from the folder the target's URL
-- names. Errors are the plugin's (NoodleOS.Sidecar.Plugin.PluginError).
module NoodleOS.WebDAV.Dav
  ( Dav(..)
  , Entry(..)
  , stat
  , children
  , readBytes
  , put
  , move
  , remove
  , makeFolder
  , quota
  , urlOf
  , pathOf
  , normalize
  , parseMultistatus
  ) where

import Control.Monad (when)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as LBS
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time.Clock (UTCTime)
import Data.Time.Format (defaultTimeLocale, parseTimeM)
import Network.HTTP.Client
import Network.HTTP.Types (hRange, statusCode, urlDecode, urlEncode)
import NoodleOS.Sidecar.Plugin (failWith)
import Text.Read (readMaybe)
import Text.XML (def, parseLBS)
import Text.XML.Cursor (Cursor, content, fromDocument, laxElement, ($/), ($//), (&/))


-- | A folder on a server.
data Dav = Dav
  { url         :: Text                              -- ^ the folder's, no slash at its end
  , credentials :: Maybe (ByteString, ByteString)    -- ^ user and password, for basic auth
  , manager     :: Manager
  }


data Entry = Entry
  { path     :: Text
  , folder   :: Bool
  , size     :: Maybe Integer
  , modified :: Maybe UTCTime
    -- | A folder's validator: its ETag, on a server where a folder's ETag
    -- moves whenever anything under it does. Nextcloud and ownCloud promise
    -- that, and are known by having their own `fileid`; on any other server a
    -- folder's ETag says nothing of what's deeper, and there's none.
  , validator :: Maybe Text
  } deriving (Show, Eq)


-- | A path's entry; Nothing when it isn't there.
stat :: Dav -> Text -> IO (Maybe Entry)
stat dav path = (>>= listToMaybe) <$> propfind dav "0" path


-- | A folder's own entry and those in it; Nothing when it isn't there.
children :: Dav -> Text -> IO (Maybe (Entry, [Entry]))
children dav dir = propfind dav "1" dir >>= \case
  Nothing -> pure Nothing
  Just es -> case filter (\e -> e.path == normalize dir) es of
    (self : _) -> pure (Just (self, filter (\e -> e.path /= normalize dir) es))
    []         -> failWith "internal" "WebDAV: the server listed a folder without the folder itself"


-- | The bytes from an offset, up to a length (an HTTP Range), handed on as they come.
readBytes :: Dav -> Text -> Integer -> Maybe Integer -> (ByteString -> IO ()) -> IO ()
readBytes dav path offset len sink = do
  req <- request dav "GET" path
  let range = [ (hRange, BC.pack ("bytes=" <> show offset <> "-" <> maybe "" (\l -> show (offset + l - 1)) len)) | offset > 0 || len /= Nothing ]
  withResponse req { requestHeaders = range <> requestHeaders req } dav.manager \resp ->
    case statusCode (responseStatus resp) of
      s | s `elem` [200, 206] ->
        let loop = brRead (responseBody resp) >>= \bytes -> if BS.null bytes then pure () else sink bytes >> loop
        in loop
      s | s `elem` [401, 403] -> refused s
      _ -> failWith "not_found" "no such file"


-- | PUT, streamed from `next` (Nothing at the end): with its length when
-- that's known, chunked when not.
put :: Dav -> Text -> Maybe Integer -> IO (Maybe ByteString) -> IO ()
put dav path size next = do
  req <- request dav "PUT" path
  let popper = fromMaybe "" <$> next
      body   = maybe (RequestBodyStreamChunked ($ popper)) (\n -> RequestBodyStream (fromIntegral n) ($ popper)) size
  status <- send dav req { requestBody = body }
  when (status `notElem` [200, 201, 204]) (failWith "internal" ("WebDAV PUT answered " <> T.pack (show status)))


-- | Move, never over something that's there.
move :: Dav -> Text -> Text -> IO ()
move dav from to = do
  req    <- request dav "MOVE" from
  status <- send dav req { requestHeaders = [("Destination", TE.encodeUtf8 (urlOf dav.url to)), ("Overwrite", "F")] <> requestHeaders req }
  case status of
    _ | status `elem` [201, 204] -> pure ()
    404 -> failWith "not_found" "no such file"
    412 -> failWith "exists" "a file with that name already exists"
    _   -> failWith "internal" ("WebDAV MOVE answered " <> T.pack (show status))


remove :: Dav -> Text -> IO ()
remove dav path = do
  status <- send dav =<< request dav "DELETE" path
  when (status `notElem` [200, 204, 404]) (failWith "internal" ("WebDAV DELETE answered " <> T.pack (show status)))


makeFolder :: Dav -> Text -> IO ()
makeFolder dav path = do
  status <- send dav =<< request dav "MKCOL" path
  case status of
    201 -> pure ()
    405 -> failWith "exists" "a file with that name already exists"
    _   -> failWith "internal" ("WebDAV MKCOL answered " <> T.pack (show status))


-- | How full the server says the folder is (RFC 4331), when it says: used, and the whole of it.
quota :: Dav -> IO (Maybe (Integer, Maybe Integer))
quota dav = do
  req  <- request dav "PROPFIND" "/"
  resp <- httpLbs req { requestHeaders = [("Depth", "0"), ("Content-Type", "application/xml")] <> requestHeaders req
                      , requestBody = RequestBodyLBS body } dav.manager
  pure case parseLBS def (responseBody resp) of
    Right doc | statusCode (responseStatus resp) == 207 ->
      let num n = readMaybe . T.unpack =<< listToMaybe (fromDocument doc $// laxElement n &/ content)
       in case (num "quota-used-bytes", num "quota-available-bytes") of
            (Just used, Just avail) | avail >= (0 :: Integer) -> Just (used, Just (used + avail))
            (Just used, _)                                    -> Just (used, Nothing)
            _                                                 -> Nothing
    _ -> Nothing
  where
    body = "<?xml version=\"1.0\"?><d:propfind xmlns:d=\"DAV:\"><d:prop><d:quota-used-bytes/><d:quota-available-bytes/></d:prop></d:propfind>"


------------------------------------------------------------
-- HTTP

-- | Entries at a path (depth "0": the path itself; "1": and what's in it).
-- Nothing when the path isn't there.
propfind :: Dav -> ByteString -> Text -> IO (Maybe [Entry])
propfind dav depth path = do
  req  <- request dav "PROPFIND" path
  resp <- httpLbs req { requestHeaders = [("Depth", depth), ("Content-Type", "application/xml")] <> requestHeaders req
                      , requestBody = RequestBodyLBS body } dav.manager
  case statusCode (responseStatus resp) of
    207 -> either (failWith "internal" . ("WebDAV: unreadable answer: " <>) . T.pack) (pure . Just) (parseMultistatus dav.url (responseBody resp))
    404 -> pure Nothing
    s   -> refused s
  where
    body = "<?xml version=\"1.0\"?><d:propfind xmlns:d=\"DAV:\" xmlns:oc=\"http://owncloud.org/ns\"><d:prop>\
           \<d:resourcetype/><d:getcontentlength/><d:getlastmodified/><d:getetag/><oc:fileid/></d:prop></d:propfind>"


-- | A PROPFIND answer (a multistatus), as entries; hrefs under the target's URL.
parseMultistatus :: Text -> LBS.ByteString -> Either String [Entry]
parseMultistatus base body = case parseLBS def body of
  Right doc -> Right (mapMaybe (entry base) (fromDocument doc $// laxElement "response"))
  Left err  -> Left (show err)


-- | One <response> of a multistatus. (A property the server doesn't have
-- comes back empty, under a 404: so what's empty isn't there.)
entry :: Text -> Cursor -> Maybe Entry
entry base c = do
  href <- listToMaybe (c $/ laxElement "href" &/ content)
  let folder = not (null (c $// laxElement "resourcetype" &/ laxElement "collection"))
      text n = listToMaybe (filter (not . T.null) (c $// laxElement n &/ content))
  pure Entry
    { path      = pathOf base href
    , folder
    , size      = if folder then Nothing else text "getcontentlength" >>= readMaybe . T.unpack
    , modified  = text "getlastmodified" >>= parseTimeM True defaultTimeLocale "%a, %d %b %Y %H:%M:%S GMT" . T.unpack
    , validator = if folder then text "fileid" >> text "getetag" else Nothing
    }


request :: Dav -> ByteString -> Text -> IO Request
request dav verb path = do
  req <- parseRequest (T.unpack (urlOf dav.url path))
  pure (maybe id (uncurry applyBasicAuth) dav.credentials req { method = verb })


-- | Send, and answer with the status. A refused login is an error whatever
-- was asked, with a message that says so.
send :: Dav -> Request -> IO Int
send dav req = do
  status <- statusCode . responseStatus <$> httpLbs req dav.manager
  when (status `elem` [401, 403]) (refused status)
  pure status


refused :: Int -> IO a
refused = \case
  401 -> failWith "denied" "The WebDAV server refused the login: check the username and password"
  403 -> failWith "denied" "The WebDAV server doesn't allow that"
  s   -> failWith "unavailable" ("The WebDAV server answered " <> T.pack (show s))


------------------------------------------------------------
-- Paths

-- | "/a b/c" under the target's folder, percent-encoded segment by segment.
urlOf :: Text -> Text -> Text
urlOf base path =
  base <> case filter (not . T.null) (T.splitOn "/" path) of
    []   -> "/"
    segs -> T.concat [ "/" <> TE.decodeUtf8 (urlEncode False (TE.encodeUtf8 s)) | s <- segs ]


-- | An href back to a noodleOS path: drop the scheme and host if it has them,
-- then the target's folder, and decode.
pathOf :: Text -> Text -> Text
pathOf baseUrl href = normalize (fromMaybe decoded (T.stripPrefix base decoded))
  where
    decode  = TE.decodeUtf8Lenient . urlDecode False . TE.encodeUtf8
    decoded = decode (serverPath href)
    base    = decode (serverPath baseUrl)
    -- "https://host:8080/dav/x" -> "/dav/x"; "/dav/x" stays.
    serverPath t = case T.breakOn "://" t of
      (_, rest) | not (T.null rest) -> let afterHost = T.dropWhile (/= '/') (T.drop 3 rest)
                                       in if T.null afterHost then "/" else afterHost
      _                             -> t


-- | "/a/b/" and "a/b" are "/a/b"; the root is "/".
normalize :: Text -> Text
normalize p = "/" <> T.intercalate "/" (filter (not . T.null) (T.splitOn "/" p))
