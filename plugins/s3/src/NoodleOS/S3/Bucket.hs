-- | An S3 bucket, as much of it as a file manager needs. S3 has no folders:
-- a key's "/" are taken as folder separators, so "/a/b.txt" here is the key
-- "a/b.txt", and "/a" is a folder for as long as some key starts with "a/".
--
-- Works against anything that speaks S3 (AWS, R2, MinIO, SeaweedFS): with
-- AWS_ENDPOINT_URL set, that's where requests go, the bucket in the path.
-- Errors are the plugin's (NoodleOS.Sidecar.Plugin.PluginError).
module NoodleOS.S3.Bucket
  ( Bucket(..)
  , Entry(..)
  , discoverEnv
  , at
  , reach
  , stat
  , list
  , readBytes
  , write
  , move
  , remove
  , used
  ) where

import Amazonka (ResponseBody(..), toBody)
import Amazonka qualified as AWS
import Amazonka.S3 (BucketName(..), ObjectKey(..))
import Amazonka.S3 qualified as S3
import Amazonka.S3.Lens qualified as S3
import Conduit (liftIO, mapM_C, runConduit, (.|))
import Control.Exception (SomeException, catch, onException, throwIO)
import Control.Monad (void, when)
import Control.Monad.Trans.Resource (ResourceT)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time.Clock (UTCTime)
import Network.HTTP.Types.Status (statusCode)
import Network.Mime (defaultMimeLookup)
import Network.URI qualified as URI
import Network.URI.Encode qualified as URI.Encode
import NoodleOS.S3.Optics (set, view)
import NoodleOS.Sidecar.Plugin (PluginError(..), failWith)
import System.Environment (lookupEnv)
import Text.Read (readMaybe)


data Bucket = Bucket
  { env  :: AWS.Env
  , name :: Text
  }


data Entry = Entry
  { path     :: Text
  , folder   :: Bool
  , size     :: Maybe Integer
  , modified :: Maybe UTCTime
  , mime     :: Text
  } deriving (Show, Eq)


-- | Credentials the standard way (AWS_ACCESS_KEY_ID and the rest, or the AWS
-- config files); requests go to AWS_ENDPOINT_URL if that's set.
discoverEnv :: IO AWS.Env
discoverEnv = do
  endpoint <- (>>= URI.parseURI) <$> lookupEnv "AWS_ENDPOINT_URL"
  at endpoint <$> AWS.newEnv AWS.discover


-- | The environment, with S3 at this address if one is given. Its scheme
-- decides https, its port defaults by scheme (uriPort is ":9000", hence the
-- drop), and buckets are addressed by path (host/bucket/key), which
-- self-hosted stores need and the hosted ones accept.
at :: Maybe URI.URI -> AWS.Env -> AWS.Env
at endpoint = AWS.configureService case endpoint >>= \url -> (,) url <$> URI.uriAuthority url of
  Nothing          -> S3.defaultService
  Just (url, auth) ->
    let secure = URI.uriScheme url /= "http:"
        port   = fromMaybe (if secure then 443 else 80) (readMaybe (drop 1 (URI.uriPort auth)))
    in (AWS.setEndpoint secure (BC.pack (URI.uriRegName auth)) port S3.defaultService)
         { AWS.s3AddressingStyle = AWS.S3AddressingStylePath }


------------------------------------------------------------
-- Operations

-- | Is the bucket there, and ours to use? Says why not.
reach :: Bucket -> IO ()
reach b = run (found (S3.newHeadBucket (BucketName b.name)) b)
  >>= maybe (failWith "invalid_path" "There's no bucket by that name") (const (pure ()))


-- | What's at a path; Nothing if no key is that, or starts with that and "/".
stat :: Bucket -> Text -> IO (Maybe Entry)
stat b path
  | T.null (keyOf path) = pure (Just (folderAt "/"))
  | otherwise = run (found (S3.newHeadObject (BucketName b.name) (ObjectKey (keyOf path))) b) >>= \case
      Just resp -> pure $ Just Entry
        { path, folder = False
        , size     = view S3.headObjectResponse_contentLength resp
        , modified = view S3.headObjectResponse_lastModified resp
        , mime     = fromMaybe "application/octet-stream" (view S3.headObjectResponse_contentType resp)
        }
      Nothing -> do
        resp <- run (call (set S3.listObjectsV2_maxKeys (Just 1) (set S3.listObjectsV2_prefix (Just (prefixOf path)) (S3.newListObjectsV2 (BucketName b.name)))) b)
        pure if maybe False (> 0) (view S3.listObjectsV2Response_keyCount resp) then Just (folderAt path) else Nothing


-- | What's directly in a folder. (S3 answers a thousand keys at a time.)
list :: Bucket -> Text -> IO [Entry]
list b dir = go [] Nothing
  where
    go acc token = do
      resp <- run (call ( set S3.listObjectsV2_continuationToken token
                        . set S3.listObjectsV2_prefix (Just (prefixOf dir))
                        . set S3.listObjectsV2_delimiter (Just '/')
                        $ S3.newListObjectsV2 (BucketName b.name)) b)
      let files = [ Entry { path = "/" <> key, folder = False
                          , size = Just (view S3.object_size o), modified = Just (view S3.object_lastModified o)
                          , mime = TE.decodeUtf8Lenient (defaultMimeLookup key) }
                  | o <- fromMaybe [] (view S3.listObjectsV2Response_contents resp)
                  , let ObjectKey key = view S3.object_key o
                  , key /= prefixOf dir ]   -- a key that is the folder's own name ("a/") isn't in it
          dirs  = [ folderAt ("/" <> T.dropWhileEnd (== '/') p)
                  | c <- fromMaybe [] (view S3.listObjectsV2Response_commonPrefixes resp)
                  , Just p <- [view S3.commonPrefix_prefix c] ]
          page  = files <> dirs
      case view S3.listObjectsV2Response_nextContinuationToken resp of
        Just next -> go (page : acc) (Just next)
        Nothing   -> pure (concat (reverse (page : acc)))


-- | The bytes from an offset, up to a length, handed on as they come.
readBytes :: Bucket -> Text -> Integer -> Maybe Integer -> (ByteString -> IO ()) -> IO ()
readBytes b path offset len sink = run do
  let range = if offset == 0 && len == Nothing then Nothing
              else Just (T.pack ("bytes=" <> show offset <> "-" <> maybe "" (\l -> show (offset + l - 1)) len))
  resp <- call (set S3.getObject_range range (S3.newGetObject (BucketName b.name) (ObjectKey (keyOf path)))) b
  let ResponseBody body = view S3.getObjectResponse_body resp
  runConduit (body .| mapM_C (liftIO . sink))


-- | A file's contents, from `next` (Nothing at the end): in one request if
-- it's small, in parts if not. A parted upload that fails is called off, so
-- nothing of it is left (or paid for).
write :: Bucket -> Text -> IO (Maybe ByteString) -> IO ()
write b path next = do
  (first, ended) <- part
  if ended
    then void (run (call (set S3.putObject_contentType (Just mime) (S3.newPutObject bucket key (toBody first))) b))
    else do
      started <- run (call (set S3.createMultipartUpload_contentType (Just mime) (S3.newCreateMultipartUpload bucket key)) b)
      let upload = view S3.createMultipartUploadResponse_uploadId started
          callOff = void (run (call (S3.newAbortMultipartUpload bucket key upload) b)) `catch` \(_ :: SomeException) -> pure ()
          send n bytes = do
            resp <- run (call (S3.newUploadPart bucket key n upload (toBody bytes)) b)
            tag  <- maybe (failWith "internal" "S3 answered an uploaded part without an ETag") pure (view S3.uploadPartResponse_eTag resp)
            pure (set S3.completedPart_eTag tag (S3.newCompletedPart n tag))
          rest n = do
            (bytes, last') <- part
            done <- if BS.null bytes then pure [] else (: []) <$> send n bytes
            if last' then pure done else (done <>) <$> rest (n + 1)
      flip onException callOff do
        parts <- (:) <$> send 1 first <*> rest 2
        void $ run $ call ( set S3.completeMultipartUpload_multipartUpload
                              (Just (set S3.completedMultipartUpload_parts (NonEmpty.nonEmpty parts) S3.newCompletedMultipartUpload))
                              (S3.newCompleteMultipartUpload bucket key upload)) b
  where
    bucket = BucketName b.name
    key    = ObjectKey (keyOf path)
    mime   = TE.decodeUtf8Lenient (defaultMimeLookup (keyOf path))
    -- The next part: at least `partSize` bytes, unless the file ends first (then True).
    part = gather [] 0
    gather acc n
      | n >= partSize = pure (BS.concat (reverse acc), False)
      | otherwise     = next >>= \case
          Nothing    -> pure (BS.concat (reverse acc), True)
          Just bytes -> gather (bytes : acc) (n + BS.length bytes)
    partSize = 5 * 1024 * 1024 :: Int   -- the smallest part S3 takes (but the last)


-- | Move a key: S3 copies it on its side, then the old one is deleted.
move :: Bucket -> Text -> Text -> IO ()
move b from to = do
  let source = b.name <> "/" <> T.intercalate "/" (map (T.pack . URI.Encode.encode . T.unpack) (T.splitOn "/" (keyOf from)))
  resp <- run (call (S3.newCopyObject (BucketName b.name) source (ObjectKey (keyOf to))) b)
  when (not (isJust (view S3.copyObjectResponse_copyObjectResult resp))) (failWith "internal" "S3 didn't copy the file")
  remove b from


remove :: Bucket -> Text -> IO ()
remove b path = void (run (call (S3.newDeleteObject (BucketName b.name) (ObjectKey (keyOf path))) b))


-- | The bytes in the bucket: every key's size (S3 has no other way to say).
used :: Bucket -> IO Integer
used b = go 0 Nothing
  where
    go acc token = do
      resp <- run (call (set S3.listObjectsV2_continuationToken token (S3.newListObjectsV2 (BucketName b.name))) b)
      let total = acc + sum (map (view S3.object_size) (fromMaybe [] (view S3.listObjectsV2Response_contents resp)))
      maybe (pure total) (go total . Just) (view S3.listObjectsV2Response_nextContinuationToken resp)


------------------------------------------------------------
-- Requests

run :: ResourceT IO a -> IO a
run = AWS.runResourceT


-- | A request; S3 refusing is said in words, not as a dump of its answer.
call :: AWS.AWSRequest a => a -> Bucket -> ResourceT IO (AWS.AWSResponse a)
call req b = found req b >>= maybe (liftIO (failWith "not_found" "no such file")) pure


-- | A request whose answer may be that there's no such thing: Nothing then.
found :: AWS.AWSRequest a => a -> Bucket -> ResourceT IO (Maybe (AWS.AWSResponse a))
found req b = AWS.sendEither b.env req >>= \case
  Right resp -> pure (Just resp)
  Left (AWS.ServiceError e)
    | Just refusal <- lookup (codeOf e) refusals             -> liftIO (throwIO refusal)
    | statusCode (view AWS.serviceError_status e) == 404    -> pure Nothing
    | otherwise -> liftIO (failWith "internal" ("S3 refused: " <> codeOf e))
  Left (AWS.TransportError e) -> liftIO (failWith "unavailable" ("S3 can't be reached: " <> T.take 300 (T.pack (show e))))
  Left (AWS.SerializeError e) -> liftIO (failWith "internal" ("S3 answered with something unreadable: " <> T.take 300 (T.pack (show e))))
  where
    codeOf e = let AWS.ErrorCode code = view AWS.serviceError_code e in code
    refusals =
      [ ("NoSuchBucket",          PluginError "invalid_path" "There's no bucket by that name")
      , ("AccessDenied",          PluginError "denied" "S3 refused access: check the credentials and the bucket's permissions")
      , ("InvalidAccessKeyId",    PluginError "denied" "S3 doesn't know that access key")
      , ("SignatureDoesNotMatch", PluginError "denied" "S3 refused the secret key")
      ]


------------------------------------------------------------
-- Paths

-- | "/a/b" is the key "a/b".
keyOf :: Text -> Text
keyOf = T.dropWhile (== '/')

-- | What the keys in a folder start with: "/a/b" is "a/b/", the top is "".
prefixOf :: Text -> Text
prefixOf path = case T.dropWhileEnd (== '/') (keyOf path) of
  "" -> ""
  p  -> p <> "/"

folderAt :: Text -> Entry
folderAt path = Entry { path, folder = True, size = Nothing, modified = Nothing, mime = "inode/directory" }
