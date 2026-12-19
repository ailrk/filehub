{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE NamedFieldPuns #-}
-- |
-- Maintainer  :  jimmy@ailrk.com
-- Copyright   :  (c) 2025-present Jinyang yao
--
-- S3 storage backend.
--
-- === Cache
-- We use a simple cache aside strategy.
-- when reading data, we first try to read from the cache. if it's a miss, we then
-- perform the full read, then cache the result.
-- When updating, we first delete the cache, then write the full update.
module NoodleOS.Storage.S3 where

import NoodleOS.Prelude
import UnliftIO.Exception (tryAny)
import Amazonka (runResourceT, toBody, ResponseBody (..), RequestBody)
import Amazonka.Data qualified as Amazonka
import Amazonka.S3 (Object(..), CommonPrefix, CompletedMultipartUpload (CompletedMultipartUpload'), BucketName (..), ObjectKey (..))
import Amazonka.S3 qualified as Amazonka
import Amazonka.S3.CopyObject (CopyObjectResponse(..))
import Amazonka.S3.CreateMultipartUpload (CreateMultipartUpload(..), CreateMultipartUploadResponse(..))
import Amazonka.S3.Lens qualified as Amazonka
import Amazonka.S3.PutObject (PutObject(..))
import Amazonka.S3.UploadPart (UploadPartResponse(..))
import Cache.Key (CacheKey, SomeCacheKey (..))
import Data.Functor.Const (Const(..))
import Conduit (ResourceT, MonadTrans (..), sinkLazy)
import Conduit qualified
import Control.Service.Cache (MonadCache(..))
import Control.Service.LockManager qualified as LockManager
import Data.ByteString.Builder (Builder)
import Data.ByteString.Builder qualified as Builder
import Data.ClientPath (AbsPath (..))
import Data.Conduit ( ConduitT, (.|), await, runConduit, yield )
import Data.File (File (..), FileType (..), FileInfo, FileWithContent, FileContent (..), defaultFileWithContent, IsLink (..))
import Data.List (sort)
import Data.List.NonEmpty qualified as NonEmpty
import NoodleOS.Error (Error'(InvalidPath, CopyError, S3Error, FileExists), NoodleOSError(NoodleOSError))
import NoodleOS.Storage (MonadStorage, invalidFileName)
import NoodleOS.Storage.CacheKey (CacheKind, storageKey)
import Network.HTTP.Types.Status (statusCode)
import Network.URI.Encode qualified as URI.Encode
import Amazonka qualified as AWS
import Amazonka.SQS qualified as SQS
import Amazonka.SQS.Lens qualified as SQS
import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson
import NoodleOS.Storage.Changes (Change(..))
import Control.Monad (forever)
import UnliftIO.Exception (catchAny, displayException)
import Log (logAttention_)
import Network.Mime (defaultMimeLookup)
import Prelude hiding (read, readFile, writeFile)
import System.FilePath (takeDirectory, (</>))
import NoodleOS.Target.S3 (Target(..), S3)
import NoodleOS.Target.Types (TargetId)
import NoodleOS.Target.Types qualified as Target


-- Inline lens primitives so we can access amazonka fields without the lens package.
-- amazonka uses NoFieldSelectors internally, which suppresses HasField instances
-- in GHC 9.4+, so only the lens accessors in Amazonka.S3.Lens work.
infixl 8 ^.
(^.) :: s -> ((a -> Const a a) -> s -> Const a s) -> a
s ^. l = getConst (l Const s)

infixr 4 .~
(.~) :: ((a -> Identity b) -> s -> Identity t) -> b -> s -> t
l .~ b = \s -> runIdentity (l (\_ -> Identity b) s)

infixr 4 ?~
(?~) :: ((a -> Identity (Maybe b)) -> s -> Identity t) -> b -> s -> t
l ?~ b = l .~ Just b


-- | Strip the leading '/' from an AbsPath to get a bare S3 object key.
toS3Key :: AbsPath -> Text
toS3Key (AbsPath p) = txt_pack (dropWhile (== '/') p)

-- | Convert an AbsPath to an S3 prefix string: no leading '/', trailing '/'.
-- Root (AbsPath "/") → "" (list whole bucket).
toS3Prefix :: AbsPath -> Text
toS3Prefix (AbsPath p) =
  let bare = dropWhile (== '/') p
   in txt_pack $ case bare of
        "" -> ""
        s  | last s == '/' -> s
           | otherwise     -> s ++ "/"


-- | Keyed by the target too: the same key is another object in another bucket.
createCacheKey :: forall s a . CacheKind s a => TargetId -> Builder -> CacheKey a
createCacheKey targetId = storageKey @s "s3" [Target.targetIdBuilder targetId]


get :: MonadStorage m => Target S3 -> AbsPath -> m FileInfo
get (s3@S3Backend { targetId }) path = do
  mCached <- cacheLookup cacheKey
  case mCached of
    Just cached -> pure cached
    Nothing -> do
      let bucket  = BucketName s3.bucket
          key     = ObjectKey (toS3Key path)
          request = Amazonka.newHeadObject bucket key
      mResp <- (Just <$> send s3.env request) `catch` \(e :: AWS.Error) ->
        if isNotFound e then pure Nothing else throwIO e
      case mResp of
        -- No object: a folder, if keys start with it (folders are prefixes).
        Nothing -> isDirectory s3 path >>= \case
          True  -> pure File { path = path, atime = Nothing, mtime = Nothing, size = Nothing
                             , mimetype = "", isLink = NotLink, content = Dir }
          False -> throwIO (NoodleOSError InvalidPath "no such file")
        Just resp -> object resp
  where
    object resp =
      if (resp ^. Amazonka.headObjectResponse_httpStatus) == 200
         then do
          let mtime       = resp ^. Amazonka.headObjectResponse_lastModified
              size        = resp ^. Amazonka.headObjectResponse_contentLength
              contentType = resp ^. Amazonka.headObjectResponse_contentType
              file = File
                { path     = path
                , atime    = Nothing
                , mtime    = mtime
                , size     = size
                , mimetype = maybe "application/octet-stream" txt_encode contentType
                , isLink   = NotLink
                , content  = Regular
                }
          cacheInsert cacheKey cacheDeps cacheTTL file
          pure file
        else do
          throwIO (NoodleOSError InvalidPath "invalid path")
    cacheKey  =  createCacheKey @"file" @FileInfo targetId (coerce Builder.string8 path)
    cacheDeps = [ SomeCacheKey (createCacheKey @"file" @FileInfo targetId "") ]
    cacheTTL  = Just (time_fromSeconds 10)


-- | Because S3 doesn't have real directory, we need to list all keys in the
-- bucket and check if the file path is prefix of any key.
isDirectory :: MonadStorage m => Target S3 -> AbsPath -> m Bool
isDirectory s3@S3Backend { targetId } filePath = do
  mCached <- cacheLookup cacheKey
  case mCached of
    Just (File { content = Dir }) -> pure True
    Just _                        -> pure False
    Nothing -> do
      let bucket  = BucketName s3.bucket
          request = (Amazonka.listObjectsV2_prefix ?~ toS3Prefix filePath)
                  . (Amazonka.listObjectsV2_maxKeys ?~ 1)
                  $ Amazonka.newListObjectsV2 bucket
      resp <- send s3.env request
      let result = maybe False (> 0) (resp ^. Amazonka.listObjectsV2Response_keyCount)
      pure result
  where
    cacheKey = createCacheKey @"file" @FileInfo targetId (coerce Builder.string8 filePath)




readStream :: MonadStorage m => Target S3
           -> FileInfo
           -> Maybe Integer -- ^ Offest
           -> Maybe Integer -- ^ Max Bytes
           -> m (ConduitT () ByteString (ResourceT IO) ())
readStream s3 file mOff mMax = do
  let bucket  = BucketName s3.bucket
      key     = ObjectKey (toS3Key file.path)
      range   = case (mOff, mMax) of
                  (Just off, Just len) -> Just $ mconcat [ "bytes="
                                                         , bs_packChars (show off)
                                                         , "-"
                                                         , bs_packChars (show (off + len - 1))
                                                         ]
                  (Just off, Nothing)  -> Just $ mconcat [ "bytes="
                                                         , bs_packChars (show off)
                                                         , "-"
                                                         ]
                  (Nothing, Just len)  -> Just $ mconcat [ "bytes=0-"
                                                         , bs_packChars (show (len - 1)) -- be careful with off by 1
                                                         ]
                  (Nothing, Nothing)   -> Nothing
      request = (Amazonka.getObject_range .~ (txt_decode <$> range)) $ Amazonka.newGetObject bucket key
  pure $ do
    resp <- lift $ send s3.env request
    let (ResponseBody conduit) = resp ^. Amazonka.getObjectResponse_body
    conduit


new :: MonadStorage m => Target S3 -> AbsPath -> m FileInfo
new s3@S3Backend { targetId } path = do
  write s3 $ defaultFileWithContent
    { path     = path
    , mimetype = "text/plain"
    , content  = FileContentRaw ""
    }

  cacheDelete (SomeCacheKey (createCacheKey @"dir" @[FileInfo] targetId (Builder.string8 (coerce takeDirectory path))))

  file <- get s3 path
  pure file


write :: MonadStorage m => Target S3 -> FileWithContent -> m ()
write s3@S3Backend { targetId } File { content, mimetype, size = mSize, path } =
  LockManager.withLock (LockManager.mkLockKey path) do
    case content of
      FileContentRaw bytes -> do
        writePutObject path (toBody bytes)
        invalidatePath path
      FileContentConduit conduit -> do
        case mSize of
          Nothing -> writeMultipart conduit
          Just size
            | size < threshold  ->  do
                lazyBytes <- liftIO . runResourceT . runConduit $ conduit .| sinkLazy
                writePutObject path (toBody lazyBytes)
            | otherwise -> writeMultipart conduit
        invalidatePath path
        where
          threshold = 5 * 1024 * 1024 -- use putObject if it's smaller than single part.
      FileContentDir _ -> pure ()
      FileContentNull -> pure ()
  where
    invalidatePath :: MonadStorage m => AbsPath -> m ()
    invalidatePath p = do
      cacheDelete (SomeCacheKey (createCacheKey @"file"        @FileInfo   targetId (coerce Builder.string8 p)))
      cacheDelete (SomeCacheKey (createCacheKey @"dir"         @[FileInfo] targetId (Builder.string8 (coerce takeDirectory p))))
      cacheDelete (SomeCacheKey (createCacheKey @"bucket-size" @Integer    targetId ""))

    writePutObject :: MonadStorage m => AbsPath -> RequestBody -> m ()
    writePutObject filePath body =
      let bucket  = BucketName s3.bucket
          key     = ObjectKey (toS3Key filePath)
          request = (Amazonka.putObject_contentType ?~ txt_decode mimetype)
                      (Amazonka.newPutObject bucket key body) :: PutObject
       in void $ send s3.env request

    writeMultipart :: MonadStorage m => ConduitT () ByteString (ResourceT IO) () -> m ()
    writeMultipart conduit = do
      let bucket   = BucketName s3.bucket
          key      = ObjectKey (toS3Key path)
          partSize = 5 * 1024 * 1024
          request  = (Amazonka.createMultipartUpload_contentType ?~ txt_decode mimetype)
                       (Amazonka.newCreateMultipartUpload bucket key) :: CreateMultipartUpload
      createMultipartUploadResp <- send s3.env request
      let uploadId = createMultipartUploadResp.uploadId
      let abort = void (send s3.env (Amazonka.newAbortMultipartUpload bucket key uploadId))
                    `catch` (\(_ :: SomeException) -> pure ())
      onException
        (do
          let mkCompletedPart = \loop -> do
                mRes <- await
                case mRes of
                 Just (partNum, chunkBuilder) -> do
                   let chunk = chunkBuilderToByteString chunkBuilder
                   uploadPartResp <- send s3.env (Amazonka.newUploadPart bucket key partNum uploadId (toBody chunk))
                   etag <- case uploadPartResp.eTag of
                                Just x  -> pure x
                                Nothing -> throwIO (NoodleOSError S3Error "S3 returned no ETag for an uploaded part")
                   let completedPart = Amazonka.newCompletedPart partNum etag
                   yield completedPart
                   loop
                 Nothing -> pure ()
          completedParts <- liftIO . runResourceT . runConduit
            $ conduit
            .| chunking partSize
            .| fix mkCompletedPart
            .| Conduit.sinkList
          parts <- case NonEmpty.nonEmpty completedParts of
            Just ps -> pure ps
            Nothing -> throwIO (NoodleOSError S3Error "multipart upload with no data")
          void $ send s3.env
                ((Amazonka.completeMultipartUpload_multipartUpload ?~
                    CompletedMultipartUpload' (Just parts))
                  (Amazonka.newCompleteMultipartUpload bucket key uploadId)))
        abort


data ChunkBuilder
  = ChunkBuilder Builder Int
  | ChunkBuilded ByteString


chunkBuilderToByteString :: ChunkBuilder -> ByteString
chunkBuilderToByteString = \case
  ChunkBuilder builder _ -> lBS_toStrict . Builder.toLazyByteString $ builder
  ChunkBuilded bytes     -> bytes


chunkBuilderSize :: ChunkBuilder -> Int
chunkBuilderSize = \case
  ChunkBuilder _ size -> size
  ChunkBuilded bytes  -> bs_length bytes


-- | It's slow if any one parameter is ChunkBuiled.
instance Semigroup ChunkBuilder where
  ChunkBuilder b1 s1 <> ChunkBuilder b2 s2 = ChunkBuilder (b1 <> b2) (s1 + s2)
  ChunkBuilded b1 <> c2 = ChunkBuilder (Builder.byteString b1) (bs_length b1) <> c2
  c1 <> ChunkBuilded b2 = c1 <> ChunkBuilder (Builder.byteString b2) (bs_length b2)


-- Chunk a ByteString Conduit into exact n-byte pieces and track chunk count
chunking :: MonadIO m => Int -> ConduitT ByteString (Int, ChunkBuilder) m ()
chunking chunkSize = flip fix (1, ChunkBuilder (Builder.byteString bs_empty) 0)
  \rec (idx, acc) -> do
    mBytes <- await
    case mBytes of
      Nothing ->
        case acc of
          ChunkBuilder _ size
            | size /= 0 -> yield (idx, acc) -- done
            | otherwise       -> pure ()
          ChunkBuilded _ -> pure ()
      Just bytes -> do
        let combined  = acc <> ChunkBuilder (Builder.byteString bytes) (bs_length bytes)
        let cbSize    = chunkBuilderSize combined
        if cbSize >= chunkSize
          then do
            let combinedBytes = chunkBuilderToByteString combined
            let (chunk, rest) = bs_splitAt chunkSize combinedBytes
            yield (idx, ChunkBuilded chunk)
            rec (idx + 1, ChunkBuilder (Builder.byteString rest) (cbSize - chunkSize))
          else
            rec (idx, combined)


mv :: MonadStorage m => Target S3 -> [(AbsPath, AbsPath)] -> m ()
mv _ [] = throwIO (NoodleOSError CopyError "Nothing to copy")
mv s3@S3Backend { targetId } cpPairs = do
  let pairs = sort cpPairs
  forConcurrently_  pairs \(src, dst) -> do
    let locks = if src == dst -- Dedup
                   then [LockManager.mkLockKey src]
                   else (fmap LockManager.mkLockKey [src, dst])
    LockManager.withLocks locks do
      let bucket  = BucketName s3.bucket
          destKey = ObjectKey (toS3Key dst)
          request = Amazonka.newCopyObject bucket (copySourceOf s3 src) destKey
      resp <- send s3.env request
      case resp.copyObjectResult of
        Just _ -> do
          cacheDelete (SomeCacheKey (createCacheKey @"dir" @[FileInfo] targetId (Builder.string8 (coerce takeDirectory src))))
          cacheDelete (SomeCacheKey (createCacheKey @"dir" @[FileInfo] targetId (Builder.string8 (coerce takeDirectory dst))))
          delete' s3 src
        Nothing -> do
          logAttention_ (txt_pack $ "[s3cp01] S3 copy failed for " <> coerce src)
          throwIO (NoodleOSError S3Error "S3 copy failed")


rename :: MonadStorage m => Target S3 -> AbsPath -> String -> m ()
rename s3 oldPath newName = do
  for_ (invalidFileName newName) \why -> throwIO (NoodleOSError InvalidPath why)
  let dir     = coerce takeDirectory oldPath
      newPath = AbsPath (if dir == "." then newName else dir </> newName)
  oldExists <- exists s3 oldPath
  unless oldExists do
    throwIO (NoodleOSError InvalidPath "no such file")
  newExists <- exists s3 newPath
  when newExists do
    throwIO (NoodleOSError FileExists (newName <> " already exists"))
  mv s3 [(oldPath, newPath)]


-- | Whether an object with this key exists.
exists :: MonadStorage m => Target S3 -> AbsPath -> m Bool
exists s3 path = (True <$ get s3 path) `catch` \case
  NoodleOSError InvalidPath _ -> pure False
  e                          -> throwIO e


delete :: MonadStorage m => Target S3 -> AbsPath -> m ()
delete s3 filePath = LockManager.withLock (LockManager.mkLockKey filePath) do
  delete' s3 filePath


delete' :: MonadStorage m => Target S3 -> AbsPath -> m ()
delete' s3@S3Backend { targetId } filePath = do
  let bucket = BucketName s3.bucket
      key    = ObjectKey (toS3Key filePath)
  void $ send s3.env (Amazonka.newDeleteObject bucket key)
  cacheDelete (SomeCacheKey (createCacheKey @"file"        @FileInfo   targetId (coerce Builder.string8 filePath)))
  cacheDelete (SomeCacheKey (createCacheKey @"dir"         @[FileInfo] targetId (Builder.string8 (coerce takeDirectory filePath))))
  cacheDelete (SomeCacheKey (createCacheKey @"bucket-size" @Integer targetId ""))


ls :: MonadStorage m => Target S3 -> AbsPath -> m [FileInfo]
ls s3@S3Backend { targetId } filePath = do
    mCached <- cacheLookup cacheKey
    case mCached of
      Just cached -> do
        pure cached
      Nothing -> do
        -- S3 returns at most 1000 keys per request: follow the continuation
        -- token until the listing is complete.
        let bucket = BucketName s3.bucket
            page acc token = do
              let request = (Amazonka.listObjectsV2_continuationToken .~ token)
                          . (Amazonka.listObjectsV2_prefix    ?~ toS3Prefix filePath)
                          . (Amazonka.listObjectsV2_delimiter ?~ coerce '/')
                          $ Amazonka.newListObjectsV2 bucket
              resp <- send s3.env request
              let files = maybe [] (fmap toFile) (resp ^. Amazonka.listObjectsV2Response_contents)
                  dirs  = maybe [] (fmap toDir)  (resp ^. Amazonka.listObjectsV2Response_commonPrefixes)
                  chunk = files <> dirs
              case resp ^. Amazonka.listObjectsV2Response_nextContinuationToken of
                Just next -> page (chunk : acc) (Just next)
                Nothing   -> pure (concat (reverse (chunk : acc)))
        result <- page [] Nothing
        cacheInsert
          cacheKey
          (fmap (\r -> SomeCacheKey (createCacheKey @"file" @FileInfo targetId (coerce Builder.string8 r.path))) result)
          cacheTTL
          result
        pure result
  where
    cacheKey = createCacheKey @"dir" @[FileInfo] targetId (coerce Builder.string8 filePath)
    cacheTTL = Just (time_fromSeconds 10)


    toDir (commonPrefix :: CommonPrefix) =
      let dirPath = fromMaybe mempty (commonPrefix ^. Amazonka.commonPrefix_prefix)
          -- S3 returns "photos/2024/" — normalize to "/photos/2024" for consistency
          normalized = AbsPath ('/' : reverse (dropWhile (== '/') (reverse (txt_unpack dirPath))))
       in File
         { path     = normalized
         , atime    = Nothing
         , mtime    = Nothing
         , size     = Nothing
         , mimetype = ""
         , isLink   = NotLink
         , content  = Dir
         }

    toFile (object :: Object) =
      let filePath = Amazonka.toText (object ^. Amazonka.object_key)
          -- S3 returns "photos/file.jpg" — normalize to "/photos/file.jpg"
          normalized = AbsPath ('/' : txt_unpack filePath)
       in File
         { path     = normalized
         , atime    = Nothing
         , mtime    = Just (object ^. Amazonka.object_lastModified)
         , size     = Just (object ^. Amazonka.object_size)
         , mimetype = defaultMimeLookup filePath -- content type can be unreliable because it's derived from the extension.
         , isLink   = NotLink
         , content  = Regular
         }




getBucketSize :: MonadStorage m => Target S3 -> m Integer
getBucketSize s3@S3Backend { targetId } = do
  mCached <- cacheLookup cacheKey
  case mCached of
    Just cached -> pure cached
    Nothing -> do
      result <- go 0 Nothing
      cacheInsert cacheKey [] (Just (time_fromSeconds 60)) result
      pure result
  where
    cacheKey = createCacheKey @"bucket-size" @Integer targetId ""
    go acc token = do
      let req = (Amazonka.listObjectsV2_continuationToken .~ token)
                  (Amazonka.newListObjectsV2 (BucketName s3.bucket))
      resp <- send s3.env req
      let sizes = sum $ maybe [] (fmap (^. Amazonka.object_size))
                          (resp ^. Amazonka.listObjectsV2Response_contents)
          nextToken = resp ^. Amazonka.listObjectsV2Response_nextContinuationToken
      case nextToken of
        Just t  -> go (acc + sizes) (Just t)
        Nothing -> pure (acc + sizes)




download :: MonadStorage m => Target S3 -> AbsPath -> m (ConduitT () ByteString (ResourceT IO) ())
download s3 path = do
  file <- get s3 path

  case file.isLink of
    BrokenLink -> throwIO (NoodleOSError InvalidPath "broken link")
    _ -> pure ()

  case file.content of
    Regular    -> readStream s3 file Nothing Nothing
    -- S3 listings are flat: there are no folders to download.
    Dir        -> throwIO (NoodleOSError InvalidPath "S3 has no folders to download")


--
-- | Helpers
--


-- | A 404 from S3 (e.g. HeadObject on a key that doesn't exist).
-- | Amazonka's send, with S3 refusing (no such bucket, wrong keys, no
-- access) said in words instead of a dump of the response. Other errors,
-- a missing key among them (see isNotFound), go on as they are.
-- | Told of what happens in the bucket, for as long as this runs: the
-- bucket's owner has its event notifications (objects created and removed)
-- sent to an SQS queue, straight or through an SNS topic, and this takes
-- them from it. Every folder on the way down to a changed key is dirty: a
-- key makes the folders above it, and its going can unmake them. What was
-- kept of the key is forgotten first.
--
-- The queue is in AWS whatever the bucket's endpoint is, in the region its
-- URL says, and read with the same credentials.
watch :: MonadStorage m => Target S3 -> Text -> (Change -> m ()) -> m ()
watch s3 queue tell = do
  env <- queueEnv
  let ask :: (MonadIO m, AWS.AWSRequest a) => a -> m (AWS.AWSResponse a)
      ask = liftIO . runResourceT . AWS.send env
      receive = SQS.newReceiveMessage queue & SQS.receiveMessage_waitTimeSeconds ?~ 20 & SQS.receiveMessage_maxNumberOfMessages ?~ 10
  forever do
    messages <- fromMaybe [] . (^. SQS.receiveMessageResponse_messages) <$> ask receive
      `catchAny` \e -> do
        logAttention_ [i|[s3evq1] the events queue of the bucket #{named} can't be read (the bucket is walked instead): #{displayException e}|]
        throwIO e
    for_ messages \message -> do
      for_ (maybe [] (eventKeys s3.bucket . txt_encode) (message ^. SQS.message_body)) \key -> do
        let path = "/" <> txt_unpack key
        cacheDelete (SomeCacheKey (createCacheKey @"file"        @FileInfo   s3.targetId (Builder.string8 path)))
        cacheDelete (SomeCacheKey (createCacheKey @"bucket-size" @Integer    s3.targetId ""))
        for_ (foldersAbove path) \dir -> do
          cacheDelete (SomeCacheKey (createCacheKey @"dir" @[FileInfo] s3.targetId (Builder.string8 dir)))
          tell (Dirty (AbsPath dir))
      for_ (message ^. SQS.message_receiptHandle) (ask . SQS.newDeleteMessage queue)
  where
    named = s3.bucket
    -- "https://sqs.<region>.amazonaws.com/<account>/<name>"
    queueEnv = do
      env <- liftIO (AWS.newEnv AWS.discover)
      pure case txt_splitOn "." (snd (txt_breakOn "://" queue)) of
        (_ : region : _) | "sqs" `txt_isInfixOf` queue -> env { AWS.region = AWS.Region' region }
        _                                              -> env
    -- "/a/b/c.txt": "/a/b", "/a", "/"
    foldersAbove path = takeWhile (/= path) (iterate takeDirectory (takeDirectory path)) & \dirs ->
      case span (/= "/") dirs of (above, _) -> above <> ["/"]


-- | The keys an S3 event notification is about, in this bucket. The message
-- is S3's own JSON, or that as the `Message` of an SNS notification; keys
-- come URL-encoded, a space as "+". Anything else (the test event S3 sends
-- when notifications are set up, another bucket's) is about none.
eventKeys :: Text -> ByteString -> [Text]
eventKeys bucket body = fromMaybe [] do
  message <- Aeson.decodeStrict body
  Aeson.parseMaybe keys message <|> (Aeson.parseMaybe wrapped message >>= Aeson.decodeStrict . txt_encode >>= Aeson.parseMaybe keys)
  where
    wrapped = Aeson.withObject "notification" (Aeson..: "Message") :: Aeson.Value -> Aeson.Parser Text
    keys = Aeson.withObject "event" \o -> do
      records <- o Aeson..: "Records"
      fmap catMaybes $ for records $ Aeson.withObject "record" \r -> do
        s3'  <- r Aeson..: "s3"
        name <- s3' Aeson..: "bucket" >>= (Aeson..: "name")
        key  <- s3' Aeson..: "object" >>= (Aeson..: "key")
        pure if name == bucket then Just (txt_pack (URI.Encode.decode (txt_unpack (txt_replace "+" " " key)))) else Nothing


-- | Does the bucket answer? One request, nothing cached.
reachable :: MonadStorage m => Target S3 -> m Bool
reachable s3 = either (const False) (const True) <$> tryAny (send s3.env (Amazonka.newHeadBucket (BucketName s3.bucket)))


send :: (Conduit.MonadResource m, AWS.AWSRequest a) => AWS.Env -> a -> m (AWS.AWSResponse a)
send env req = AWS.sendEither env req >>= \case
  Right resp -> pure resp
  Left (AWS.ServiceError se)
    | AWS.ErrorCode code <- se ^. AWS.serviceError_code, Just why <- refusal code ->
      liftIO (throwIO (NoodleOSError S3Error why))
  Left e -> liftIO (throwIO e)
  where
    refusal = \case
      "NoSuchBucket"          -> Just "There's no bucket by that name"
      "AccessDenied"          -> Just "S3 refused access: check the credentials and the bucket's permissions"
      "InvalidAccessKeyId"    -> Just "S3 doesn't know that access key"
      "SignatureDoesNotMatch" -> Just "S3 refused the secret key"
      _                       -> Nothing


isNotFound :: AWS.Error -> Bool
isNotFound = \case
  AWS.ServiceError se -> statusCode (se ^. AWS.serviceError_status) == 404
  _                        -> False


-- | The CopySource of a CopyObject request: "bucket/key", the key URL-encoded
-- (its slashes kept).
copySourceOf :: Target S3 -> AbsPath -> Text
copySourceOf s3 path =
  let key = dropWhile (== '/') (coerce path)
   in s3.bucket <> "/" <> txt_intercalate "/" (map (txt_pack . URI.Encode.encode) (splitOn '/' key))
  where
    splitOn c xs = case break (== c) xs of
      (seg, [])       -> [seg]
      (seg, _ : rest) -> seg : splitOn c rest
