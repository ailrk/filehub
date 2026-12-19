{-# LANGUAGE MultiWayIf #-}
-- | Enough of S3 to test against: one bucket ("photos") of keys in memory,
-- listed two at a time, with HEAD, GET (and ranges), PUT, copies, uploads in
-- parts, and DELETE.
module FakeS3
  ( Fake(..)
  , newFake
  , app
  ) where

import Control.Concurrent.STM
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as LBS
import Data.List (nub, sort)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Network.HTTP.Types
import Network.Wai


data Fake = Fake
  { keys    :: TVar (Map Text ByteString)
  , parts   :: TVar (Map Int ByteString)   -- ^ of the upload under way
  , parted  :: TVar Int                    -- ^ uploads in parts that were completed
  }


-- | "photos": 2026/a.jpg, 2026/b.jpg, 2026/trip/c.jpg, notes.txt, readme.md.
newFake :: IO Fake
newFake = Fake
  <$> newTVarIO (Map.fromList [ ("2026/a.jpg", "aaa"), ("2026/b.jpg", "bbbb"), ("2026/trip/c.jpg", "ccccc"), ("notes.txt", "0123456789"), ("readme.md", "# hi") ])
  <*> newTVarIO Map.empty <*> newTVarIO 0


app :: Fake -> Application
app f req respond = do
  body <- LBS.toStrict <$> strictRequestBody req
  held <- readTVarIO f.keys
  let (bucket, key) = fmap (T.drop 1) (T.breakOn "/" (T.drop 1 (TE.decodeUtf8 (urlDecode False (rawPathInfo req)))))
      q k    = lookup k (queryString req) >>= id
      has k  = k `elem` map fst (queryString req)
      xml s  = respond . responseLBS s [(hContentType, "application/xml")] . LBS.fromStrict . TE.encodeUtf8
      plain s hs = respond (responseLBS s hs "")
      objectHeaders bytes = [ (hContentLength, BC.pack (show (BS.length bytes))), (hLastModified, "Tue, 15 Dec 2026 10:00:00 GMT")
                            , (hContentType, "text/plain"), ("ETag", "\"e\"") ]
  if | bucket /= "photos" -> xml status404 "<Error><Code>NoSuchBucket</Code><Message>no such bucket</Message></Error>"
     | T.null key -> case requestMethod req of
         "HEAD" -> plain status200 []
         "GET"  -> do
           let prefix    = maybe "" TE.decodeUtf8 (q "prefix")
               delimited = has "delimiter"
               under     = [ (k, v) | (k, v) <- Map.toList held, prefix `T.isPrefixOf` k ]
               -- With a delimiter: the keys directly there, and the folders (once each).
               entries   = nub (sort [ if delimited && T.any (== '/') rest then Left (prefix <> T.takeWhile (/= '/') rest <> "/") else Right (k, v)
                                     | (k, v) <- under, let rest = T.drop (T.length prefix) k ])
               from      = maybe 0 (fst . fromMaybe (0, "") . BC.readInt) (q "continuation-token")
               size      = maybe 2 (fst . fromMaybe (2, "") . BC.readInt) (q "max-keys")
               page      = take (min 2 size) (drop from entries)
               more      = from + length page < length entries
           xml status200 $ "<ListBucketResult><Name>photos</Name><KeyCount>" <> T.pack (show (length page)) <> "</KeyCount><IsTruncated>" <> (if more then "true" else "false") <> "</IsTruncated>"
             <> T.concat [ either (\p -> "<CommonPrefixes><Prefix>" <> p <> "</Prefix></CommonPrefixes>")
                                  (\(k, v) -> "<Contents><Key>" <> k <> "</Key><LastModified>2026-12-15T10:00:00.000Z</LastModified><ETag>\"e\"</ETag><Size>" <> T.pack (show (BS.length v)) <> "</Size><StorageClass>STANDARD</StorageClass></Contents>") e
                         | e <- page ]
             <> (if more then "<NextContinuationToken>" <> T.pack (show (from + length page)) <> "</NextContinuationToken>" else "")
             <> "</ListBucketResult>"
         _ -> plain status405 []
     | otherwise -> case (requestMethod req, Map.lookup key held) of
         ("HEAD", Just bytes) -> plain status200 (objectHeaders bytes)
         ("HEAD", Nothing)    -> plain status404 []
         ("GET", Just bytes)  -> case lookup hRange (requestHeaders req) >>= BS.stripPrefix "bytes=" of
           Just r | (a, b) <- BC.break (== '-') r, Just (from, _) <- BC.readInt a ->
             let upTo  = maybe (BS.length bytes) ((+ 1) . fst) (BC.readInt (BS.drop 1 b))
                 piece = BS.take (upTo - from) (BS.drop from bytes)
             in respond (responseLBS status206 (objectHeaders piece) (LBS.fromStrict piece))
           _ -> respond (responseLBS status200 (objectHeaders bytes) (LBS.fromStrict bytes))
         ("GET", Nothing) -> xml status404 "<Error><Code>NoSuchKey</Code><Message>no such key</Message></Error>"
         ("PUT", _)
           | Just n <- q "partNumber" >>= fmap fst . BC.readInt -> do
               atomically (modifyTVar' f.parts (Map.insert n body))
               plain status200 [("ETag", "\"part" <> BC.pack (show n) <> "\"")]
           | Just source <- lookup "x-amz-copy-source" (requestHeaders req) ->
               case Map.lookup (T.drop 1 (T.dropWhile (/= '/') (T.dropWhile (== '/') (TE.decodeUtf8 (urlDecode False source))))) held of
                 Just bytes -> do
                   atomically (modifyTVar' f.keys (Map.insert key bytes))
                   xml status200 "<CopyObjectResult><LastModified>2026-12-15T10:00:00.000Z</LastModified><ETag>\"e\"</ETag></CopyObjectResult>"
                 Nothing -> xml status404 "<Error><Code>NoSuchKey</Code><Message>no such key</Message></Error>"
           | otherwise -> atomically (modifyTVar' f.keys (Map.insert key body)) >> plain status200 [("ETag", "\"e\"")]
         ("POST", _)
           | has "uploads" -> do
               atomically (writeTVar f.parts Map.empty)
               xml status200 ("<InitiateMultipartUploadResult><Bucket>photos</Bucket><Key>" <> key <> "</Key><UploadId>u1</UploadId></InitiateMultipartUploadResult>")
           | has "uploadId" -> do
               atomically do
                 whole <- BS.concat . Map.elems <$> readTVar f.parts
                 modifyTVar' f.keys (Map.insert key whole)
                 writeTVar f.parts Map.empty
                 modifyTVar' f.parted (+ 1)
               xml status200 ("<CompleteMultipartUploadResult><Location>x</Location><Bucket>photos</Bucket><Key>" <> key <> "</Key><ETag>\"e\"</ETag></CompleteMultipartUploadResult>")
         ("DELETE", _)
           | has "uploadId" -> atomically (writeTVar f.parts Map.empty) >> plain status204 []
           | otherwise      -> atomically (modifyTVar' f.keys (Map.delete key)) >> plain status204 []
         _ -> plain status405 []
