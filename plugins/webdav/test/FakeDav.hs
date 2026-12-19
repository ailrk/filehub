{-# LANGUAGE MultiWayIf #-}
-- | Enough of a WebDAV server to test against: a tree in memory, PROPFIND,
-- GET (with ranges), PUT, MKCOL, MOVE and DELETE under "/dav". It can be one
-- whose folders have validators (file ids, and ETags that move with
-- anything under them), as Nextcloud is, or one that has neither.
module FakeDav
  ( Fake(..)
  , newFake
  , app
  , elsewhere
  ) where

import Control.Concurrent.STM
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Network.HTTP.Types
import Network.Wai


data Fake = Fake
  { files      :: TVar (Map Text (Maybe ByteString))   -- ^ by path: a file's bytes, Nothing for a folder
  , validators :: TVar Bool                            -- ^ folders have file ids and ETags that tell of what's under them
  , password   :: TVar (Maybe ByteString)              -- ^ required of "me", if any
  , asked      :: TVar Int                             -- ^ PROPFINDs answered
  }


-- | "/" with docs/ (a.txt, deep/ (b.txt)) and top.txt.
newFake :: IO Fake
newFake = Fake
  <$> newTVarIO (Map.fromList [ ("/", Nothing), ("/docs", Nothing), ("/docs/a.txt", Just "aaa"), ("/docs/deep", Nothing)
                              , ("/docs/deep/b.txt", Just "bbbbb"), ("/top.txt", Just "0123456789") ])
  <*> newTVarIO False <*> newTVarIO Nothing <*> newTVarIO 0


-- | Something done on the server by someone else.
elsewhere :: Fake -> (Map Text (Maybe ByteString) -> Map Text (Maybe ByteString)) -> IO ()
elsewhere f = atomically . modifyTVar' f.files


app :: Fake -> Application
app f req respond = do
  body  <- LBS.toStrict <$> strictRequestBody req
  need  <- readTVarIO f.password
  let path  = pathOfSegments (drop 1 (pathInfo req))
      given = lookup hAuthorization (requestHeaders req)
      login = maybe True (\pw -> given == Just ("Basic " <> b64 ("me:" <> pw))) need
      plain s = respond (responseLBS s [] "")
  tree <- readTVarIO f.files
  if | take 1 (pathInfo req) /= ["dav"] -> plain status404
     | not login -> plain status401
     | otherwise -> case requestMethod req of
        "PROPFIND" -> do
          atomically (modifyTVar' f.asked (+ 1))
          ids <- readTVarIO f.validators
          case Map.lookup path tree of
            Nothing -> plain status404
            Just _  ->
              let depth1 = lookup "Depth" (requestHeaders req) == Just "1"
                  shown  = path : [ p | depth1, p <- Map.keys tree, parent p == path, p /= path ]
              in respond (responseLBS (mkStatus 207 "Multi-Status") [] (LBS.fromStrict (TE.encodeUtf8 (multistatus ids tree shown))))
        "GET" -> case Map.lookup path tree of
          Just (Just bytes) -> case lookup hRange (requestHeaders req) >>= BS.stripPrefix "bytes=" of
            Just r | (a, b) <- BC.break (== '-') r, Just (from, _) <- BC.readInt a ->
              let upTo = maybe (BS.length bytes) ((+ 1) . fst) (BC.readInt (BS.drop 1 b))
              in respond (responseLBS status206 [] (LBS.fromStrict (BS.take (upTo - from) (BS.drop from bytes))))
            _ -> respond (responseLBS status200 [] (LBS.fromStrict bytes))
          _ -> plain status404
        "PUT" -> atomically (modifyTVar' f.files (Map.insert path (Just body))) >> plain status201
        "MKCOL"
          | Map.member path tree -> plain status405
          | otherwise -> atomically (modifyTVar' f.files (Map.insert path Nothing)) >> plain status201
        "DELETE" -> atomically (modifyTVar' f.files (Map.filterWithKey (\p _ -> not (p == path || (path <> "/") `T.isPrefixOf` p)))) >> plain status204
        "MOVE" -> do
          let to = maybe "" (pathOfSegments . drop 1 . filter (not . T.null) . T.splitOn "/" . T.drop 1 . T.dropWhile (/= '/') . T.drop 8 . TE.decodeUtf8 . urlDecode False)
                     (lookup "Destination" (requestHeaders req))
          if | Map.notMember path tree -> plain status404
             | Map.member to tree -> plain status412
             | otherwise -> do
                 atomically $ modifyTVar' f.files $ Map.mapKeys \p ->
                   if p == path then to else maybe p (to <>) (T.stripPrefix path p >>= \rest -> if "/" `T.isPrefixOf` rest then Just rest else Nothing)
                 plain status201
        _ -> plain status405
  where
    pathOfSegments segs = "/" <> T.intercalate "/" segs
    parent p = let up = T.dropWhileEnd (== '/') (T.dropWhileEnd (/= '/') p) in if T.null up then "/" else up
    b64 = BC.pack . encode64 . BC.unpack

    multistatus ids tree paths = "<?xml version=\"1.0\"?><d:multistatus xmlns:d=\"DAV:\" xmlns:oc=\"http://owncloud.org/ns\">"
      <> T.concat (map (response ids tree) paths) <> "</d:multistatus>"

    response ids tree p =
      let node   = fromMaybe Nothing (Map.lookup p tree)
          href   = "/dav" <> T.intercalate "/" (map (TE.decodeUtf8 . urlEncode False . TE.encodeUtf8) (T.splitOn "/" p)) <> maybe "/" (const "") node
          -- A folder's ETag: all that's under it, so it moves when any of it does.
          under  = [ (q, fmap BS.length n) | (q, n) <- Map.toList tree, q == p || (T.dropWhileEnd (== '/') p <> "/") `T.isPrefixOf` q ]
          etag   = T.pack (show (abs (hashOf (show under))))
          found  = "<d:getlastmodified>Tue, 15 Dec 2026 10:00:00 GMT</d:getlastmodified>"
                <> maybe "<d:resourcetype><d:collection/></d:resourcetype>" (\b -> "<d:resourcetype/><d:getcontentlength>" <> T.pack (show (BS.length b)) <> "</d:getcontentlength>") node
                <> (if ids then "<d:getetag>\"" <> etag <> "\"</d:getetag><oc:fileid>" <> T.pack (show (abs (hashOf (T.unpack p)))) <> "</oc:fileid>" else "")
          missing = if ids then "" else "<d:propstat><d:prop><d:getetag/><oc:fileid/></d:prop><d:status>HTTP/1.1 404 Not Found</d:status></d:propstat>"
      in "<d:response><d:href>" <> href <> "</d:href><d:propstat><d:prop>" <> found <> "</d:prop><d:status>HTTP/1.1 200 OK</d:status></d:propstat>" <> missing <> "</d:response>"

    hashOf :: String -> Int
    hashOf = foldl (\h ch -> (h * 31 + fromEnum ch) `mod` 1000000007) 7


-- | Base64, for the one login there is.
encode64 :: String -> String
encode64 = go . map fromEnum
  where
    alphabet = ['A' .. 'Z'] <> ['a' .. 'z'] <> ['0' .. '9'] <> "+/"
    go (a : b : c : rest) = [ alphabet !! (a `div` 4), alphabet !! ((a `mod` 4) * 16 + b `div` 16), alphabet !! ((b `mod` 16) * 4 + c `div` 64), alphabet !! (c `mod` 64) ] <> go rest
    go [a, b]             = [ alphabet !! (a `div` 4), alphabet !! ((a `mod` 4) * 16 + b `div` 16), alphabet !! ((b `mod` 16) * 4), '=' ]
    go [a]                = [ alphabet !! (a `div` 4), alphabet !! ((a `mod` 4) * 16), '=', '=' ]
    go []                 = []
