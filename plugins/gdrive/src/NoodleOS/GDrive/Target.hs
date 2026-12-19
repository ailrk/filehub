-- | An open target: a folder of a Drive, signed in, with the listings of its
-- folders kept for a little while (NoodleOS.GDrive.Files says how they're named).
module NoodleOS.GDrive.Target
  ( Target(..)
  , Located(..)
  , Place(..)
  , getObject
  , listing
  , forgetListings
  , resolve
  , resolveOr
  , findIn
  ) where

import Control.Concurrent.STM (TVar, atomically, modifyTVar', readTVarIO)
import Data.Aeson (FromJSON(..), (.:?), withObject)
import Data.List (find)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time.Clock (NominalDiffTime, UTCTime, addUTCTime, getCurrentTime)
import NoodleOS.GDrive.Files
import NoodleOS.GDrive.Http
import NoodleOS.Sidecar.Plugin (failWith)


data Target = Target
  { api       :: Api
  , root      :: Entry          -- ^ the folder served, as "/"
  , drive     :: Maybe Text     -- ^ a shared drive's id
  , trash     :: Bool           -- ^ delete moves to the trash
  , chunkSize :: Int
  , account   :: Text
  , cacheFor  :: NominalDiffTime
  , listings  :: TVar (Map Text (UTCTime, [Entry]))   -- ^ by folder id
  , places    :: TVar (Map Text Place)                -- ^ where each file was when it was last listed, by id
  }


-- | Where a file is, for finding a folder's path from its id (NoodleOS.GDrive.Changes).
data Place
  = Listed Text Text   -- ^ in this folder (its id), under this name
  | Elsewhere          -- ^ not in the target


-- | An entry at a path, and the folder it's in (Nothing for the root).
data Located = Located { entry :: Entry, parent :: Maybe Text }


getObject :: Api -> Text -> IO Object
getObject api fid = do
  idOk fid
  callJSON api "GET" ("/drive/v3/files/" <> T.unpack fid) [ ("fields", Just (TE.encodeUtf8 objectFields)), ("supportsAllDrives", Just "true") ] NoBody


data Page = Page [Object] (Maybe Text)

instance FromJSON Page where
  parseJSON = withObject "page" \o -> Page <$> (fromMaybe [] <$> o .:? "files") <*> o .:? "nextPageToken"


-- | A folder's entries: kept for `cacheFor`, unless noodleOS changes it.
listing :: Target -> Text -> IO [Entry]
listing t folder = do
  now <- getCurrentTime
  cached <- Map.lookup folder <$> readTVarIO t.listings
  case cached of
    Just (at, es) | addUTCTime t.cacheFor at > now -> pure es
    _ -> do
      es <- entries <$> pages Nothing
      atomically do
        modifyTVar' t.listings \m ->
          Map.insert folder (now, es) (Map.filter (\(at, _) -> addUTCTime t.cacheFor at > now) m)
        modifyTVar' t.places \m -> foldr (\e -> Map.insert e.object.id (Listed folder e.name)) m es
      pure es
  where
    pages token = do
      idOk folder
      Page objs more <- callJSON t.api "GET" "/drive/v3/files"
        ( [ ("q", Just (TE.encodeUtf8 ("'" <> folder <> "' in parents and trashed = false")))
          , ("fields", Just (TE.encodeUtf8 ("nextPageToken,files(" <> objectFields <> ")")))
          , ("pageSize", Just "1000")
          , ("supportsAllDrives", Just "true")
          , ("includeItemsFromAllDrives", Just "true")
          ]
          <> maybe [] (\d -> [ ("corpora", Just "drive"), ("driveId", Just (TE.encodeUtf8 d)) ]) t.drive
          <> [ ("pageToken", Just (TE.encodeUtf8 tok)) | Just tok <- [token] ] )
        NoBody
      case more of
        Just tok -> (objs <>) <$> pages (Just tok)
        Nothing  -> pure objs


forgetListings :: Target -> [Text] -> IO ()
forgetListings t folders = atomically (modifyTVar' t.listings (\m -> foldr Map.delete m folders))


findIn :: Target -> Text -> Text -> IO (Maybe Entry)
findIn t folder name = find (\e -> e.name == name) <$> listing t folder


-- | What's at a path, walking the listings from the root.
resolve :: Target -> [Text] -> IO (Maybe Located)
resolve t = go t.root Nothing
  where
    go e parent [] = pure (Just Located { entry = e, parent })
    go e _ (n : rest)
      | e.kind /= Folder = pure Nothing
      | otherwise = findIn t e.content n >>= \case
          Nothing -> pure Nothing
          Just e' -> go e' (Just e.content) rest


resolveOr :: Text -> Target -> [Text] -> IO Located
resolveOr what t names = resolve t names >>= maybe (failWith "not_found" (what <> ": /" <> T.intercalate "/" names)) pure


idOk :: Text -> IO ()
idOk fid
  | validId fid = pure ()
  | otherwise   = failWith "invalid_path" ("not a Google Drive id: " <> T.take 100 fid)
