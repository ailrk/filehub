{-# LANGUAGE TupleSections #-}
-- | What changed in a target since noodleOS last asked (`changes/since`),
-- from Drive's own feed of changes.
--
-- Drive's feed says which files changed, by id, anywhere the account sees;
-- noodleOS wants the folders of the target whose listing isn't what it was,
-- by path. So for each changed file: the folder it's in now, and the folder
-- it was in when it was last listed (it may have moved, or gone). A folder's
-- path comes from where its own folder was listed (NoodleOS.GDrive.Target
-- keeps that), or, for one never listed, from asking Drive for its parents
-- up to the target's root. A change outside the target comes to nothing.
module NoodleOS.GDrive.Changes
  ( changesSince
  ) where

import Control.Concurrent.STM (atomically, modifyTVar', readTVarIO)
import Control.Exception (catch, throwIO)
import Data.Aeson (FromJSON(..), Value, object, (.=), (.:), (.:?), withObject)
import Data.Aeson.Types qualified
import Data.List (find, nub)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import NoodleOS.GDrive.Files
import NoodleOS.GDrive.Http
import NoodleOS.GDrive.Target
import NoodleOS.Sidecar.Plugin (PluginError(..))
import Prelude hiding (id)


-- | A file that changed: where it is now, if it's still anywhere.
data Changed = Changed
  { file    :: Text
  , parents :: [Text]
  , folder  :: Bool   -- ^ it's a folder, and there
  }

instance FromJSON Changed where
  parseJSON = withObject "change" \o -> do
    file <- o .: "fileId"
    now  <- o .:? "file"
    (parents, folder) <- case now of
      Nothing -> pure ([], False)
      Just f  -> flip (withObject "file") f \x -> do
        ps      <- fromMaybe [] <$> x .:? "parents"
        mime    <- fromMaybe "" <$> x .:? "mimeType"
        trashed <- fromMaybe False <$> x .:? "trashed"
        pure (ps, mime == folderMime && not trashed)
    pure Changed { file, parents, folder }


data Page = Page [Changed] (Maybe Text) (Maybe Text)

instance FromJSON Page where
  parseJSON = withObject "changes" \o ->
    Page <$> (fromMaybe [] <$> o .:? "changes") <*> o .:? "nextPageToken" <*> o .:? "newStartPageToken"


-- | The answer to `changes/since`: with no cursor, the cursor for now; with
-- one, the folders that changed since. A cursor Drive won't go on from (too
-- old) is answered with everything, and the cursor for now.
changesSince :: Target -> Maybe Text -> IO Value
changesSince t = \case
  Nothing     -> answer [] <$> startToken
  Just cursor -> since cursor `catch` \(e :: PluginError) ->
    if e.kind `elem` ["invalid_path", "not_found"]
      then answer [ object [ "path" .= ("/" :: Text), "below" .= True ] ] <$> startToken
      else throwIO e
  where
    answer changes cursor = object [ "cursor" .= (cursor :: Text), "changes" .= (changes :: [Value]) ]

    shared = [ ("supportsAllDrives", Just "true") ] <> maybe [] (\d -> [ ("driveId", Just (TE.encodeUtf8 d)) ]) t.drive

    startToken = do
      v <- callJSON t.api "GET" "/drive/v3/changes/startPageToken" shared NoBody
      either fail pure (v .:! "startPageToken")

    pages token = do
      Page changed more next <- callJSON t.api "GET" "/drive/v3/changes"
        ( [ ("pageToken", Just (TE.encodeUtf8 token))
          , ("fields", Just "nextPageToken,newStartPageToken,changes(fileId,file(parents,mimeType,trashed))")
          , ("pageSize", Just "1000")
          , ("includeItemsFromAllDrives", Just "true")
          ] <> shared )
        NoBody
      case more of
        Just token' -> (\(rest, end) -> (changed <> rest, end)) <$> pages token'
        Nothing     -> pure (changed, fromMaybe token next)

    since cursor = do
      (changed, next) <- pages cursor
      places <- readTVarIO t.places
      let was c   = [ p | Just (Listed p _) <- [Map.lookup c.file places] ]
          folders = nub (concatMap (\c -> was c <> c.parents) changed)
      -- What's kept of these is no longer so: the folders' listings, and where
      -- the changed files were. A file is now where Drive says (so its going
      -- from there is known too); a folder's place is found again when it's
      -- asked for, with its name.
      forgetListings t folders
      atomically $ modifyTVar' t.places \m -> foldr
        (\c -> case (c.folder, c.parents, Map.lookup c.file m) of
            (False, up : _, Just (Listed _ name)) -> Map.insert c.file (Listed up name)
            (False, up : _, _)                    -> Map.insert c.file (Listed up "")
            _                                     -> Map.delete c.file)
        m changed
      dirty <- catMaybes <$> traverse (\f -> fmap (f,) <$> pathOf t f) folders
      -- A folder that's there now may have come with things in it (moved in, or
      -- back from the trash): everything under it, wherever it's listed.
      whole <- concat <$> traverse (\c -> catMaybes <$> traverse (appeared c) [ d | d@(f, _) <- dirty, f `elem` c.parents ])
                                   (filter (.folder) changed)
      pure $ answer ([ object [ "path" .= p ] | (_, p) <- dirty ]
                  <> [ object [ "path" .= p, "below" .= True ] | p <- nub whole ]) next

    appeared c (parent, path) =
      fmap (\e -> child path e.name) . find (\e -> e.object.id == c.file) <$> listing t parent

    v .:! k = Data.Aeson.Types.parseEither (withObject "answer" (.: k)) (v :: Value)


-- | A folder's path in the target, from its id; Nothing if it isn't in the target.
pathOf :: Target -> Text -> IO (Maybe Text)
pathOf t = go (40 :: Int)
  where
    go 0 _ = pure Nothing
    go n folder
      | folder == t.root.content = pure (Just "/")
      | otherwise = Map.lookup folder <$> readTVarIO t.places >>= \case
          Just Elsewhere         -> pure Nothing
          Just (Listed up name)  -> fmap (`child` name) <$> go (n - 1) up
          -- Never listed: Drive says what it's in; that folder's listing, what it's called there.
          Nothing -> do
            found <- (parentOf folder >>= maybe (pure Nothing) \up -> go (n - 1) up >>= \case
                        Nothing   -> pure Nothing
                        Just path -> fmap (\e -> child path e.name) . find (\e -> e.content == folder) <$> listing t up)
                     `catch` \(_ :: PluginError) -> pure Nothing
            case found of
              Nothing -> Nothing <$ atomically (modifyTVar' t.places (Map.insert folder Elsewhere))
              path    -> pure path

    parentOf folder
      | not (validId folder) = pure Nothing
      | otherwise = do
          v <- callJSON t.api "GET" ("/drive/v3/files/" <> T.unpack folder) [ ("fields", Just "parents"), ("supportsAllDrives", Just "true") ] NoBody
          pure (either (const Nothing) (>>= \ps -> case ps of { (p : _) -> Just p; [] -> Nothing })
                  (Data.Aeson.Types.parseEither (withObject "file" (.:? "parents")) (v :: Value)))


child :: Text -> Text -> Text
child dir name = case T.dropWhileEnd (== '/') dir of
  ""   -> "/" <> name
  dir' -> dir' <> "/" <> name
