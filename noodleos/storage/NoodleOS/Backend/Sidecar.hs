{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE LambdaCase #-}
-- | Backend plugins as backends: each plugin is a `Backend Sidecar`, made
-- from what it said in the handshake. Storage operations become requests to
-- the plugin (NoodleOS.Sidecar.Client), and every answer is checked: a plugin
-- is untrusted, and may not name a path outside the folder it was asked about.
module NoodleOS.Backend.Sidecar (backendFor) where

import NoodleOS.Prelude
import NoodleOS.Storage.Changes (Change(..), ChangeSource(..))
import UnliftIO.STM (checkSTM)
import Conduit (yield)
import Control.Monad ((>=>))
import Data.Aeson ((.:), (.:?), (.=), Value(..), object)
import Data.Aeson.Types (parseEither, withObject)
import Data.ClientPath (AbsPath(..), Root(..))
import Data.DiskUsage (DiskUsage(..))
import Data.File (File(..), FileContent(..), FileType(..))
import Data.Vector qualified as Vector
import NoodleOS.Backend.Types
import NoodleOS.Error (NoodleOSError(..), Error'(..))
import NoodleOS.Sidecar.Client (BackendPlugin, Plugin(..), PluginConfig(..), Manifest(..), ManifestField(..), Supports(..), answering, request, requestEither, requestRead, requestWrite)
import NoodleOS.Sidecar.Protocol (RpcError(..))
import NoodleOS.Sidecar.Shapes (fileInfoFromJSON)
import NoodleOS.Storage (MonadStorage, Storage(..), invalidFileName, zipFolder)
import System.FilePath (takeDirectory, takeFileName, normalise)
import NoodleOS.Target.Sidecar (Sidecar, Target(..), Config(..))
import NoodleOS.Target.Sidecar qualified as Target
import NoodleOS.Target.Types (toText)


backendFor :: BackendPlugin -> Backend Sidecar
backendFor plugin = Backend
  { name         = plugin.config.typeName
  , label        = plugin.manifest.label
  , fields       = [ Field { key = f.key, label = f.label, placeholder = f.placeholder, required = f.required } | f <- plugin.manifest.fields ]
  , decode       = \tbl -> Right SidecarConfig { plugin, settings = tbl }
  , encode       = \t -> t.settings
  , initialize   = Target.initialize
  , root         = const (Root (AbsPath "/"))
  , display      = \t -> TargetDisplay { icon = plugin.manifest.icon, name = t.name, location = t.location }
  , storage      = storage
  , usage        = usage
  -- The plugin's heartbeat tells (NoodleOS.Sidecar.Client), and whether it has the target open.
  , reachable    = \t -> liftIO (Just <$> ((&&) <$> answering plugin <*> Target.isConnected t))
  -- A plugin that can say what changed is asked (`changes/since`); another is walked.
  , changes      = \t -> if supports.changes then Since (changesSince t) (nudged t) else NoSignal
  , capabilities = Capabilities { symlinks = plugin.manifest.supports.symlinks, folders = plugin.manifest.supports.folders }
  }
  where
    supports = plugin.manifest.supports

    -- `changes/since {target, cursor}` answers `{cursor, changes: [{path, below?}]}`:
    -- the folders that aren't what they were since the cursor (`below`: nor
    -- anything under it), and the cursor for next time. With no cursor: the
    -- cursor for now.
    changesSince :: MonadStorage m => Target Sidecar -> Maybe Text -> m (Text, [Change])
    changesSince t cursor = do
      connected <- liftIO (Target.isConnected t)
      unless connected (throwIO (NoodleOSError TargetError "the target isn't open"))
      -- (A plugin saying it can't, for this target, isn't trouble to note in its log: the target is walked.)
      v <- liftIO (requestEither plugin "changes/since" (object [ "target" .= toText t.targetId, "cursor" .= cursor ]))
             >>= either (\e -> throwIO (NoodleOSError TargetError (txt_unpack (txt_take 500 e.message)))) pure
      let change = withObject "change" \c -> do
            path  <- AbsPath <$> c .: "path"
            whole <- fromMaybe False <$> c .:? "below"
            pure (if whole then Below path else Dirty path)
      case parseEither (withObject "changes" \o -> (,) <$> o .: "cursor" <*> (o .: "changes" >>= traverse change)) v of
        Right answer -> pure answer
        Left why     -> throwIO (NoodleOSError TargetError ("the backend plugin " <> txt_unpack plugin.config.typeName <> " gave a bad answer to changes/since: " <> why))

    -- Returns when the plugin has said (`changed`) that something changed in the target.
    nudged :: MonadStorage m => Target Sidecar -> m ()
    nudged t = atomically do
      told <- set_member (toText t.targetId) <$> readTVar plugin.nudged
      checkSTM told
      modifyTVar' plugin.nudged (set_delete (toText t.targetId))

    usage t
      | not supports.usage = pure Nothing
      | otherwise = liftIO (Target.isConnected t) >>= \case
         False -> pure Nothing     -- not connected: the sidebar shows no usage, and doesn't keep trying
         True -> do
          v <- liftIO (request plugin "usage" (object [ "target" .= toText t.targetId ]))
          pure case parseEither (withObject "usage" \o -> (,) <$> o .: "used" <*> o .:? "total") v of
            Right (used, total) | used >= 0 -> Just DiskUsage { used, total = fromMaybe 0 total }
            _                               -> Nothing


storage :: MonadStorage m => Target Sidecar -> Storage m
storage t = Storage
  { get         = \path -> do
      call "stat" (at path) >>= fileInfo >>= sameAs path
  , ls          = \dir -> do
      v <- call "list" (at dir)
      case v of
        Array xs -> traverse (fileInfo >=> inside dir) (Vector.toList xs)
        _        -> badAnswer "list" "not a list"
  , isDirectory = \path -> exists path >>= pure . maybe False (\f -> f.content == Dir)
  , resolve     = pure
  , doesExist   = \path -> isJust <$> exists path
  , readStream  = \file off len -> open >> pure (requestRead plugin "read" \s ->
      object ([ "target" .= tid, "path" .= file.path.unAbsPath, "stream" .= s ]
              <> [ "offset" .= o | Just o <- [off] ] <> [ "length" .= l | Just l <- [len] ]))
  , write       = \file -> do
      source <- case file.content of
        FileContentRaw bytes      -> pure (yield bytes)
        FileContentConduit source -> pure source
        FileContentNull           -> pure (pure ())
        FileContentDir _          -> throwIO (NoodleOSError WriteError "a folder isn't written as a file")
      open
      void $ liftIO $ requestWrite plugin "write"
        -- (Its size, when that's known: some services want it before the first byte.)
        (\s -> object ([ "target" .= tid, "path" .= file.path.unAbsPath, "stream" .= s ] <> [ "size" .= n | Just n <- [file.size] ])) source
  , mv          = \moves -> void $ call "move" (object [ "target" .= tid, "moves" .= [ [a.unAbsPath, b.unAbsPath] | (a, b) <- moves ] ])
  , copyLink    = \from to ->
      if supports.symlinks
        then void $ call "copyLink" (object [ "target" .= tid, "from" .= from.unAbsPath, "to" .= to.unAbsPath ])
        else throwIO (NoodleOSError CopyError "this backend has no symlinks")
  , rename      = \path name -> void $ call "rename" (object [ "target" .= tid, "path" .= path.unAbsPath, "name" .= name ])
  , delete      = \path -> void $ call "delete" (at path)
  , new         = \path -> call "newFile" (at path) >>= fileInfo >>= sameAs path
  , newFolder   = \path ->
      if supports.folders
        then call "newFolder" (at path) >>= fileInfo >>= sameAs path
        else throwIO (NoodleOSError WriteError "this backend can't make empty folders")
  , download    = \path -> do
      info <- call "stat" (at path) >>= fileInfo
      case info.content of
        Regular -> pure (requestRead plugin "read" \s -> object [ "target" .= tid, "path" .= path.unAbsPath, "stream" .= s ])
        Dir | supports.zip -> pure (requestRead plugin "zip" \s -> object [ "target" .= tid, "path" .= path.unAbsPath, "stream" .= s ])
            | otherwise    -> zipFolder (storage t) path
  }
  where
    plugin   = t.plugin
    supports = plugin.manifest.supports
    tid      = toText t.targetId
    at path  = object [ "target" .= tid, "path" .= path.unAbsPath ]
    -- Every request opens the target first, if it isn't (NoodleOS.Target.Sidecar.ensureOpen).
    open = liftIO (Target.ensureOpen t)
    call method params = open >> liftIO (request plugin method params)

    -- Stat it; Nothing if the plugin says it's not there.
    exists path = open >> liftIO (requestEither plugin "stat" (at path)) >>= \case
      Right v -> Just <$> (fileInfo v >>= sameAs path)
      Left e | e.kind == Just "not_found" -> pure Nothing
      Left e  -> throwIO (NoodleOSError TargetError (txt_unpack (txt_take 500 e.message)))

    fileInfo v = either (badAnswer "a file" . txt_unpack) pure (fileInfoFromJSON v)

    -- The answer is about the path asked for.
    sameAs path info
      | norm info.path == norm path = pure info { path = path }
      | otherwise = badAnswer "stat" ("answered about " <> info.path.unAbsPath <> " when asked about " <> path.unAbsPath)

    -- An entry of a listing is a valid name directly inside the folder.
    inside dir info =
      let p = norm info.path
          n = takeFileName p
      in if takeDirectory p == norm dir && isNothing (invalidFileName n) && n /= "." && n /= ".."
           then pure info { path = AbsPath p }
           else badAnswer "list" ("named " <> info.path.unAbsPath <> ", which isn't in " <> dir.unAbsPath)

    norm (AbsPath p) = normalise ("/" <> dropWhile (== '/') p)

    badAnswer :: MonadStorage m => String -> String -> m a
    badAnswer what why = throwIO (NoodleOSError TargetError ("the backend plugin " <> txt_unpack plugin.config.typeName <> " gave a bad answer to " <> what <> ": " <> why))
