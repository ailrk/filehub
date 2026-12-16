{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
-- |
-- Maintainer  :  jimmy@ailrk.com
-- Copyright   :  (c) 2025-present Jinyang yao
--
-- This module implements interfaces for `Session`. Each `Session` corresponds
-- to a browser session, every browser session stores their own session id in cookies
-- in order to identify their `Session`. The backend handlers uses session id to
-- figure out which session we are talking to.
--
-- There should be a one to one matching betwen browser sessions and `Session` in the
-- session pool. A request from one browser session should not be able to change the
-- `Session` of another session.
--
-- === Session pool
-- All `Session` in the system are stored in  `Pool`, when creating, getting, updating
-- sessions, we are querying the session pool with session id. The pool is implemented
-- as a newtype wrapper over Map. There is also a gc thread periodically search for and
-- reclaim expired sessions. This makes sure a long running instance will not accumulate
-- sessions infinitely.
--
-- === Browser state
-- `Session` mantains the current browser state, including the theme the user
-- chose, the sort order, selected files, etc. It manages more than usual web app
-- because filehub is a hypertext based, the server takes more responsibilities.
--
-- === Targets
-- Filehub supports multiple targets. A browser session can focus on one target at a
-- time. Target specific session data are stored in a list so the state is preserved
-- when the user navigate different targets.
--
-- === Authentication
-- `Session` itself has no concept of user identity, it handles user login through the
-- `authId` field. if a user logged in to the system, the authId field will be set, and
-- the user information can be found by lookuping up `ActiveUsers`.
module Filehub.Session
  ( Session(..)
  , SessionId(..)
  , TargetView(..)
  , TargetSessionData(..)
  , Storage(..)
  , Selected(..)
  , Layout(..)
  , CopyState(..)
  , ControlPanelState(..)
  , Pool(..)
  , AllSelected(..)
  , newPool
  , newSession
  , extendSession
  , deleteSession
  , getSession
  , withSession
  , withSession_
  , modifySession
  , selectedElem
  , selectedToList
  , selectedFromList
  , getAllSelected
  , clearSelectedAllTargets
  , selectFiles
  , cutFiles
  , clearCopyState
  , getTarget
  , getDisplay
  , getRoot
  , targetRoot
  , getTargetViews
  , getControlPanelState
  , firstTargetId
  , makeStorageDummy
  , makeStorage
  , makeStorageForTarget
  , makeStorageForTargetId
  , makeStorageAt
  , fromClientPathChecked
  , sweepPool
  )
  where

import Filehub.Prelude
import Conduit (yield)
import Control.Concurrent.STM (throwSTM)
import Control.Monad ((>=>))
import Control.Monad.Reader (MonadReader(..), asks)
import Data.ClientPath (AbsPath(..), ClientPath, Root(..), fromClientPath, withinRoot)
import Data.File (File(..), FileContent(..), FileInfo, FileWithContent, extractFileInfo)
import Data.Monoid (Sum(..))
import Data.Typeable (cast)
import Data.UUID.V4 qualified as UUID
import Filehub.Display qualified as Display
import Filehub.Error (Error'(..), FilehubError(..))
import Filehub.Monad (Filehub)
import Filehub.Session.Types
  ( ControlPanelState(..)
  , CopyState(..)
  , Layout(..)
  , Pool(..)
  , Selected(..)
  , Session(..)
  , SessionId(..)
  , TargetSessionData(..)
  , TargetView(..)
  )
import Filehub.Storage (Storage(..))
import Filehub.Storage.File qualified as File
import Filehub.Storage.S3 qualified as S3
import Filehub.Types (Display(..), Env(..), SortFileBy(..))
import Log (logAttention)
import Prelude hiding (read, readFile, writeFile)
import Target.File (FileSys, Target(..))
import Target.S3 (S3)
import Target.Types (AnyTarget(..), HasTargetId(..), Home, IsTarget(..), TargetId, execTarget, handleTarget, targetHandler)
import UnliftIO.Directory (doesDirectoryExist)
import Filehub.Notification.Notifier (newNotifier)


--------------------------------------------------------------------------------
-- Session creation & pool management

createSession :: Filehub Session
createSession = do
  ts            <- asks (.targets) >>= readTVarIO
  theme         <- readTVarIO =<< asks (.theme)
  locale        <- readTVarIO =<< asks (.locale)
  sessionId     <- SessionId <$> liftIO UUID.nextRandom
  duration      <- asks (.sessionDuration)
  current       <- liftIO time_now
  notifications <- newNotifier
  pendingTasks  <- newTVarIO set_empty
  targets       <- createTargets ts
  pure Session
    { sessionId         = sessionId
    , authId            = Nothing
    , sharedLinkPermit  = Nothing
    , resolution        = Nothing
    , deviceType        = Display.DeviceUnknown
    , expireDate        = duration `time_add` current
    , targets           = targets
    , copyState         = NoCopyPaste
    , sidebarCollapsed  = False
    , layout            = ThumbnailLayout
    , theme             = theme
    , locale            = locale
    , oidcFlow          = Nothing
    , notifications     = notifications
    , pendingTasks      = pendingTasks
    , userAgent         = Nothing
    , clientAddress     = Nothing
    , lastSeen          = current
    }


createTargets :: [(TargetId, AnyTarget)] -> Filehub (Map TargetId TargetSessionData)
createTargets ts = do
  tds <- for ts \(tid, t) -> do
    td <- mkDef
    _ <- execTarget t
      [ targetHandler @FileSys \(x :: Target FileSys) -> do
          atomically do
            writeTVar td.currentDir (coerce x.root)
      , targetHandler @S3 \(_ :: Target S3) -> do
          atomically do
            writeTVar td.currentDir (AbsPath "/")
      ]
    pure (tid, td)
  pure $ map_fromList tds
  where
    mkDef = do
      currentDir   <- newTVarIO (AbsPath "")
      sortedFileBy <- newTVarIO ByModifiedDown
      selected     <- newTVarIO NoSelection
      pure TargetSessionData { currentDir = currentDir, sortedFileBy = sortedFileBy, selected = selected }


newPool :: MonadIO m => m Pool
newPool = Pool <$> newTVarIO map_empty


sweepPool :: Pool -> IO ()
sweepPool p = do
  now <- time_now
  atomically $ modifyTVar p.pool (map_filter (\s -> now <= s.expireDate))


newSession :: Filehub Session
newSession = do
  p       <- asks (.sessionPool)
  session <- createSession
  atomically do
    modifyTVar p.pool (map_insert session.sessionId session)
  pure session


extendSession :: SessionId -> Filehub ()
extendSession sessionId = do
  duration <- asks (.sessionDuration)
  p        <- asks (.sessionPool)
  now      <- liftIO time_now
  let up = maybe Nothing \session -> Just session { expireDate = duration `time_add` now, lastSeen = now }
  atomically do
    modifyTVar p.pool (map_alter up sessionId)


deleteSession :: SessionId -> Filehub ()
deleteSession sessionId = do
  p <- asks (.sessionPool)
  atomically do
    modifyTVar p.pool (map_delete sessionId)


-- | Get a session.
-- This function returns a `Session` directly, if it fails, we throw an Filehub
-- error.
--
-- The reason we don't return an Either or Maybe is because `getSession` is expected
-- to succeed in almost all call sites. The only place that needs to handle
-- `InvalidSession` is in the wai middleware. Once we pass the middleware
-- check, a session with sessionId should alway exist. If not, it's an
-- unrecoverable exception and there's not much to do about it.
getSession :: SessionId -> Filehub (STM Session)
getSession sessionId = do
  Pool pool <- asks (.sessionPool)
  pure do
    m <- readTVar pool
    case map_lookup sessionId m of
      Just session -> pure session
      Nothing -> do
        throwSTM (FilehubError InvalidSession "Invalid session")


withSession_ :: SessionId -> (Session -> STM (Session, a)) -> Filehub a
withSession_ sessionId f = do
  Pool pool <- asks (.sessionPool)
  getSTM <- getSession sessionId
  atomically do
    s <- getSTM
    (s1, o) <- f s
    let up = maybe Nothing \_ -> Just s1
    modifyTVar pool (map_alter up sessionId)
    pure o


withSession :: SessionId -> (Session -> STM a) -> Filehub a
withSession sessionId f = withSession_ sessionId (\s -> f s >>= \a -> pure (s, a))


modifySession :: SessionId -> (Session -> STM Session) -> Filehub ()
modifySession sessionId f = withSession_ sessionId (f >=> \s' -> pure (s', ()))


--------------------------------------------------------------------------------
-- Selection & clipboard state

data AllSelected = AllSelected
  { allSelected :: [(AnyTarget, Selected)]
  , count       :: Int
  }


selectedToList :: Selected -> [ClientPath]
selectedToList NoSelection     = mempty
selectedToList (Selected x xs) = x : xs


selectedFromList :: [ClientPath] -> Selected
selectedFromList (x : xs) = Selected x xs
selectedFromList []       = NoSelection


selectedElem :: ClientPath -> Selected -> Bool
selectedElem _ NoSelection        = False
selectedElem path (Selected x xs) = path == x || path `Prelude.elem` xs


-- | Get all selected files grouped by targets
getAllSelected :: [TargetView] -> STM AllSelected
getAllSelected targetViews = do
  mContent <- for targetViews \(TargetView t (TargetSessionData { selected })) -> do
    selected' <- readTVar selected
    case selected' of
      NoSelection -> pure Nothing
      _           -> pure (Just (t, selected'))

  let content = catMaybes mContent
  pure
    AllSelected
      { allSelected = content
      , count       = totalSelected content
      }


totalSelected :: [(AnyTarget, Selected)] -> Int
totalSelected as =
  let ss           = fmap (selectedToList . snd) as
      (Sum result) = foldMap (Sum . length) ss
   in result


clearSelectedAllTargets :: SessionId -> Filehub ()
clearSelectedAllTargets sessionId = withSession sessionId \s -> do
  for_ s.targets \t -> do
    modifyTVar t.selected (const NoSelection)


clearCopyState :: SessionId -> Filehub ()
clearCopyState sessionId = modifySession sessionId \s -> pure s { copyState = NoCopyPaste }


selectFiles :: SessionId -> TargetId -> [ClientPath] -> Filehub ()
selectFiles = copyOrCutFiles Paste


cutFiles :: SessionId -> TargetId -> [ClientPath] -> Filehub ()
cutFiles = copyOrCutFiles Cut


copyOrCutFiles
  :: ([(AnyTarget, [FileInfo])] -> CopyState)
  -> SessionId -> TargetId -> [ClientPath] -> Filehub ()
copyOrCutFiles mkState sessionId targetId clientPaths = do
  env <- ask
  (target, root) <- withSession sessionId \s -> do
    TargetView t _ <- getTarget env s targetId
    let root' = fromMaybe (Root (AbsPath "")) $ handleTarget t
          [ targetHandler @FileSys \(FileBackend { root }) -> root
          , targetHandler @S3      \_ -> Root (AbsPath "/")
          ]
    pure (t, root')
  paths      <- traverse (fromClientPathChecked root) clientPaths
  targetView <- withSession sessionId \s -> getTarget env s target
  storage    <- makeStorage targetView
  files      <- forConcurrently paths storage.get
  withSession_ sessionId \s ->
    pure (s { copyState = mkState [(target, files)] }, ())


--------------------------------------------------------------------------------
-- Session queries & storage handles

-- | The path a client sent, checked against the target's root (throws
-- InvalidPath otherwise):
--
--   * after resolving "..", the path must be inside the root;
--   * the folder it lives in must be inside the root with symlinks resolved
--     too. Not needed for the root itself (it's configured), nor when the root
--     is "/" or empty (nothing is outside it; S3 targets have such roots).
--
-- Following the entry itself (when it's a symlink) is checked by the storage
-- whenever it reads, writes, lists or enters it; see 'makeStorageFileSys'.
fromClientPathChecked :: Root -> ClientPath -> Filehub AbsPath
fromClientPathChecked root@(Root (AbsPath r)) cp = do
  let path@(AbsPath p) = fromClientPath root cp
  unless (withinRoot root path) escapesRoot
  when (trimSlash r `notElem` ["", "/"] && trimSlash p /= trimSlash r) do
    ok <- File.parentWithinRoot root path
    unless ok escapesRoot
  pure path
  where
    escapesRoot = throwIO (FilehubError InvalidPath "path escapes configured root")
    -- "/a/b/" is "/a/b"; "/" stays "/".
    trimSlash x = case reverse (dropWhile (== '/') (reverse x)) of
      "" | not (null x) -> "/"
      t                 -> t


getTarget :: HasTargetId t => Env -> Session -> t -> STM TargetView
getTarget env s t = do
  targets <- readTVar env.targets
  let targetId    = getTargetId t
      mTargetView = do
        targetSessionData <- map_lookup targetId s.targets
        target            <- lookup targetId targets
        pure (TargetView target targetSessionData)
  case mTargetView of
    Just tv -> pure tv
    Nothing -> throwSTM (FilehubError InvalidSession "Invalid session")


getDisplay :: Session -> STM Display
getDisplay s = do
  case s.resolution of
    Just resolution ->
      case s.deviceType of
        Display.DeviceDesktop -> pure Desktop
        Display.DeviceMobile  -> pure $ Display.classify resolution
        Display.DeviceTablet  -> pure $ Display.classify resolution
        Display.DeviceBot     -> pure $ Display.classify resolution
        Display.DeviceUnknown -> pure $ Display.classify resolution
    Nothing -> pure NoDisplay


getRoot :: Env -> Session -> TargetId -> STM Root
getRoot env s targetId = do
  (TargetView (AnyTarget tgt) _) <- getTarget env s targetId
  fromMaybe (pure $ Root (AbsPath "")) . asum $
    [ cast tgt <&> \(x :: Target FileSys) -> pure x.root
    , cast tgt <&> \(_ :: Target S3) -> pure (Root (AbsPath "/"))
    ]


-- | Extract the root path of any target without needing a session.
targetRoot :: AnyTarget -> Root
targetRoot (AnyTarget tgt) =
  fromMaybe (Root (AbsPath "")) . asum $
    [ cast tgt <&> \(x :: Target FileSys) -> x.root
    , cast tgt <&> \(_ :: Target S3) -> Root (AbsPath "/")
    ]


getControlPanelState :: AllSelected -> Session -> STM ControlPanelState
getControlPanelState AllSelected { count } s = do
  case s.copyState of
    Paste {}                -> pure ControlPanelCopied
    Cut   {}                -> pure ControlPanelCopied
    NoCopyPaste | count > 0 -> pure ControlPanelSelecting
    _                       -> pure ControlPanelDefault


getTargetViews :: Env -> Session -> STM [TargetView]
getTargetViews env s = do
  targets <- readTVar env.targets
  let tvs = flip mapMaybe targets \(targetId, target) ->
              case map_lookup targetId s.targets of
                Just targetData -> pure (TargetView target targetData)
                Nothing         -> Nothing
  pure tvs


-- | The first target in the session, used as a fallback when no target is provided.
firstTargetId :: Session -> TargetId
firstTargetId s = fst . head . map_toList $ s.targets


makeStorageDummy :: [(AbsPath, FileWithContent)] -> Storage Filehub
makeStorageDummy mockFS =
  Storage
    { get = \path -> case lookup path mockFS of
        Just res -> pure (extractFileInfo res)
        Nothing  -> error "storge dummy: get"

    , read = \file ->
        case lookup file.path mockFS of
          Just (File { content = FileContentRaw bytes }) -> pure bytes
          _                                              -> error "storage dummy: read"

    , readStream = \file _ _ ->
        case lookup file.path mockFS of
          Just (File { content = FileContentRaw bytes }) -> pure (yield bytes)
          _                                              -> error "storage dummy: readStream"

    , ls = \case
        AbsPath "/" -> pure $ fmap (extractFileInfo . snd) mockFS
        path        -> case lookup path mockFS of
                         Just (File { content = FileContentDir dir }) -> pure $ fmap extractFileInfo dir
                         _                                            -> pure []

    , cd = \_ -> pure ()

    , isDirectory = \path ->
        case lookup path mockFS of
          Just (File { content = FileContentDir _ }) -> pure True
          _                                          -> pure False

    , doesExist = \path -> pure $ case lookup path mockFS of
        Just _  -> True
        Nothing -> False

    , write       = error "not implemented"
    , mv          = error "not implemented"
    , copyLink    = error "not implemented"
    , rename      = error "not implemented"
    , delete      = error "not implemented"
    , new         = error "not implemented"
    , newFolder   = error "not implemented"
    , lsCwd       = error "not implemented"
    , upload      = error "not implemented"
    , download    = error "not implemented"
    }


makeStorageS3 :: AnyTarget -> TVar AbsPath -> Storage Filehub
makeStorageS3 target currentDir =
  Storage
    { get = \path -> do
        s3 <- getS3
        S3.get s3 path

    , read = \file -> do
        s3 <- getS3
        S3.read s3 file

    , readStream = \file mOff mMax -> do
        s3 <- getS3
        S3.readStream s3 file mOff mMax

    , write = \fileWithContent -> do
        s3 <- getS3
        S3.write s3 fileWithContent

    , mv = \mvPairs -> do
        s3 <- getS3
        S3.mv s3 mvPairs

    , copyLink = \_ _ -> throwIO (FilehubError TargetError "S3 has no symlinks")

    , rename = \o n -> do
        s3 <- getS3
        S3.rename s3 o n

    , delete = \filePath -> do
        s3 <- getS3
        S3.delete s3 filePath

    , new = \filePath -> do
        s3 <- getS3
        S3.new s3 filePath

    -- S3 listings are flat (see Filehub.Storage.S3): no folders to create.
    , newFolder = \_ -> throwIO (FilehubError InvalidDir "S3 has no folders")

    , ls = \filePath -> do
        s3 <- getS3
        S3.ls s3 filePath

    , cd = \dir -> atomically (writeTVar currentDir dir)

    , lsCwd = do
        dir <- readTVarIO currentDir
        s3  <- getS3
        S3.ls s3 dir

    , upload = \filedata -> do
        s3 <- getS3
        S3.upload s3 filedata

    , download = \clientPath -> do
        s3 <- getS3
        S3.download s3 (fromClientPath (Root (AbsPath "/")) clientPath)

    , isDirectory = \filePath -> do
        s3 <- getS3
        S3.isDirectory s3 filePath

    , doesExist = \filePath -> do
        s3 <- getS3
        isDir <- S3.isDirectory s3 filePath
        if isDir then pure True else S3.exists s3 filePath
    }
  where
    getS3 :: Filehub (Target S3)
    getS3 = do
      case handleTarget target [ targetHandler @S3 id ] of
        Just r  -> pure r
        Nothing -> throwIO (FilehubError TargetError "Target is not valid file system direcotry")


-- | Every operation that follows a path (reads, writes, lists or enters it)
-- refuses one that resolves outside the root, e.g. through a symlink.
-- Operations on an entry itself (get, delete, rename, move) don't follow it.
makeStorageFileSys :: AnyTarget -> TVar AbsPath -> Storage Filehub
makeStorageFileSys target currentDir =
  Storage
    { get         = File.get
    , read        = \file -> followable file.path >> File.read file
    , readStream  = \file mOff mLen -> followable file.path >> File.readStream file mOff mLen
    , ls          = \dir -> followable dir >> File.ls dir
    , cd          = \dir -> do
                      followable dir
                      exists <- doesDirectoryExist (coerce dir)
                      unless exists do
                        logAttention "[nmb224] dir doesn't exists:" dir
                        throwIO (FilehubError InvalidDir "Can't enter, not a directory")
                      atomically do writeTVar currentDir dir
    , isDirectory = File.isDirectory
    , doesExist   = File.doesExist
    , write       = \file -> followable file.path >> File.write file
    , mv          = File.mv
    , copyLink    = File.copyLink
    , rename      = File.rename
    , delete      = File.delete
    , new         = \path -> followable path >> File.new path
    , newFolder   = \path -> followable path >> File.newFolder path
    , lsCwd       = atomically (readTVar currentDir) >>= \dir -> followable dir >> File.lsCwd dir
    , upload      = \filedata -> do
                      dir <- atomically (readTVar currentDir)
                      followable dir
                      File.upload dir filedata
    , download    = \clientPath -> do
                      fileSys <- getFileSys
                      followable (fromClientPath fileSys.root clientPath)
                      File.download fileSys clientPath
    }
  where
    followable :: AbsPath -> Filehub ()
    followable path = do
      root <- (.root) <$> getFileSys
      ok   <- File.resolvesWithinRoot root path
      unless ok do
        throwIO (FilehubError InvalidPath "path resolves outside the configured root")

    getFileSys :: Filehub (Target FileSys)
    getFileSys = do
      case handleTarget target [ targetHandler @FileSys id ] of
        Just r  -> pure r
        Nothing -> throwIO (FilehubError TargetError "Target is not valid file system direcotry")


makeStorageHome :: Storage Filehub
makeStorageHome =
  Storage
    { get         = \_ -> throwIO (FilehubError TargetError "Home target is read-only")
    , read        = \_ -> throwIO (FilehubError TargetError "Home target is read-only")
    , readStream  = \_ _ _ -> throwIO (FilehubError TargetError "Home target is read-only")
    , ls          = \_ -> pure []
    , cd          = \_ -> pure ()
    , isDirectory = \_ -> pure False
    , doesExist   = \_ -> pure False
    , write       = \_ -> throwIO (FilehubError TargetError "Home target is read-only")
    , mv          = \_ -> throwIO (FilehubError TargetError "Home target is read-only")
    , copyLink    = \_ _ -> throwIO (FilehubError TargetError "Home target is read-only")
    , rename      = \_ _ -> throwIO (FilehubError TargetError "Home target is read-only")
    , delete      = \_ -> throwIO (FilehubError TargetError "Home target is read-only")
    , new         = \_ -> throwIO (FilehubError TargetError "Home target is read-only")
    , newFolder   = \_ -> throwIO (FilehubError TargetError "Home target is read-only")
    , lsCwd       = pure []
    , upload      = \_ -> throwIO (FilehubError TargetError "Home target is read-only")
    , download    = \_ -> throwIO (FilehubError TargetError "Home target is read-only")
    }


makeStorage' :: AnyTarget -> TVar AbsPath -> Filehub (Storage Filehub)
makeStorage' target currentDir = do
  let s3Storage      = makeStorageS3 target currentDir
      fileStorage    = makeStorageFileSys target currentDir
      onError        = throwIO (FilehubError TargetError "Invalid target")

  fromMaybe onError $ handleTarget target
    [ targetHandler @FileSys  \_ -> pure fileStorage
    , targetHandler @S3       \_ -> pure s3Storage
    , targetHandler @Home     \_ -> pure makeStorageHome
    ]


makeStorage :: TargetView -> Filehub (Storage Filehub)
makeStorage (TargetView target td) = do
  currentDir <- atomically do
    cd <- readTVar td.currentDir
    newTVar cd
  makeStorage' target currentDir


makeStorageForTarget :: SessionId -> AnyTarget -> Filehub (Storage Filehub)
makeStorageForTarget sessionId target = do
  env <- ask
  makeStorage =<< withSession sessionId \s -> getTarget env s target


makeStorageForTargetId :: SessionId -> TargetId -> Filehub (Storage Filehub)
makeStorageForTargetId sessionId targetId = do
  env <- ask
  TargetView target td <- withSession sessionId \s -> getTarget env s targetId
  makeStorage' target td.currentDir


makeStorageAt :: AnyTarget -> AbsPath -> Filehub (Storage Filehub)
makeStorageAt target dir = do
  currentDir <- newTVarIO dir
  makeStorage' target currentDir
