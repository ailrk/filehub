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
  , targetStorageOf
  , lsCurrentDir
  , changeDir
  , fromClientPathChecked
  , sweepPool
  , flushSessions
  , restoreSession
  , sessionIsAdmin
  , pluginJsFilesFor
  , endSessionsOf
  , requireAdmin
  , isHome
  , pruneStored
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
  , sessionKey
  , TargetSessionData(..)
  , TargetView(..)
  )
import Filehub.Backend (targetRoot, targetStorage)
import Filehub.Storage (Storage(..))
import Filehub.Storage.File qualified as File   -- parentWithinRoot: see fromClientPathChecked
import Filehub.Types (Display(..), Env(..), SortFileBy(..))
import Prelude hiding (read, readFile, writeFile)
import Target.Types (AnyTarget(..), HasTargetId(..), Home, TargetId, handleTarget, targetHandler)
import Filehub.Notification.Notifier (newNotifier)
import Filehub.ActiveUser qualified as ActiveUser
import Filehub.Access (Access(..), Users, accessFor, denied, guardStorage, isAdmin)
import Filehub.Env qualified as Env
import Filehub.AdminPlugin (adminPluginFile)
import Filehub.Plugin (PluginJsFile)
import Filehub.Auth.Types (AuthId, authIdKey)
import Filehub.Session.Persist qualified as Persist
import Filehub.Store (Collection(..), allDocs, getDoc)
import Log (runLogT, logAttention_, LogLevel(..))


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
    atomically do writeTVar td.currentDir (coerce (targetRoot t))   -- a session starts at the root
    pure (tid, td)
  pure $ map_fromList tds
  where
    mkDef = do
      currentDir   <- newTVarIO (AbsPath "")
      sortedFileBy <- newTVarIO ByModifiedDown
      selected     <- newTVarIO NoSelection
      pure TargetSessionData { currentDir = currentDir, sortedFileBy = sortedFileBy, selected = selected, access = Only [] }


newPool :: MonadIO m => Collection -> m Pool
newPool store = Pool <$> newTVarIO map_empty <*> newTVarIO map_empty <*> pure store


-- | Write the logged-in sessions that changed since they were last written,
-- and delete the ones that are gone (expired, logged out). Runs every few
-- seconds, and when Filehub stops. A session no one is logged in to isn't
-- kept: every visitor without a cookie makes one, bots included.
flushSessions :: Pool -> IO ()
flushSessions p = do
  (live, before) <- atomically $ (,) <$> (readTVar p.pool >>= traverse Persist.snapshot . map_filter (isJust . (.authId))) <*> readTVar p.written
  for_ (map_toList live) \(sid, v) ->
    when (map_lookup sid before /= Just v) (p.store.put (sessionKey sid) v)
  for_ (map_keys before) \sid ->
    unless (map_member sid live) (p.store.delete (sessionKey sid))
  atomically $ writeTVar p.written live


-- | Back from the store, a session from before a restart; False if there's
-- none, or it expired.
restoreSession :: SessionId -> Filehub Bool
restoreSession sid = do
  p   <- asks (.sessionPool)
  now <- liftIO time_now
  env <- ask
  stored <- liftIO $ getDoc (\t -> runLogT "state" env.logger LogAttention (logAttention_ t)) p.store (sessionKey sid)
  case stored of
    Just st | now <= st.expireDate -> do
      fresh <- createSession
      s0 <- atomically (Persist.restore st fresh { sessionId = sid })
      -- Logged in: the user comes back with it (or, gone from the store, it's logged out).
      known <- maybe (pure False) (\aid -> ActiveUser.restoreSession aid sid) s0.authId
      let s = if known then s0 else s0 { authId = Nothing }
      atomically do
        snap <- Persist.snapshot s
        modifyTVar p.pool (map_insert sid s)
        modifyTVar p.written (map_insert sid snap)
      pure True
    _ -> pure False


-- | Drop expired sessions from the store, and users no kept session is of.
pruneStored :: Collection -> Collection -> IO ()
pruneStored sessions users = do
  now <- time_now
  kept <- allDocs (\_ -> pure ()) sessions
  aliveUsers <- fmap catMaybes $ for kept \(k, st :: Persist.StoredSession) ->
    if st.expireDate < now then sessions.delete k >> pure Nothing else pure st.authId
  us <- users.list
  for_ us \(k, _) -> unless (any (\aid -> authIdKey aid == k) aliveUsers) (users.delete k)


-- | Expired sessions go, from their users too.
sweepPool :: Pool -> ActiveUser.Pool -> IO ()
sweepPool p users = do
  now <- time_now
  expired <- atomically do
    (alive, gone) <- map_partition (\s -> now <= s.expireDate) <$> readTVar p.pool
    writeTVar p.pool alive
    pure (map_elems gone)
  for_ expired \s -> for_ s.authId \aid -> ActiveUser.removeSessionFrom users aid s.sessionId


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


-- | Gone at once, from the store too: a logout mustn't wait for a flush.
deleteSession :: SessionId -> Filehub ()
deleteSession sessionId = do
  p <- asks (.sessionPool)
  atomically do
    modifyTVar p.pool (map_delete sessionId)
    modifyTVar p.written (map_delete sessionId)
  liftIO (p.store.delete (sessionKey sessionId))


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
  pool <- asks (.sessionPool.pool)
  pure do
    m <- readTVar pool
    case map_lookup sessionId m of
      Just session -> pure session
      Nothing -> do
        throwSTM (FilehubError InvalidSession "Invalid session")


withSession_ :: SessionId -> (Session -> STM (Session, a)) -> Filehub a
withSession_ sessionId f = do
  pool <- asks (.sessionPool.pool)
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
    pure (t, targetRoot t)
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
-- whenever it reads, writes, lists or enters it; see the filesystem backend's storage (Filehub.Backend.File).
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
  users   <- readTVar env.users
  let targetId    = getTargetId t
      mTargetView = do
        targetSessionData <- map_lookup targetId s.targets
        target            <- lookup targetId targets
        pure (TargetView target (withAccess env users s target targetSessionData))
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
  TargetView t _ <- getTarget env s targetId
  pure (targetRoot t)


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
  users   <- readTVar env.users
  let tvs = flip mapMaybe targets \(targetId, target) ->
              case map_lookup targetId s.targets of
                Just targetData ->
                  let td = withAccess env users s target targetData
                  -- A target the user holds no grant in isn't shown at all.
                  in if td.access == Only [] && not (isHome target) then Nothing else pure (TargetView target td)
                Nothing         -> Nothing
  pure tvs


-- | The session's access to a target, put in its view.
withAccess :: Env -> Users -> Session -> AnyTarget -> TargetSessionData -> TargetSessionData
withAccess env users s target td =
  td { access = if isHome target then Everything
                else accessFor (Env.hasNoLogin env) env.configAdmins users s.authId (getTargetId target) (targetRoot target) }


isHome :: AnyTarget -> Bool
isHome target = isJust (handleTarget target [ targetHandler @Home \_ -> () ])


-- | Log a user out everywhere: their sessions go, from the state file too.
endSessionsOf :: AuthId -> Filehub ()
endSessionsOf aid = do
  p <- asks (.sessionPool)
  theirs <- atomically (map_keys . map_filter (\s -> s.authId == Just aid) <$> readTVar p.pool)
  for_ theirs \sid -> do
    ActiveUser.removeSession aid sid
    deleteSession sid
  -- Any kept from before a restart, not yet back in memory.
  users <- asks (.activeUsers)
  liftIO (users.store.delete (authIdKey aid))


-- | Is the session's user an admin?
sessionIsAdmin :: SessionId -> Filehub Bool
sessionIsAdmin sessionId = do
  env <- ask
  withSession sessionId \s -> do
    users <- readTVar env.users
    pure (isAdmin (Env.hasNoLogin env) env.configAdmins users s.authId)


-- | The JS plugins a session's page loads: everyone's, and for an admin (where
-- there are logins at all) the built-in admin plugin.
pluginJsFilesFor :: SessionId -> Filehub [PluginJsFile]
pluginJsFilesFor sessionId = do
  env   <- ask
  files <- Env.allPluginJsFiles env
  admin <- sessionIsAdmin sessionId
  pure (files <> [ adminPluginFile | admin && not (Env.hasNoLogin env) ])


-- | Only an admin goes on.
requireAdmin :: SessionId -> Filehub ()
requireAdmin sessionId = do
  admin <- sessionIsAdmin sessionId
  unless admin (denied "do this: it needs an admin")


-- | The first target in the session, used as a fallback when no target is provided.
firstTargetId :: Session -> TargetId
firstTargetId s = fst . head . map_toList $ s.targets


makeStorageDummy :: [(AbsPath, FileWithContent)] -> Storage Filehub
makeStorageDummy mockFS =
  Storage
    { get = \path -> case lookup path mockFS of
        Just res -> pure (extractFileInfo res)
        Nothing  -> error "storge dummy: get"

    , readStream = \file _ _ ->
        case lookup file.path mockFS of
          Just (File { content = FileContentRaw bytes }) -> pure (yield bytes)
          _                                              -> error "storage dummy: readStream"

    , ls = \case
        AbsPath "/" -> pure $ fmap (extractFileInfo . snd) mockFS
        path        -> case lookup path mockFS of
                         Just (File { content = FileContentDir dir }) -> pure $ fmap extractFileInfo dir
                         _                                            -> pure []


    , isDirectory = \path ->
        case lookup path mockFS of
          Just (File { content = FileContentDir _ }) -> pure True
          _                                          -> pure False

    , resolve = pure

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
    , download    = error "not implemented"
    }


makeStorageHome :: Storage Filehub
makeStorageHome =
  Storage
    { get         = \_ -> throwIO (FilehubError TargetError "Home target is read-only")
    , readStream  = \_ _ _ -> throwIO (FilehubError TargetError "Home target is read-only")
    , ls          = \_ -> pure []
    , isDirectory = \_ -> pure False
    , resolve     = pure
    , doesExist   = \_ -> pure False
    , write       = \_ -> throwIO (FilehubError TargetError "Home target is read-only")
    , mv          = \_ -> throwIO (FilehubError TargetError "Home target is read-only")
    , copyLink    = \_ _ -> throwIO (FilehubError TargetError "Home target is read-only")
    , rename      = \_ _ -> throwIO (FilehubError TargetError "Home target is read-only")
    , delete      = \_ -> throwIO (FilehubError TargetError "Home target is read-only")
    , new         = \_ -> throwIO (FilehubError TargetError "Home target is read-only")
    , newFolder   = \_ -> throwIO (FilehubError TargetError "Home target is read-only")
    , download    = \_ -> throwIO (FilehubError TargetError "Home target is read-only")
    }


-- | A target's storage. Storage has no state, so any handle on a target is
-- as good as another; where a session is lives in its TargetSessionData.
targetStorageOf :: AnyTarget -> Filehub (Storage Filehub)
targetStorageOf target =
  case targetStorage target of
    Just storage -> pure storage
    Nothing
      | isJust (handleTarget target [ targetHandler @Home \_ -> () ]) -> pure makeStorageHome
      | otherwise -> throwIO (FilehubError TargetError "Invalid target")


-- | A target's storage as a session may use it: only what its user's grants
-- allow gets through (Filehub.Access).
makeStorage :: TargetView -> Filehub (Storage Filehub)
makeStorage (TargetView target td) = guardStorage td.access <$> targetStorageOf target


makeStorageForTarget :: SessionId -> AnyTarget -> Filehub (Storage Filehub)
makeStorageForTarget sessionId target = do
  env <- ask
  withSession sessionId (\s -> getTarget env s target) >>= makeStorage


makeStorageForTargetId :: SessionId -> TargetId -> Filehub (Storage Filehub)
makeStorageForTargetId sessionId targetId = do
  env <- ask
  withSession sessionId (\s -> getTarget env s targetId) >>= makeStorage


-- | What's in the folder the session is in, on this target.
lsCurrentDir :: TargetView -> Filehub [FileInfo]
lsCurrentDir tv@(TargetView _ td) = do
  storage <- makeStorage tv
  storage.ls =<< readTVarIO td.currentDir


-- | Go into a folder: it becomes the session's current folder on the target.
changeDir :: TargetView -> AbsPath -> Filehub ()
changeDir tv@(TargetView _ td) dir = do
  storage <- makeStorage tv
  isDir   <- storage.isDirectory dir
  unless isDir do
    throwIO (FilehubError InvalidDir "Can't enter, not a directory")
  atomically do writeTVar td.currentDir dir
