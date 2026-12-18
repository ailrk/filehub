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
-- because noodleos is a hypertext based, the server takes more responsibilities.
--
-- === Targets
-- noodleOS supports multiple targets. A browser session can focus on one target at a
-- time. Target specific session data are stored in a list so the state is preserved
-- when the user navigate different targets.
--
-- === Authentication
-- `Session` itself has no concept of user identity, it handles user login through the
-- `authId` field. if a user logged in to the system, the authId field will be set, and
-- the user information can be found by lookuping up `ActiveUsers`.
module NoodleOS.Session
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
  , pluginJsFiles
  , endSessionsOf
  , requireAdmin
  , requireUser
  , isHome
  , pruneStored
  )
  where

import NoodleOS.Prelude
import NoodleOS.Freshness qualified as Freshness
import UnliftIO.Exception (tryAny)
import Control.Concurrent.STM (throwSTM)
import Control.Monad ((>=>))
import Control.Monad.Reader (MonadReader(..), asks)
import Data.ClientPath (AbsPath(..), ClientPath, Root(..), fromClientPath, withinRoot)
import Data.File (FileInfo)
import Data.Monoid (Sum(..))
import Data.UUID.V4 qualified as UUID
import NoodleOS.Display qualified as Display
import NoodleOS.Error (Error'(..), NoodleOSError(..))
import NoodleOS.Monad (NoodleOS)
import NoodleOS.Session.Types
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
import NoodleOS.Backend (targetRoot, targetStorage)
import NoodleOS.Storage (Storage(..))
import NoodleOS.Storage.File qualified as File   -- parentWithinRoot: see fromClientPathChecked
import NoodleOS.Types (Display(..), Env(..), SortFileBy(..))
import Prelude hiding (read, readFile, writeFile)
import NoodleOS.Target.Types (AnyTarget(..), HasTargetId(..), Home, TargetId, handleTarget, targetHandler)
import NoodleOS.Notification.Notifier (newNotifier)
import NoodleOS.ActiveUser qualified as ActiveUser
import NoodleOS.Access (Access(..), denied, guardStorage, isAdmin)
import NoodleOS.Room qualified as Room
import NoodleOS.Env qualified as Env
import NoodleOS.UsersPlugin (usersPluginFile)
import NoodleOS.Plugin (PluginJsFile)
import NoodleOS.Auth.Types (AuthId, authIdKey)
import NoodleOS.Session.Persist qualified as Persist
import NoodleOS.Store (Collection(..), allDocs, getDoc)
import Log (runLogT, logAttention_, LogLevel(..))


--------------------------------------------------------------------------------
-- Session creation & pool management

createSession :: NoodleOS Session
createSession = do
  ts            <- asks (.targets) >>= readTVarIO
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
    , locale            = locale
    , oidcFlow          = Nothing
    , notifications     = notifications
    , pendingTasks      = pendingTasks
    , userAgent         = Nothing
    , clientAddress     = Nothing
    , lastSeen          = current
    }


createTargets :: [(TargetId, AnyTarget)] -> NoodleOS (Map TargetId TargetSessionData)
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
-- seconds, and when noodleOS stops. A session no one is logged in to isn't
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
restoreSession :: SessionId -> NoodleOS Bool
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


newSession :: NoodleOS Session
newSession = do
  p       <- asks (.sessionPool)
  session <- createSession
  atomically do
    modifyTVar p.pool (map_insert session.sessionId session)
  pure session


extendSession :: SessionId -> NoodleOS ()
extendSession sessionId = do
  duration <- asks (.sessionDuration)
  p        <- asks (.sessionPool)
  now      <- liftIO time_now
  let up = maybe Nothing \session -> Just session { expireDate = duration `time_add` now, lastSeen = now }
  atomically do
    modifyTVar p.pool (map_alter up sessionId)


-- | Gone at once, from the store too: a logout mustn't wait for a flush.
deleteSession :: SessionId -> NoodleOS ()
deleteSession sessionId = do
  p <- asks (.sessionPool)
  atomically do
    modifyTVar p.pool (map_delete sessionId)
    modifyTVar p.written (map_delete sessionId)
  liftIO (p.store.delete (sessionKey sessionId))


-- | Get a session.
-- This function returns a `Session` directly, if it fails, we throw an noodleOS
-- error.
--
-- The reason we don't return an Either or Maybe is because `getSession` is expected
-- to succeed in almost all call sites. The only place that needs to handle
-- `InvalidSession` is in the wai middleware. Once we pass the middleware
-- check, a session with sessionId should alway exist. If not, it's an
-- unrecoverable exception and there's not much to do about it.
getSession :: SessionId -> NoodleOS (STM Session)
getSession sessionId = do
  pool <- asks (.sessionPool.pool)
  pure do
    m <- readTVar pool
    case map_lookup sessionId m of
      Just session -> pure session
      Nothing -> do
        throwSTM (NoodleOSError InvalidSession "Invalid session")


withSession_ :: SessionId -> (Session -> STM (Session, a)) -> NoodleOS a
withSession_ sessionId f = do
  pool <- asks (.sessionPool.pool)
  getSTM <- getSession sessionId
  atomically do
    s <- getSTM
    (s1, o) <- f s
    let up = maybe Nothing \_ -> Just s1
    modifyTVar pool (map_alter up sessionId)
    pure o


withSession :: SessionId -> (Session -> STM a) -> NoodleOS a
withSession sessionId f = withSession_ sessionId (\s -> f s >>= \a -> pure (s, a))


modifySession :: SessionId -> (Session -> STM Session) -> NoodleOS ()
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


clearSelectedAllTargets :: SessionId -> NoodleOS ()
clearSelectedAllTargets sessionId = withSession sessionId \s -> do
  for_ s.targets \t -> do
    modifyTVar t.selected (const NoSelection)


clearCopyState :: SessionId -> NoodleOS ()
clearCopyState sessionId = modifySession sessionId \s -> pure s { copyState = NoCopyPaste }


selectFiles :: SessionId -> TargetId -> [ClientPath] -> NoodleOS ()
selectFiles = copyOrCutFiles Paste


cutFiles :: SessionId -> TargetId -> [ClientPath] -> NoodleOS ()
cutFiles = copyOrCutFiles Cut


copyOrCutFiles
  :: ([(AnyTarget, [FileInfo])] -> CopyState)
  -> SessionId -> TargetId -> [ClientPath] -> NoodleOS ()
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
-- whenever it reads, writes, lists or enters it; see the filesystem backend's storage (NoodleOS.Backend.File).
fromClientPathChecked :: Root -> ClientPath -> NoodleOS AbsPath
fromClientPathChecked root@(Root (AbsPath r)) cp = do
  let path@(AbsPath p) = fromClientPath root cp
  unless (withinRoot root path) escapesRoot
  when (trimSlash r `notElem` ["", "/"] && trimSlash p /= trimSlash r) do
    ok <- File.parentWithinRoot root path
    unless ok escapesRoot
  pure path
  where
    escapesRoot = throwIO (NoodleOSError InvalidPath "path escapes configured root")
    -- "/a/b/" is "/a/b"; "/" stays "/".
    trimSlash x = case reverse (dropWhile (== '/') (reverse x)) of
      "" | not (null x) -> "/"
      t                 -> t


getTarget :: HasTargetId t => Env -> Session -> t -> STM TargetView
getTarget env s t = do
  targets <- readTVar env.targets
  let targetId = getTargetId t
  case (,) <$> lookup targetId targets <*> map_lookup targetId s.targets of
    Just (target, targetData) -> TargetView target <$> withAccess env s target targetData
    Nothing                   -> throwSTM (NoodleOSError InvalidSession "Invalid session")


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
  views   <- for [ (target, td) | (targetId, target) <- targets, Just td <- [map_lookup targetId s.targets] ] \(target, td) ->
    TargetView target <$> withAccess env s target td
  -- A target the user holds no grant in isn't shown at all.
  pure [ v | v@(TargetView target td) <- views, td.access /= Only [] || isHome target ]


-- | The session's access to a target, put in its view.
withAccess :: Env -> Session -> AnyTarget -> TargetSessionData -> STM TargetSessionData
withAccess env s target td
  | isHome target = pure td { access = Everything }
  | otherwise     = (\access -> td { access }) <$> Room.accessOf env s.authId (getTargetId target) (targetRoot target)


isHome :: AnyTarget -> Bool
isHome target = isJust (handleTarget target [ targetHandler @Home \_ -> () ])


-- | Log a user out everywhere: their sessions go, from the state file too.
endSessionsOf :: AuthId -> NoodleOS ()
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
sessionIsAdmin :: SessionId -> NoodleOS Bool
sessionIsAdmin sessionId = do
  env <- ask
  withSession sessionId \s -> do
    users <- readTVar env.users
    pure (isAdmin (Env.hasNoLogin env) users s.authId)


-- | The JS plugins a page loads: the ones added, and where there are logins
-- the built-in Users tool.
pluginJsFiles :: NoodleOS [PluginJsFile]
pluginJsFiles = do
  env   <- ask
  files <- Env.allPluginJsFiles env
  pure (files <> [ usersPluginFile | not (Env.hasNoLogin env) ])


-- | Who the session is: only someone signed in goes on.
requireUser :: SessionId -> NoodleOS AuthId
requireUser sessionId = withSession sessionId (pure . (.authId)) >>= maybe (denied "do this: sign in first") pure


-- | Only an admin goes on.
requireAdmin :: SessionId -> NoodleOS ()
requireAdmin sessionId = do
  admin <- sessionIsAdmin sessionId
  unless admin (denied "do this: it needs an admin")


-- | Where a request that names no target lands: the first target the session
-- sees, in the sidebar's order (Home is always there, and first). A session
-- that sees none, as before login where there is no Home, gets the first there is.
firstTargetId :: SessionId -> NoodleOS TargetId
firstTargetId sessionId = do
  env <- ask
  withSession sessionId \s -> do
    seen <- map (\(TargetView target _) -> getTargetId target) <$> getTargetViews env s
    case seen <> map_keys s.targets of
      targetId : _ -> pure targetId
      []           -> throwSTM (NoodleOSError InvalidSession "Invalid session")


makeStorageHome :: Storage NoodleOS
makeStorageHome =
  Storage
    { get         = \_ -> throwIO (NoodleOSError TargetError "Home target is read-only")
    , readStream  = \_ _ _ -> throwIO (NoodleOSError TargetError "Home target is read-only")
    , ls          = \_ -> pure []
    , isDirectory = \_ -> pure False
    , resolve     = pure
    , doesExist   = \_ -> pure False
    , write       = \_ -> throwIO (NoodleOSError TargetError "Home target is read-only")
    , mv          = \_ -> throwIO (NoodleOSError TargetError "Home target is read-only")
    , copyLink    = \_ _ -> throwIO (NoodleOSError TargetError "Home target is read-only")
    , rename      = \_ _ -> throwIO (NoodleOSError TargetError "Home target is read-only")
    , delete      = \_ -> throwIO (NoodleOSError TargetError "Home target is read-only")
    , new         = \_ -> throwIO (NoodleOSError TargetError "Home target is read-only")
    , newFolder   = \_ -> throwIO (NoodleOSError TargetError "Home target is read-only")
    , download    = \_ -> throwIO (NoodleOSError TargetError "Home target is read-only")
    }


-- | A target's storage. Storage has no state, so any handle on a target is
-- as good as another; where a session is lives in its TargetSessionData.
targetStorageOf :: AnyTarget -> NoodleOS (Storage NoodleOS)
targetStorageOf target =
  case targetStorage target of
    Just storage -> pure storage
    Nothing
      | isJust (handleTarget target [ targetHandler @Home \_ -> () ]) -> pure makeStorageHome
      | otherwise -> throwIO (NoodleOSError TargetError "Invalid target")


-- | A target's storage as a session may use it: only what its user's grants
-- allow gets through (NoodleOS.Access).
makeStorage :: TargetView -> NoodleOS (Storage NoodleOS)
makeStorage (TargetView target td) = do
  env <- ask
  -- Every folder listed is noted (NoodleOS.Freshness), whole: before any of
  -- it is held back from this session. (Not being able to note it isn't a
  -- reason to fail the listing.)
  let noting storage
        | isHome target = storage
        | otherwise     = storage { ls = \dir -> do
            files <- storage.ls dir
            void (liftIO (tryAny (Freshness.noted env (getTargetId target) dir files)))
            pure files }
  guardStorage td.access . noting <$> targetStorageOf target


makeStorageForTarget :: SessionId -> AnyTarget -> NoodleOS (Storage NoodleOS)
makeStorageForTarget sessionId target = do
  env <- ask
  withSession sessionId (\s -> getTarget env s target) >>= makeStorage


makeStorageForTargetId :: SessionId -> TargetId -> NoodleOS (Storage NoodleOS)
makeStorageForTargetId sessionId targetId = do
  env <- ask
  withSession sessionId (\s -> getTarget env s targetId) >>= makeStorage


-- | What's in the folder the session is in, on this target.
lsCurrentDir :: TargetView -> NoodleOS [FileInfo]
lsCurrentDir tv@(TargetView _ td) = do
  storage <- makeStorage tv
  storage.ls =<< readTVarIO td.currentDir


-- | Go into a folder: it becomes the session's current folder on the target.
changeDir :: TargetView -> AbsPath -> NoodleOS ()
changeDir tv@(TargetView _ td) dir = do
  storage <- makeStorage tv
  isDir   <- storage.isDirectory dir
  unless isDir do
    throwIO (NoodleOSError InvalidDir "Can't enter, not a directory")
  atomically do writeTVar td.currentDir dir
