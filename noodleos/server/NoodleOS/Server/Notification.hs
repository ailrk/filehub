{-# LANGUAGE NumericUnderscores #-}
module NoodleOS.Server.Notification (listen) where

import NoodleOS.Prelude
import Conduit (ConduitT, yield)
import NoodleOS.Server.Handler (ConfirmLogin)
import NoodleOS.Monad (NoodleOS)
import NoodleOS.Notification.Types (Notification(..))
import NoodleOS.Session (SessionId(..), Session(..), Pool(..), withSession)
import NoodleOS.Env (Env(..))
import NoodleOS.Auth.Types (AuthId)
import Control.Monad.Reader (asks)
import Control.Concurrent.STM (retry)
import GHC.Conc (registerDelay)
import Prelude hiding (init, readFile)
import Servant.API.EventStream (RecommendedEventSourceHeaders, recommendedEventSourceHeaders)
import UnliftIO.STM (orElse)
import NoodleOS.Notification.Notifier (Subscription, subscribe, next, drain)


type NotificationStream = ConduitT () Notification IO ()


-- | Creating a notification conduit.
--
-- Each connection (one per tab) subscribes to the session's notifications
-- (see "NoodleOS.Notification.Notifier") and gets its own copy of every
-- notification, which it handles and yields to its tab.
--
-- == Task
-- If a notification has a task id, it associates with a task that has been
-- created earlier.
--
-- The worker pool reports the progress by sending a notification to this
-- thread. We can then choose to yeild it to downtream or swallow it.
--
-- When a task is completed, a `TaskCompleted` notification will be sent. The
-- session maintains a set of pending task ids, every time we received a
-- `TaskCompleted` message we remove the task Id from the pending task set. Once
-- no task is pending, anything still unread in this connection's copy is stale
-- progress and is dropped.
--
-- As long as the tab is on, the notification conduit runs forever in the
-- background. When the browser tab is closed, the conduit will fail to yield
-- hence clean up the resource.
--
-- == Heartbeat
-- A Pong is emitted every `pingInterval` microseconds when the queue is idle.
-- This prevents reverse-proxy idle-timeout from silently dropping the
-- connection (which the browser sees as a clean close and does not reconnect).
--
-- == Session end
-- The stream holds on to the `Session` it started with, so it would happily keep
-- running after the session is reaped or logged out. On every heartbeat we check
-- the pool: if the session is gone or its login changed, the stream ends. The
-- browser reconnects, gets a 401 from the login check, and the client shows the
-- session-expired notice.
listen :: SessionId -> ConfirmLogin -> NoodleOS (RecommendedEventSourceHeaders NotificationStream)
listen sessionId _ = recommendedEventSourceHeaders <$> do
  s <- withSession sessionId pure
  pool <- asks (.sessionPool.pool)
  -- This connection's own copy of the session's notifications (one per tab).
  sub <- atomically (subscribe s.notifications)
  startStream pool s sub


startStream :: TVar (Map SessionId Session) -> Session -> Subscription -> NoodleOS NotificationStream
startStream pool s sub = withRunInIO \runInIO -> pure $ fix \loop -> do
  timer  <- liftIO $ registerDelay pingInterval
  result <- liftIO . atomically $
    (Just <$> next sub)
    `orElse`
    (readTVar timer >>= \fired -> if fired then pure Nothing else retry)
  case result of
    Nothing -> do
      alive <- liftIO . atomically $ stillLoggedIn s.sessionId s.authId <$> readTVar pool
      when alive do yield Pong >> loop
    Just n  -> join . liftIO . runInIO $ atomically (handleN n loop)
  where
    stillLoggedIn :: SessionId -> Maybe AuthId -> Map SessionId Session -> Bool
    stillLoggedIn sid aid m = maybe False (\s' -> s'.authId == aid) (map_lookup sid m)

    pingInterval = 25_000_000  -- 25 seconds

    handleN n loop = case n of
      TaskCompleted taskId _ -> do
        modifyTVar' s.pendingTasks (set_delete taskId)
        tasksRemaining <- readTVar s.pendingTasks
        if set_null tasksRemaining
           then do
             drain sub
             pure do yield n; loop
           else pure do yield n; loop
      TaskFailed _ _         -> pure do yield n; loop
      SimpleMessage _        -> pure do yield n; loop
      DeleteProgressed _ _ _ -> pure do yield n; loop
      PasteProgressed _ _ _  -> pure do yield n; loop
      MoveProgressed _ _ _   -> pure do yield n; loop
      UploadProgressed _ _ _ -> pure do yield n; loop
      WorkspaceStateChanged _ _ -> pure do yield n; loop
      PresenceChanged _         -> pure do yield n; loop
      WorkspaceMoved            -> pure do yield n; loop
      PluginsChanged            -> pure do yield n; loop
      FolderChanged _           -> pure do yield n; loop
      Pong                      -> pure do yield n; loop
