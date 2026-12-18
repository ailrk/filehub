{-# LANGUAGE NamedFieldPuns #-}
-- | Work that goes on after its request has answered: deleting, pasting,
-- moving, uploading. The page shows a notice for it while it runs, fed by
-- what the work says of its progress, and is told when it's done or failed.
--
-- A handler gives its work to `withTask` and says nothing of the rest: the
-- task is counted among the session's, started once the request has its
-- answer, and ended with a notice either way, whatever the work does.
module NoodleOS.Server.Task
  ( Task(..)
  , withTask
  ) where

import NoodleOS.Prelude
import Control.Monad.Reader (ask)
import Lucid (Html)
import UnliftIO.Exception (withException)
import NoodleOS.Monad (NoodleOS, forkNoodleOS_)
import NoodleOS.Notification.Notifier (Notifier)
import NoodleOS.Notification.Notifier qualified as Notifier
import NoodleOS.Notification.Types (Notification(..), TaskId, newTaskId)
import NoodleOS.Session (SessionId, Session(..), withSession)


-- | A task as its work sees it: what to name in its progress notices, and
-- where to send them.
data Task = Task
  { taskId        :: TaskId
  , notifications :: Notifier
  }


-- | Start a task for the session. `prepare` is the request's part: it checks
-- what it must (refusing here refuses the request, and there's no task),
-- and answers the work to do afterwards and the request's own answer.
--
-- The work runs once that answer is made. What it returns is swapped into
-- the page with the notice that it's done; if it throws, the page is told
-- it failed instead. Either way the notice ends.
withTask :: SessionId -> (Task -> NoodleOS (NoodleOS (Maybe (Html ())), a)) -> NoodleOS a
withTask sessionId prepare = do
  env    <- ask
  taskId <- newTaskId
  (pending, notifications) <- withSession sessionId \s -> pure (s.pendingTasks, s.notifications)
  atomically (modifyTVar' pending (set_insert taskId))
  let say = atomically . Notifier.notify notifications
      -- A task that never ran, or failed, is no longer one the session waits for.
      over = atomically (modifyTVar' pending (set_delete taskId))
  (work, answer) <- prepare Task { taskId, notifications } `onException` over
  forkNoodleOS_ env do
    done <- work `withException` \(_ :: SomeException) -> over >> say TaskFailed { taskId, htmxResponse = Nothing }
    say TaskCompleted { taskId, htmxResponse = done }
  pure answer
