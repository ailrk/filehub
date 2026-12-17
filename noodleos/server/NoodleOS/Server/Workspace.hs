module NoodleOS.Server.Workspace (getWorkspaceState, putWorkspaceState) where

import NoodleOS.Store (Store(..), Collection(..), CollectionName(Workspaces))
import NoodleOS.Auth.Types (authIdKey)
import NoodleOS.Prelude
import NoodleOS.Notification.Notifier qualified as Notifier
import Data.Aeson qualified as Aeson
import Data.Aeson ((.=))
import NoodleOS.Env (Env(..))
import NoodleOS.Error (NoodleOSError(..))
import NoodleOS.Handler (ConfirmLogin)
import NoodleOS.Monad (NoodleOS)
import NoodleOS.Notification.Types (Notification(..))
import NoodleOS.Session (SessionId, Session(..), withSession)
import NoodleOS.WorkspaceDoc (mergeStored)
import Control.Monad.Reader (ask, asks)
import NoodleOS.Desktop (documentFor, sessionsOn)
import Servant (err403, err409, errBody)


-- | The workspace document of the session's user: their own, or the shared
-- desktop's they're on (NoodleOS.Desktop). `doc` names which, so a browser
-- keeps each apart.
getWorkspaceState :: SessionId -> ConfirmLogin -> NoodleOS Aeson.Value
getWorkspaceState sessionId _ = do
  s <- withSession sessionId pure
  case s.authId of
    Nothing  -> throwIO (HTTPError err403 { errBody = "login required for workspace sync" })
    Just aid -> do
      document <- documentFor aid
      wsStates <- asks (.workspaceStates)
      mEntry   <- atomically $ map_lookup document <$> readTVar wsStates
      pure $ case mEntry of
        Nothing          -> Aeson.object ["doc" .= authIdKey document, "serverVersion" .= (0 :: Int), "state" .= Aeson.Null]
        Just (ver, body) -> Aeson.object ["doc" .= authIdKey document, "serverVersion" .= ver,        "state" .= body]


-- | Merge the pushed doc into the stored one (see "NoodleOS.WorkspaceDoc"),
-- send the result to everyone else who has the document open, and answer
-- with it, so the sender also learns anything it was missing.
--
-- `doc` is the document the browser thinks it's pushing to. If the user has
-- been moved to another since the page loaded, the push is refused (409):
-- one desktop's windows must not be merged into another's.
putWorkspaceState :: SessionId -> ConfirmLogin -> Maybe Text -> Aeson.Value -> NoodleOS Aeson.Value
putWorkspaceState sessionId _ mDoc payload = do
  s <- withSession sessionId pure
  case s.authId of
    Nothing  -> throwIO (HTTPError err403 { errBody = "login required for workspace sync" })
    Just aid -> do
      env      <- ask
      document <- documentFor aid
      when (maybe False (/= authIdKey document) mDoc) do
        throwIO (HTTPError err409 { errBody = "this desktop is no longer yours: reload" })
      (newVer, merged) <- atomically do
        m <- readTVar env.workspaceStates
        let stored  = map_lookup document m
            oldVer  = maybe 0 fst stored
            merged' = mergeStored (snd <$> stored) payload
        writeTVar env.workspaceStates (map_insert document (oldVer + 1, merged') m)
        pure (oldVer + 1, merged')
      -- Kept in the state file too, so a restart doesn't lose it.
      liftIO $ (env.store.collection Workspaces).put (authIdKey document)
        (Aeson.object ["version" .= newVer, "state" .= merged])
      others <- filter (\o -> o.sessionId /= sessionId) <$> sessionsOn document
      for_ others \o -> atomically (Notifier.notify o.notifications (WorkspaceStateChanged newVer merged))
      pure (Aeson.object ["doc" .= authIdKey document, "serverVersion" .= newVer, "state" .= merged])
