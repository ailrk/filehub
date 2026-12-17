module Filehub.Server.Workspace (getWorkspaceState, putWorkspaceState) where

import Filehub.Store (Store(..), Collection(..), CollectionName(Workspaces))
import Filehub.Auth.Types (authIdKey)
import Filehub.Prelude
import Filehub.Notification.Notifier qualified as Notifier
import Data.Aeson qualified as Aeson
import Data.Aeson ((.=))
import Filehub.ActiveUser qualified as ActiveUser
import Filehub.Auth.Types (AuthId)
import Filehub.Env (Env(..))
import Filehub.Error (FilehubError(..))
import Filehub.Handler (ConfirmLogin)
import Filehub.Monad (Filehub)
import Filehub.Notification.Types (Notification(..))
import Filehub.ActiveUser (ActiveUser(..))
import Filehub.Session (Pool(..), SessionId, Session(..), withSession)
import Filehub.WorkspaceDoc (mergeStored)
import Control.Monad.Reader (ask, asks)
import Servant (err403, errBody)


getWorkspaceState :: SessionId -> ConfirmLogin -> Filehub Aeson.Value
getWorkspaceState sessionId _ = do
  s <- withSession sessionId pure
  case s.authId of
    Nothing  -> throwIO (HTTPError err403 { errBody = "login required for workspace sync" })
    Just aid -> do
      wsStates <- asks (.workspaceStates)
      mEntry   <- atomically $ map_lookup aid <$> readTVar wsStates
      pure $ case mEntry of
        Nothing          -> Aeson.object ["serverVersion" .= (0 :: Int), "state" .= Aeson.Null]
        Just (ver, body) -> Aeson.object ["serverVersion" .= ver,        "state" .= body]


-- | Merge the pushed doc into the user's doc (see "Filehub.WorkspaceDoc"),
-- send the result to the user's other sessions, and answer with it, so the
-- sender also learns anything it was missing.
putWorkspaceState :: SessionId -> ConfirmLogin -> Aeson.Value -> Filehub Aeson.Value
putWorkspaceState sessionId _ payload = do
  s <- withSession sessionId pure
  case s.authId of
    Nothing  -> throwIO (HTTPError err403 { errBody = "login required for workspace sync" })
    Just aid -> do
      env <- ask
      (newVer, merged) <- atomically do
        m <- readTVar env.workspaceStates
        let stored  = map_lookup aid m
            oldVer  = maybe 0 fst stored
            merged' = mergeStored (snd <$> stored) payload
        writeTVar env.workspaceStates (map_insert aid (oldVer + 1, merged') m)
        pure (oldVer + 1, merged')
      -- Kept in the state file too, so a restart doesn't lose it.
      liftIO $ (env.store.collection Workspaces).put (authIdKey aid)
        (Aeson.object ["version" .= newVer, "state" .= merged])
      broadcastToOtherSessions sessionId aid (WorkspaceStateChanged newVer merged)
      pure (Aeson.object ["serverVersion" .= newVer, "state" .= merged])


broadcastToOtherSessions :: SessionId -> AuthId -> Notification -> Filehub ()
broadcastToOtherSessions senderSid aid notification = do
  mUser <- ActiveUser.lookupUser aid
  case mUser of
    Nothing   -> pure ()
    Just user -> do
      Pool pool <- asks (.sessionPool)
      let otherSids = filter (/= senderSid) user.sessions
      for_ otherSids \sid -> do
        mSession <- atomically $ map_lookup sid <$> readTVar pool
        for_ mSession \s ->
          atomically $ Notifier.notify s.notifications notification
