module Filehub.Server.Workspace (getWorkspaceState, putWorkspaceState) where

import Filehub.Prelude
import Data.Aeson qualified as Aeson
import Data.Aeson ((.=))
import Filehub.ActiveUser.Pool qualified as ActiveUser.Pool
import Filehub.Auth.Types.AuthId (AuthId)
import Filehub.Env (Env(..))
import Filehub.Error (FilehubError(..))
import Filehub.Handler (ConfirmLogin)
import Filehub.Monad (Filehub)
import Filehub.Notification.Types (Notification(..))
import Filehub.ActiveUser.Types (ActiveUser(..))
import Filehub.Session (SessionId, Session(..), withSession)
import Filehub.Session.Pool (Pool(..))
import Control.Monad.Reader (ask, asks)
import Servant (err403, errBody)
import UnliftIO.STM (writeTBQueue, readTVar, writeTVar)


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


putWorkspaceState :: SessionId -> ConfirmLogin -> Aeson.Value -> Filehub Aeson.Value
putWorkspaceState sessionId _ payload = do
  s <- withSession sessionId pure
  case s.authId of
    Nothing  -> throwIO (HTTPError err403 { errBody = "login required for workspace sync" })
    Just aid -> do
      env    <- ask
      newVer <- atomically do
        m <- readTVar env.workspaceStates
        let oldVer = maybe 0 fst (map_lookup aid m)
            newVer' = oldVer + 1
        writeTVar env.workspaceStates (map_insert aid (newVer', payload) m)
        pure newVer'
      broadcastToOtherSessions sessionId aid (WorkspaceStateChanged newVer payload)
      pure (Aeson.object ["serverVersion" .= newVer])


broadcastToOtherSessions :: SessionId -> AuthId -> Notification -> Filehub ()
broadcastToOtherSessions senderSid aid notification = do
  mUser <- ActiveUser.Pool.lookupUser aid
  case mUser of
    Nothing   -> pure ()
    Just user -> do
      Pool pool _ <- asks (.sessionPool)
      let otherSids = filter (/= senderSid) user.sessions
      for_ otherSids \sid -> do
        mSession <- atomically $ map_lookup sid <$> readTVar pool
        for_ mSession \s ->
          atomically $ writeTBQueue s.notifications notification
