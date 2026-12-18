module NoodleOS.Server.Workspace (getWorkspaceState, putWorkspaceState) where

import NoodleOS.Prelude
import Data.Aeson qualified as Aeson
import Data.Aeson ((.=))
import NoodleOS.Auth.Types (AuthId, authIdKey)
import NoodleOS.Error (NoodleOSError(..))
import NoodleOS.Monad (NoodleOS)
import NoodleOS.Server.Handler (ConfirmLogin)
import NoodleOS.Server.WorkspaceDoc (mergeStored)
import NoodleOS.Session (SessionId, Session(..), withSession)
import NoodleOS.Workspace qualified as Workspace
import Servant (err403, err409, errBody)


-- | The workspace document of the session's user: their own, or their
-- room's (NoodleOS.Workspace). `doc` names which, so a browser keeps each apart.
getWorkspaceState :: SessionId -> ConfirmLogin -> NoodleOS Aeson.Value
getWorkspaceState sessionId _ = do
  document         <- documentOf sessionId
  (version, state) <- Workspace.get document
  pure (answer document version (fromMaybe Aeson.Null state))


-- | Merge the pushed doc into the stored one (see "NoodleOS.Server.WorkspaceDoc"),
-- which sends the result to everyone else who has the document open, and
-- answer with it, so the sender also learns anything it was missing.
--
-- `doc` is the document the browser thinks it's pushing to. If the user has
-- been moved to another since the page loaded, the push is refused (409):
-- one desktop's windows must not be merged into another's.
putWorkspaceState :: SessionId -> ConfirmLogin -> Maybe Text -> Aeson.Value -> NoodleOS Aeson.Value
putWorkspaceState sessionId _ mDoc payload = do
  document <- documentOf sessionId
  when (maybe False (/= authIdKey document) mDoc) do
    throwIO (HTTPError err409 { errBody = "this desktop is no longer yours: reload" })
  (version, state) <- Workspace.change sessionId document (`mergeStored` payload)
  pure (answer document version state)


-- | The document the session's user has. There's none without a login.
documentOf :: SessionId -> NoodleOS AuthId
documentOf sessionId = do
  s <- withSession sessionId pure
  maybe (throwIO (HTTPError err403 { errBody = "login required for workspace sync" })) Workspace.documentFor s.authId


answer :: AuthId -> Int -> Aeson.Value -> Aeson.Value
answer document version state = Aeson.object [ "doc" .= authIdKey document, "serverVersion" .= version, "state" .= state ]
