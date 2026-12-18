-- | Desktops: the workspace documents (windows, Home links, workspaces) that
-- browsers sync. Everyone has their own, and each room has one, the same for
-- everyone in it.
--
-- This is the one place that knows how they're kept (in memory, and in the
-- state file so a restart doesn't lose them) and who has which. A change is
-- one call: merged in, kept, and sent to everyone else who has the document
-- open.
module NoodleOS.Workspace
  ( load
    -- * Whose is which
  , documentOf
  , documentFor
  , roomDocument
  , sessionsOn
    -- * A document
  , get
  , change
  , delete
  ) where

import NoodleOS.Prelude
import Control.Monad.Reader (ask)
import Data.Aeson (FromJSON(..), Value, object, withObject, (.:), (.=))
import NoodleOS.Auth.Types (AuthId, authIdFromKey, authIdFromText, authIdKey)
import NoodleOS.Monad (NoodleOS)
import NoodleOS.Notification.Notifier qualified as Notifier
import NoodleOS.Notification.Types (Notification(..))
import NoodleOS.Session.Types (Pool(..), Session(..))
import NoodleOS.Store (Collection(..), Store(..), CollectionName(Workspaces), allDocs)
import NoodleOS.Types (Env(..), SessionId)


-- | A document in the state file: { version, state }.
data Stored = Stored Int Value

instance FromJSON Stored where
  parseJSON = withObject "workspace" \o -> Stored <$> o .: "version" <*> o .: "state"


-- | The documents kept, each with its version.
load :: (Text -> IO ()) -> Collection -> IO (Map AuthId (Int, Value))
load warn c = do
  docs <- allDocs warn c
  pure (map_fromList [ (document, (version, state)) | (k, Stored version state) <- docs, Just document <- [authIdFromKey k] ])


-- | Whose workspace document a user has: that of the room they're in, or their own.
documentOf :: Map AuthId Text -> AuthId -> AuthId
documentOf occupants aid = maybe aid roomDocument (map_lookup aid occupants)


documentFor :: AuthId -> NoodleOS AuthId
documentFor aid = do
  env <- ask
  (`documentOf` aid) <$> readTVarIO env.roomOccupants


-- | A room's workspace document. The prefix is from when rooms were called
-- shared desktops: it stays, or the rooms there are would lose their documents.
roomDocument :: Text -> AuthId
roomDocument name = authIdFromText ("desktop:" <> name)


-- | The sessions open on a document: of everyone who has it.
sessionsOn :: AuthId -> NoodleOS [Session]
sessionsOn document = do
  env       <- ask
  occupants <- readTVarIO env.roomOccupants
  sessions  <- readTVarIO env.sessionPool.pool
  pure [ s | s <- map_elems sessions, Just aid <- [s.authId], documentOf occupants aid == document ]


-- | A document as it is now, with its version; none yet is version 0.
get :: AuthId -> NoodleOS (Int, Maybe Value)
get document = do
  env <- ask
  maybe (0, Nothing) (fmap Just) . map_lookup document <$> readTVarIO env.workspaceStates


-- | Change a document: `merge` is given what it is now (if there is one) and
-- answers what it becomes. The result is kept, and sent to every session
-- that has the document open but the one that made the change; it's
-- answered too, with its version.
change :: SessionId -> AuthId -> (Maybe Value -> Value) -> NoodleOS (Int, Value)
change by document merge = do
  env <- ask
  (version, state) <- atomically do
    docs <- readTVar env.workspaceStates
    let before  = map_lookup document docs
        version = maybe 0 fst before + 1
        state   = merge (snd <$> before)
    writeTVar env.workspaceStates (map_insert document (version, state) docs)
    pure (version, state)
  liftIO ((env.store.collection Workspaces).put (authIdKey document) (object [ "version" .= version, "state" .= state ]))
  others <- filter (\s -> s.sessionId /= by) <$> sessionsOn document
  for_ others \s -> atomically (Notifier.notify s.notifications (WorkspaceStateChanged version state))
  pure (version, state)


-- | A document goes, with what was on it.
delete :: AuthId -> NoodleOS ()
delete document = do
  env <- ask
  atomically (modifyTVar' env.workspaceStates (map_delete document))
  liftIO ((env.store.collection Workspaces).delete (authIdKey document))
