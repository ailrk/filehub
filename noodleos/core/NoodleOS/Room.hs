-- | Rooms. A user's desktop (their workspace document: windows, Home links,
-- workspaces) is their own, unless they're in a room: then it's the room's,
-- the same for everyone in it.
--
-- What's open in a room is open to everyone in it, whatever their own grants.
-- So nobody walks in: a room is made by its first member, and anyone else
-- asks, and is let in by someone already there (or put there by an admin).
-- A room lasts while someone is in it: its document goes with its last member.
--
-- Who is in which room is kept in the state file; who's asking isn't. The
-- documents are kept where personal ones are, under an id made from the
-- room's name.
module NoodleOS.Room
  ( loadRooms
  , documentOf
  , documentFor
  , sessionsOn
  , setRoom
  , askToJoin
  , forgetRequest
  , roomName
  ) where

import NoodleOS.Prelude
import Control.Monad.Reader (ask)
import Data.Aeson (Value(..))
import NoodleOS.Auth.Types (AuthId, authIdFromKey, authIdFromText, authIdKey)
import NoodleOS.Monad (NoodleOS)
import NoodleOS.Notification.Notifier qualified as Notifier
import NoodleOS.Notification.Types (Notification(..))
import NoodleOS.Session.Types (Pool(..), Session(..))
import NoodleOS.Store (Collection(..), Store(..), CollectionName(Rooms, Workspaces))
import NoodleOS.Types (Env(..))


loadRooms :: Collection -> IO (Map AuthId Text)
loadRooms c = do
  rows <- c.list
  pure (map_fromList [ (aid, name) | (k, String name) <- rows, Just aid <- [authIdFromKey k] ])


-- | Whose workspace document a user has: their room's, or their own.
documentOf :: Map AuthId Text -> AuthId -> AuthId
documentOf rooms aid = maybe aid roomDocument (map_lookup aid rooms)


-- | The prefix is from when rooms were called shared desktops: it stays, or
-- the rooms there are would lose their documents.
roomDocument :: Text -> AuthId
roomDocument name = authIdFromText ("desktop:" <> name)


documentFor :: AuthId -> NoodleOS AuthId
documentFor aid = do
  env <- ask
  (`documentOf` aid) <$> readTVarIO env.rooms


-- | The sessions open on a document: of everyone who has it.
sessionsOn :: AuthId -> NoodleOS [Session]
sessionsOn document = do
  env      <- ask
  rooms    <- readTVarIO env.rooms
  sessions <- readTVarIO env.sessionPool.pool
  pure [ s | s <- map_elems sessions, Just aid <- [s.authId], documentOf rooms aid == document ]


-- | A room's name as it's kept: trimmed, not empty, not too long.
roomName :: Text -> Maybe Text
roomName raw = let name = txt_strip raw in if txt_null name || txt_length name > 64 then Nothing else Just name


-- | Put a user in a room, or (Nothing) back on their own desktop. Their open
-- tabs are told, and load the other document. A room left empty is gone,
-- with its document and whoever was asking to join it.
setRoom :: AuthId -> Maybe Text -> NoodleOS ()
setRoom aid room = do
  env <- ask
  emptied <- atomically do
    rooms <- readTVar env.rooms
    let left   = map_lookup aid rooms
        rooms' = maybe (map_delete aid) (map_insert aid) room rooms
    writeTVar env.rooms rooms'
    modifyTVar' env.roomRequests (map_delete aid)
    case left of
      Just old | Just old /= room, old `notElem` map_elems rooms' -> do
        modifyTVar' env.roomRequests (map_filter (/= old))
        modifyTVar' env.workspaceStates (map_delete (roomDocument old))
        pure (Just old)
      _ -> pure Nothing
  liftIO do
    case room of
      Just name -> (env.store.collection Rooms).put (authIdKey aid) (String name)
      Nothing   -> (env.store.collection Rooms).delete (authIdKey aid)
    for_ emptied \old -> (env.store.collection Workspaces).delete (authIdKey (roomDocument old))
  sessions <- readTVarIO env.sessionPool.pool
  for_ [ s | s <- map_elems sessions, s.authId == Just aid ] \s ->
    atomically (Notifier.notify s.notifications WorkspaceMoved)


-- | Ask to be let into a room. One request each: a new one replaces the last.
askToJoin :: AuthId -> Text -> NoodleOS ()
askToJoin aid room = do
  env <- ask
  atomically (modifyTVar' env.roomRequests (map_insert aid room))


forgetRequest :: AuthId -> NoodleOS ()
forgetRequest aid = do
  env <- ask
  atomically (modifyTVar' env.roomRequests (map_delete aid))
