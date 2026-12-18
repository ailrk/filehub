-- | Rooms. A user's desktop (their workspace document: windows, Home links,
-- workspaces) is their own, unless they're in a room: then it's the room's,
-- the same for everyone in it.
--
-- People who work on one desktop need to see the same files, so a room
-- carries grants too: whoever is in it may do what it grants, besides what
-- they may do anyway. That makes entering one a matter of access. Admins make
-- the rooms and say what each grants; anyone else asks to join, and an admin
-- lets them in.
--
-- The rooms, and who is in which, are kept in the state file; who's asking
-- isn't. A room's document is kept where personal ones are, under an id made
-- from its name.
module NoodleOS.Room
  ( loadRooms
  , loadMembers
  , roomName
  , saveRoom
  , removeRoom
  , moveTo
  , askToJoin
  , forgetRequest
  , accessOf
  , documentOf
  , documentFor
  , sessionsOn
  ) where

import NoodleOS.Prelude
import Control.Monad.Reader (ask)
import Data.Aeson (Value(..), object, (.=), (.:), withObject)
import Data.Aeson.Types (parseMaybe)
import Data.ClientPath (Root)
import NoodleOS.Access (Access, Grant, accessFor)
import NoodleOS.Auth.Types (AuthId, authIdFromKey, authIdFromText, authIdKey)
import NoodleOS.Env (hasNoLogin)
import NoodleOS.Monad (NoodleOS)
import NoodleOS.Notification.Notifier qualified as Notifier
import NoodleOS.Notification.Types (Notification(..))
import NoodleOS.Session.Types (Pool(..), Session(..))
import NoodleOS.Store (Collection(..), Store(..), CollectionName(Rooms, RoomMembers, Workspaces))
import NoodleOS.Types (Env(..))
import Target.Types (TargetId)


-- | The rooms there are, each with what it grants.
loadRooms :: Collection -> IO (Map Text [Grant])
loadRooms c = do
  rows <- c.list
  pure (map_fromList [ (name, grants) | (name, v) <- rows, Just grants <- [parseMaybe (withObject "room" (.: "grants")) v] ])


-- | Who is in which room.
loadMembers :: Collection -> IO (Map AuthId Text)
loadMembers c = do
  rows <- c.list
  pure (map_fromList [ (aid, name) | (k, String name) <- rows, Just aid <- [authIdFromKey k] ])


-- | A room's name as it's kept: trimmed, not empty, not too long.
roomName :: Text -> Maybe Text
roomName raw = let name = txt_strip raw in if txt_null name || txt_length name > 64 then Nothing else Just name


-- | Make a room, or change what one grants. Those in it have the new grants at once.
saveRoom :: Text -> [Grant] -> NoodleOS ()
saveRoom name grants = do
  env <- ask
  atomically (modifyTVar' env.rooms (map_insert name grants))
  liftIO ((env.store.collection Rooms).put name (object [ "grants" .= grants ]))


-- | A room goes with what was on it. Everyone in it is back on their own
-- desktop, and whoever was asking to join is no longer.
removeRoom :: Text -> NoodleOS ()
removeRoom name = do
  env <- ask
  members <- atomically do
    modifyTVar' env.rooms (map_delete name)
    modifyTVar' env.roomRequests (map_filter (/= name))
    modifyTVar' env.workspaceStates (map_delete (roomDocument name))
    map_keys . map_filter (== name) <$> readTVar env.roomMembers
  for_ members (`moveTo` Nothing)
  liftIO do
    (env.store.collection Rooms).delete name
    (env.store.collection Workspaces).delete (authIdKey (roomDocument name))


-- | Put a user in a room, or (Nothing) back on their own desktop. Their open
-- tabs are told, and load the other document. Whatever they were asking for
-- is answered by this.
moveTo :: AuthId -> Maybe Text -> NoodleOS ()
moveTo aid room = do
  env <- ask
  atomically do
    modifyTVar' env.roomMembers (maybe (map_delete aid) (map_insert aid) room)
    modifyTVar' env.roomRequests (map_delete aid)
  liftIO $ case room of
    Just name -> (env.store.collection RoomMembers).put (authIdKey aid) (String name)
    Nothing   -> (env.store.collection RoomMembers).delete (authIdKey aid)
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


-- | What someone may do in a target: by their own grants, and their room's.
accessOf :: Env -> Maybe AuthId -> TargetId -> Root -> STM Access
accessOf env mAuth tid root = do
  users   <- readTVar env.users
  rooms   <- readTVar env.rooms
  members <- readTVar env.roomMembers
  let shared = fromMaybe [] (mAuth >>= (`map_lookup` members) >>= (`map_lookup` rooms))
  pure (accessFor (hasNoLogin env) users shared mAuth tid root)


-- | Whose workspace document a user has: their room's, or their own.
documentOf :: Map AuthId Text -> AuthId -> AuthId
documentOf members aid = maybe aid roomDocument (map_lookup aid members)


-- | The prefix is from when rooms were called shared desktops: it stays, or
-- the rooms there are would lose their documents.
roomDocument :: Text -> AuthId
roomDocument name = authIdFromText ("desktop:" <> name)


documentFor :: AuthId -> NoodleOS AuthId
documentFor aid = do
  env <- ask
  (`documentOf` aid) <$> readTVarIO env.roomMembers


-- | The sessions open on a document: of everyone who has it.
sessionsOn :: AuthId -> NoodleOS [Session]
sessionsOn document = do
  env      <- ask
  members  <- readTVarIO env.roomMembers
  sessions <- readTVarIO env.sessionPool.pool
  pure [ s | s <- map_elems sessions, Just aid <- [s.authId], documentOf members aid == document ]
