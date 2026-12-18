{-# LANGUAGE NamedFieldPuns #-}
-- | Rooms. Everyone has a room of their own: their desktop (their workspace
-- document: windows, Home links, workspaces), showing what they themselves
-- may see. With no grants that's an empty room.
--
-- An admin makes rooms to share, says what each grants, and adds people to
-- them. Whoever was added may go there, and back to their own, as they like.
-- Those in a room have its desktop, the same for all of them, and may do
-- what it grants besides what they may do anyway. Admins go where they like.
--
-- The rooms, and where everyone is, are kept in the state file. A room's
-- document is kept where personal ones are, under an id made from its name.
module NoodleOS.Room
  ( loadRooms
  , loadOccupants
  , roomName
  , saveRoom
  , removeRoom
  , add
  , remove
  , forget
  , moveTo
  , accessOf
  , documentOf
  , roomDocument
  , documentFor
  , sessionsOn
  ) where

import NoodleOS.Prelude
import Control.Monad.Reader (ask)
import Data.Aeson (Value(..), object, (.=), (.:), (.:?), withObject)
import Data.Aeson.Types (parseMaybe)
import Data.ClientPath (Root)
import NoodleOS.Access (Access, Grant, accessFor)
import NoodleOS.Auth.Types (AuthId, authIdFromKey, authIdFromText, authIdKey)
import NoodleOS.Env (hasNoLogin)
import NoodleOS.Monad (NoodleOS)
import NoodleOS.Notification.Notifier qualified as Notifier
import NoodleOS.Notification.Types (Notification(..))
import NoodleOS.Room.Types (Room(..))
import NoodleOS.Session.Types (Pool(..), Session(..))
import NoodleOS.Store (Collection(..), Store(..), CollectionName(Rooms, RoomOccupants, Workspaces))
import NoodleOS.Types (Env(..))
import NoodleOS.Target.Types (TargetId)


-- | The rooms there are to share.
loadRooms :: Collection -> IO (Map Text Room)
loadRooms c = do
  rows <- c.list
  pure (map_fromList [ (name, room) | (name, v) <- rows, Just room <- [parseMaybe parse v] ])
  where
    parse = withObject "room" \o -> do
      grants <- o .: "grants"
      keys   <- fromMaybe [] <$> o .:? "members"
      pure Room { grants, members = set_fromList (mapMaybe authIdFromKey keys) }


-- | Who is in which room now. Whoever isn't here is in their own.
loadOccupants :: Collection -> IO (Map AuthId Text)
loadOccupants c = do
  rows <- c.list
  pure (map_fromList [ (aid, name) | (k, String name) <- rows, Just aid <- [authIdFromKey k] ])


-- | A room's name as it's kept: trimmed, not empty, not too long.
roomName :: Text -> Maybe Text
roomName raw = let name = txt_strip raw in if txt_null name || txt_length name > 64 then Nothing else Just name


-- | Make or change a room, in memory and in the state file. Nothing: there
-- was none, and `f` made none.
alter :: Text -> (Maybe Room -> Maybe Room) -> NoodleOS (Maybe Room)
alter name f = do
  env  <- ask
  room <- atomically do
    modifyTVar' env.rooms (map_alter f name)
    map_lookup name <$> readTVar env.rooms
  for_ room \r -> liftIO $ (env.store.collection Rooms).put name
    (object [ "grants" .= r.grants, "members" .= map authIdKey (set_toList r.members) ])
  pure room


-- | Change a room that's there. False: there's no such room.
change :: Text -> (Room -> Room) -> NoodleOS Bool
change name f = isJust <$> alter name (fmap f)


-- | Make a room, or change what one grants. Those in it have the new grants at once.
saveRoom :: Text -> [Grant] -> NoodleOS ()
saveRoom name grants = void (alter name (Just . maybe Room { grants, members = set_empty } (\r -> r { grants })))


-- | A room goes with what was on it. Everyone in it is back in their own.
removeRoom :: Text -> NoodleOS ()
removeRoom name = do
  env <- ask
  inside <- atomically do
    modifyTVar' env.rooms (map_delete name)
    modifyTVar' env.workspaceStates (map_delete (roomDocument name))
    map_keys . map_filter (== name) <$> readTVar env.roomOccupants
  for_ inside (`moveTo` Nothing)
  liftIO do
    (env.store.collection Rooms).delete name
    (env.store.collection Workspaces).delete (authIdKey (roomDocument name))


-- | Add someone to a room: they may go there now. False: there's no such room.
add :: Text -> AuthId -> NoodleOS Bool
add name aid = change name \r -> r { members = set_insert aid r.members }


-- | Take someone out of a room. If they're in it, they're back in their own.
remove :: Text -> AuthId -> NoodleOS Bool
remove name aid = do
  env   <- ask
  found <- without aid name
  there <- (== Just name) . map_lookup aid <$> readTVarIO env.roomOccupants
  when there (moveTo aid Nothing)
  pure found


-- | Someone is no longer a user: out of every room.
forget :: AuthId -> NoodleOS ()
forget aid = do
  env   <- ask
  rooms <- readTVarIO env.rooms
  for_ (map_keys (map_filter (set_member aid . (.members)) rooms)) (without aid)
  moveTo aid Nothing


without :: AuthId -> Text -> NoodleOS Bool
without aid name = change name \r -> r { members = set_delete aid r.members }


-- | Put a user in a room, or (Nothing) back in their own. Their open tabs
-- are told, and load the other document.
moveTo :: AuthId -> Maybe Text -> NoodleOS ()
moveTo aid room = do
  env <- ask
  atomically (modifyTVar' env.roomOccupants (maybe (map_delete aid) (map_insert aid) room))
  liftIO $ case room of
    Just name -> (env.store.collection RoomOccupants).put (authIdKey aid) (String name)
    Nothing   -> (env.store.collection RoomOccupants).delete (authIdKey aid)
  sessions <- readTVarIO env.sessionPool.pool
  for_ [ s | s <- map_elems sessions, s.authId == Just aid ] \s ->
    atomically (Notifier.notify s.notifications WorkspaceMoved)


-- | What someone may do in a target: by their own grants, and those of the room they're in.
accessOf :: Env -> Maybe AuthId -> TargetId -> Root -> STM Access
accessOf env mAuth tid root = do
  users     <- readTVar env.users
  rooms     <- readTVar env.rooms
  occupants <- readTVar env.roomOccupants
  let shared = maybe [] (.grants) (mAuth >>= (`map_lookup` occupants) >>= (`map_lookup` rooms))
  pure (accessFor (hasNoLogin env) users shared mAuth tid root)


-- | Whose workspace document a user has: that of the room they're in, or their own.
documentOf :: Map AuthId Text -> AuthId -> AuthId
documentOf occupants aid = maybe aid roomDocument (map_lookup aid occupants)


-- | A room's workspace document. The prefix is from when rooms were called
-- shared desktops: it stays, or the rooms there are would lose their documents.
roomDocument :: Text -> AuthId
roomDocument name = authIdFromText ("desktop:" <> name)


documentFor :: AuthId -> NoodleOS AuthId
documentFor aid = do
  env <- ask
  (`documentOf` aid) <$> readTVarIO env.roomOccupants


-- | The sessions open on a document: of everyone who has it.
sessionsOn :: AuthId -> NoodleOS [Session]
sessionsOn document = do
  env       <- ask
  occupants <- readTVarIO env.roomOccupants
  sessions  <- readTVarIO env.sessionPool.pool
  pure [ s | s <- map_elems sessions, Just aid <- [s.authId], documentOf occupants aid == document ]
