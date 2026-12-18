{-# LANGUAGE NamedFieldPuns #-}
-- | Who's here, and the rooms one may go to: what the Users tool
-- (data/users.js) shows everyone. What an admin alone may do is in
-- NoodleOS.Server.Admin.
module NoodleOS.Server.People
  ( peopleState
  , putRoom
  ) where

import NoodleOS.Prelude
import Control.Monad.Reader (ask)
import Data.Aeson (Value, object, (.=), (.:?), withObject)
import Data.Aeson.Types (parseEither)
import NoodleOS.Access (User(..), isAdmin)
import NoodleOS.Auth.Types (authIdKey)
import NoodleOS.Env (hasNoLogin)
import NoodleOS.Error (NoodleOSError(..))
import NoodleOS.Server.Handler (ConfirmLogin)
import NoodleOS.Monad (NoodleOS)
import NoodleOS.Avatar qualified as Avatar
import NoodleOS.Room qualified as Room
import NoodleOS.Workspace qualified as Workspace
import NoodleOS.Server.Presence qualified as Presence
import NoodleOS.Room.Types (Room(..))
import NoodleOS.Session (requireUser)
import NoodleOS.Server.Util (badRequest)
import NoodleOS.Session.Types (Pool(..), Session(..))
import NoodleOS.Types (Env(..), SessionId)
import Servant (err403, err404, errBody)


-- | Everyone and the room each is set to, and the rooms one may go to (for
-- an admin, all of them): who was added to each, and who has it open now. Names and rooms only: how someone
-- signs in, and what they or a room may do, is for admins.
peopleState :: SessionId -> ConfirmLogin -> NoodleOS Value
peopleState sessionId _ = do
  me  <- requireUser sessionId
  env <- ask
  now <- liftIO time_now
  (users, rooms, occupants, sessions) <- atomically $ (,,,)
    <$> readTVar env.users <*> readTVar env.rooms <*> readTVar env.roomOccupants <*> readTVar env.sessionPool.pool
  avatars <- readTVarIO env.avatars
  inside <- map_traverseWithKey (\name _ -> Presence.whoIsOn (Workspace.roomDocument name)) rooms
  let admin  = isAdmin (hasNoLogin env) users (Just me)
      keys   = map authIdKey . set_toList
      online = [ aid | s <- map_elems sessions, s.expireDate > now, Just aid <- [s.authId] ]
  pure $ object
    [ "me"    .= authIdKey me
    , "admin" .= admin
    , "people" .=
        [ object [ "id" .= authIdKey aid, "name" .= u.name, "admin" .= u.admin, "root" .= u.isRoot
                 , "room" .= map_lookup aid occupants, "online" .= (aid `elem` online)
                 , "avatar" .= Avatar.urlOf avatars aid ]
        | (aid, u) <- map_toList users ]
    , "rooms" .=
        [ object [ "name" .= name, "members" .= keys room.members, "inside" .= keys (map_findWithDefault set_empty name inside) ]
        | (name, room) <- map_toList rooms, admin || set_member me room.members ]
    ]


-- | Go to a room, or (no name) back to one's own. One goes where an admin
-- added one; an admin goes anywhere.
putRoom :: SessionId -> ConfirmLogin -> Value -> NoodleOS Value
putRoom sessionId login body = do
  me    <- requireUser sessionId
  env   <- ask
  asked <- either (const (badRequest "Bad request")) pure (parseEither (withObject "room" (.:? "room")) body)
  users <- readTVarIO env.users
  rooms <- readTVarIO env.rooms
  for_ asked \name -> case map_lookup name rooms of
    Nothing -> throwIO (HTTPError err404 { errBody = "There's no such room" })
    Just room -> unless (isAdmin (hasNoLogin env) users (Just me) || set_member me room.members) do
      throwIO (HTTPError err403 { errBody = "You haven't been added to that room" })
  Room.moveTo me asked
  peopleState sessionId login
