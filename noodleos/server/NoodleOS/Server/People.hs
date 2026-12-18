{-# LANGUAGE NamedFieldPuns #-}
-- | Who's here, and the rooms: what the Users tool (data/users.js) shows
-- everyone. Anyone signed in may ask; what an admin alone may do is in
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
import NoodleOS.Auth.Types (AuthId, authIdKey)
import NoodleOS.Env (hasNoLogin)
import NoodleOS.Error (NoodleOSError(..))
import NoodleOS.Handler (ConfirmLogin)
import NoodleOS.Monad (NoodleOS)
import NoodleOS.Room qualified as Room
import NoodleOS.Session (withSession)
import NoodleOS.Session.Types (Pool(..), Session(..))
import NoodleOS.Types (Env(..), SessionId)
import Servant (err400, err403, err404, errBody)


-- | Everyone, the rooms and who is in which, and who's asking to be let into
-- one. Names and rooms only: how someone signs in, and what they or a room
-- may do, is for admins. A request is shown to who made it, and to admins,
-- who answer it.
peopleState :: SessionId -> ConfirmLogin -> NoodleOS Value
peopleState sessionId _ = do
  me  <- signedIn sessionId
  env <- ask
  now <- liftIO time_now
  (users, rooms, members, requests, sessions) <- atomically $ (,,,,)
    <$> readTVar env.users <*> readTVar env.rooms <*> readTVar env.roomMembers
    <*> readTVar env.roomRequests <*> readTVar env.sessionPool.pool
  let admin  = isAdmin (hasNoLogin env) users (Just me)
      online = [ aid | s <- map_elems sessions, s.expireDate > now, Just aid <- [s.authId] ]
  pure $ object
    [ "me"    .= authIdKey me
    , "admin" .= admin
    , "people" .=
        [ object [ "id" .= authIdKey aid, "name" .= u.name, "admin" .= u.admin
                 , "room" .= map_lookup aid members, "online" .= (aid `elem` online) ]
        | (aid, u) <- map_toList users ]
    , "rooms" .= map_keys rooms
    , "requests" .=
        [ object [ "id" .= authIdKey aid, "room" .= room ]
        | (aid, room) <- map_toList requests, admin || aid == me ]
    ]


-- | Go to a room, or (no name) leave the one you're in. An admin walks in.
-- Anyone else asks, and is in once an admin lets them in
-- (NoodleOS.Server.Admin): a room gives its grants to whoever is in it.
-- Naming the room you're in, or none when in none, only withdraws a request.
putRoom :: SessionId -> ConfirmLogin -> Value -> NoodleOS Value
putRoom sessionId login body = do
  me    <- signedIn sessionId
  env   <- ask
  asked <- either (const (bad "Bad request")) pure (parseEither (withObject "room" (.:? "room")) body)
  (users, rooms, members) <- atomically ((,,) <$> readTVar env.users <*> readTVar env.rooms <*> readTVar env.roomMembers)
  let mine = map_lookup me members
  case asked of
    Nothing | isJust mine -> Room.moveTo me Nothing
            | otherwise   -> Room.forgetRequest me
    Just name
      | Just name == mine                       -> Room.forgetRequest me
      | map_notMember name rooms                -> throwIO (HTTPError err404 { errBody = "There's no such room" })
      | isAdmin (hasNoLogin env) users (Just me) -> Room.moveTo me (Just name)
      | otherwise                               -> Room.askToJoin me name
  peopleState sessionId login


-- | Who the session is. Without logins there's nobody to list, and no rooms.
signedIn :: SessionId -> NoodleOS AuthId
signedIn sessionId = do
  s <- withSession sessionId pure
  maybe (throwIO (HTTPError err403 { errBody = "Sign in first" })) pure s.authId


bad :: String -> NoodleOS a
bad msg = throwIO (HTTPError err400 { errBody = lBS_fromStrict (txt_encode (txt_pack msg)) })
