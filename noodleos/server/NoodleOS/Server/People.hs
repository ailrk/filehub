{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE NamedFieldPuns #-}
-- | Who's here, and the rooms: what the Users tool (data/users.js) shows
-- everyone. Anyone signed in may ask; what an admin alone may do is in
-- NoodleOS.Server.Admin.
module NoodleOS.Server.People
  ( peopleState
  , putRoom
  , answerRoomRequest
  ) where

import NoodleOS.Prelude
import Control.Monad.Reader (ask)
import Data.Aeson (Value, object, (.=), (.:), (.:?), withObject)
import Data.Aeson.Types (parseEither)
import NoodleOS.Access (User(..), isAdmin)
import NoodleOS.Auth.Types (AuthId, authIdFromKey, authIdKey)
import NoodleOS.Env (hasNoLogin)
import NoodleOS.Error (NoodleOSError(..))
import NoodleOS.Handler (ConfirmLogin)
import NoodleOS.Monad (NoodleOS)
import NoodleOS.Room qualified as Room
import NoodleOS.Session (withSession)
import NoodleOS.Session.Types (Pool(..), Session(..))
import NoodleOS.Types (Env(..), SessionId)
import Servant (err400, err403, err404, errBody)


-- | Everyone, the room each is in, and who's asking to be let into one.
-- Names and rooms only: how someone signs in and what they may do is for
-- admins. A request is shown to those who can answer it, and to who made it.
peopleState :: SessionId -> ConfirmLogin -> NoodleOS Value
peopleState sessionId _ = do
  me  <- signedIn sessionId
  env <- ask
  now <- liftIO time_now
  (users, rooms, requests, sessions) <- atomically $
    (,,,) <$> readTVar env.users <*> readTVar env.rooms <*> readTVar env.roomRequests <*> readTVar env.sessionPool.pool
  let admin   = isAdmin (hasNoLogin env) users (Just me)
      online  = [ aid | s <- map_elems sessions, s.expireDate > now, Just aid <- [s.authId] ]
      myRoom  = map_lookup me rooms
      answers room = admin || Just room == myRoom
  pure $ object
    [ "me"    .= authIdKey me
    , "admin" .= admin
    , "people" .=
        [ object [ "id" .= authIdKey aid, "name" .= u.name, "admin" .= u.admin
                 , "room" .= map_lookup aid rooms, "online" .= (aid `elem` online) ]
        | (aid, u) <- map_toList users ]
    , "requests" .=
        [ object [ "id" .= authIdKey aid, "room" .= room ]
        | (aid, room) <- map_toList requests, aid == me || answers room ]
    ]


-- | Go to a room, or (no name) back to one's own desktop. A room nobody is
-- in is made, and entered. One with people in it is asked: someone there
-- lets the asker in (`answerRoomRequest`).
putRoom :: SessionId -> ConfirmLogin -> Value -> NoodleOS Value
putRoom sessionId login body = do
  me    <- signedIn sessionId
  env   <- ask
  asked <- either (const (bad "Bad request")) pure (parseEither (withObject "room" (.:? "room")) body)
  case asked of
    Nothing  -> Room.setRoom me Nothing
    Just raw -> do
      name  <- maybe (bad "A room needs a name, of at most 64 characters") pure (Room.roomName raw)
      rooms <- readTVarIO env.rooms
      if | map_lookup me rooms == Just name -> Room.forgetRequest me
         | name `elem` map_elems rooms      -> Room.askToJoin me name
         | otherwise                        -> Room.setRoom me (Just name)
  peopleState sessionId login


-- | Let someone who asked into the room, or turn them away. For those in
-- that room, and admins.
answerRoomRequest :: SessionId -> ConfirmLogin -> Value -> NoodleOS Value
answerRoomRequest sessionId login body = do
  me  <- signedIn sessionId
  env <- ask
  (key, admit) <- either (const (bad "Bad request")) pure
    (parseEither (withObject "answer" \o -> (,) <$> o .: "id" <*> o .: "admit") body)
  them <- maybe (throwIO (HTTPError err404 { errBody = "No such user" })) pure (authIdFromKey key :: Maybe AuthId)
  (users, rooms, requests) <- atomically ((,,) <$> readTVar env.users <*> readTVar env.rooms <*> readTVar env.roomRequests)
  room <- maybe (throwIO (HTTPError err404 { errBody = "They're no longer asking" })) pure (map_lookup them requests)
  unless (isAdmin (hasNoLogin env) users (Just me) || map_lookup me rooms == Just room) do
    throwIO (HTTPError err403 { errBody = "Only someone in that room can answer" })
  if admit then Room.setRoom them (Just room) else Room.forgetRequest them
  peopleState sessionId login


-- | Who the session is. Without logins there's nobody to list, and no rooms.
signedIn :: SessionId -> NoodleOS AuthId
signedIn sessionId = do
  s <- withSession sessionId pure
  maybe (throwIO (HTTPError err403 { errBody = "Sign in first" })) pure s.authId


bad :: String -> NoodleOS a
bad msg = throwIO (HTTPError err400 { errBody = lBS_fromStrict (txt_encode (txt_pack msg)) })
