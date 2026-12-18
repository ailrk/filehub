{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE TupleSections #-}
-- | Managing users and their grants: the admin's part of the Users tool
-- (data/users.js). Every request here is an admin's, or refused.
module NoodleOS.Server.Admin
  ( adminState
  , adminPutUser
  , adminDeleteUser
  , adminLogoutUser
  , adminPutRoom
  , adminDeleteRoom
  , adminAddToRoom
  , adminRemoveFromRoom
  , adminPlugins
  ) where

import NoodleOS.Prelude
import Prelude hiding (id)
import Control.Monad (mfilter)
import Control.Monad.Reader (ask)
import Data.Aeson (Value(..), object, (.=), (.:), (.:?), withObject)
import NoodleOS.Avatar qualified as Avatar
import NoodleOS.Room (removeRoom, roomName, saveRoom)
import NoodleOS.Room qualified as Room
import NoodleOS.Room.Types (Room(..))
import Data.Aeson.Types (parseEither)
import NoodleOS.Access (Grant(..), User(..), rightName)
import NoodleOS.Auth.Plugin (AuthManifest(..))
import NoodleOS.Auth.Types (AuthId, OIDCAuthProviders(..), Provider(..), authIdFromKey, authIdKey)
import NoodleOS.Sidecar.Client (Manifest(..), Plugin(..), PluginConfig(..))
import NoodleOS.Sidecar.Log qualified as Sidecar.Log
import NoodleOS.Env (hasNoLogin)
import NoodleOS.Backend (TargetDisplay(..), targetDisplay)
import NoodleOS.Error (NoodleOSError(..))
import NoodleOS.Server.Handler (ConfirmLogin)
import NoodleOS.Monad (NoodleOS)
import NoodleOS.Server.Profile (sessionsOf)
import NoodleOS.Session (endSessionsOf, isHome, requireAdmin, requireUser, sessionIsAdmin)
import NoodleOS.Server.Util (badRequest)
import NoodleOS.Template.Profile (SessionView(..))
import NoodleOS.Types (Env(..), SessionId)
import NoodleOS.Users qualified as Users
import Servant (err404, errBody)
import NoodleOS.Target.Types (toText)


-- | Everything the plugin shows: the users, the targets a grant can name,
-- and the rights there are.
adminState :: SessionId -> ConfirmLogin -> NoodleOS Value
adminState sessionId _ = do
  requireAdmin sessionId
  env     <- ask
  users   <- readTVarIO env.users
  targets <- readTVarIO env.targets
  rooms   <- readTVarIO env.rooms
  let shown s = object [ "browser" .= s.browser, "device" .= s.device, "address" .= s.address
                       , "lastSeen" .= s.lastSeen, "current" .= s.current ]
  -- Where each user is signed in right now.
  signedIn <- map_fromList <$> for (map_keys users) \aid -> (aid,) . map shown <$> sessionsOf sessionId aid
  pure $ object
    [ "users" .=
        [ object [ "id" .= authIdKey aid, "name" .= u.name, "email" .= u.email, "admin" .= u.admin
                 , "root" .= u.isRoot, "provider" .= u.provider, "hasPassword" .= isJust u.password, "grants" .= u.grants
                 , "sessions" .= map_findWithDefault [] aid signedIn ]
        | (aid, u) <- map_toList users ]
    -- The OIDC providers a user can be made for.
    , "providers" .= [ p.name | let OIDCAuthProviders ps = env.oidcAuthProviders, p <- ps ]
    -- The auth plugins a user can be made through: they check that user's password.
    , "authPlugins" .= [ object [ "name" .= p.config.typeName, "label" .= p.manifest.label ] | p <- env.authPlugins ]
    , "targets" .=
        [ object [ "id" .= toText tid, "name" .= maybe (toText tid) (.name) (targetDisplay t)
                 , "location" .= maybe "" (.location) (targetDisplay t) ]
        | (tid, t) <- targets, not (isHome t) ]
    , "rights" .= map rightName [minBound .. maxBound]
    -- What each room grants those in it (who may go there, and who's there: NoodleOS.Server.People).
    , "rooms" .= [ object [ "name" .= name, "grants" .= room.grants ] | (name, room) <- map_toList rooms ]
    ]


-- | Make a user, or change one (given its id). A password user has a name
-- and a password, or a name and the auth plugin that checks their password;
-- an OIDC user an email (who may sign in as them). A changed password logs
-- the user out everywhere.
adminPutUser :: SessionId -> ConfirmLogin -> Value -> NoodleOS Value
adminPutUser sessionId login body = do
  requireAdmin sessionId
  env   <- ask
  users <- readTVarIO env.users
  form  <- either (badRequest . ("Bad request: " <>)) pure (parseEither parser body)
  -- Without logins everyone is an admin: users made then would lock everyone
  -- out at the next start, with no admin among them and no secret to make one.
  when (hasNoLogin env) (badRequest "noodleOS isn't asking for logins: set setup_secret in the config, and make the first admin with it")
  let name  = txt_strip form.name
      email = txt_toLower . txt_strip <$> mfilter (not . txt_null . txt_strip) form.email
  existing <- case form.id of
    Nothing -> pure Nothing
    Just k  -> case authIdFromKey k >>= \aid -> (aid,) <$> map_lookup aid users of
      Nothing -> throwIO (HTTPError err404 { errBody = "No such user" })
      found   -> pure found
  when (txt_null name) (badRequest "A user needs a name")
  let OIDCAuthProviders providers = env.oidcAuthProviders
      authPluginNames = map (\p -> p.config.typeName) env.authPlugins
      provider = mfilter (not . txt_null) (txt_strip <$> form.provider)
  aid <- case existing of
    Just (aid, u) -> do
      -- The name is what a password user logs in with, and who an OIDC user
      -- is shown as: it stays as made.
      when (name /= u.name) (badRequest "A user's name can't be changed: remove them and add them again")
      me <- requireUser sessionId
      either badRequest pure (Users.mayChange users me aid form.admin)
      pure aid
    Nothing -> do
      when (isJust email && maybe False (`notElem` map (.name) providers) provider) (badRequest "No such OIDC provider")
      when (isNothing email && maybe False (`notElem` authPluginNames) provider) (badRequest "No such auth plugin")
      let aid = maybe (Users.passwordUserId name) Users.oidcUserId email
      when (map_member aid users) (badRequest "That user already exists")
      -- One name, one person: names are how people are told apart (here, in
      -- History), whatever they sign in with.
      let taken = map (fold' . (.name)) (map_elems users)
          fold' = txt_toCaseFold . txt_strip
      when (fold' name `elem` taken) (badRequest "Someone already has that name")
      when (isNothing email && isNothing provider && maybe True txt_null form.password) (badRequest "A user needs a password, or an email to sign in with")
      pure aid
  -- Whoever is made through an auth plugin has their password there, not here.
  let checkedElsewhere = isNothing email && isJust (maybe provider ((.provider) . snd) existing)
  when (checkedElsewhere && isJust (mfilter (not . txt_null) form.password))
    (badRequest "Their password is checked by an auth plugin: it isn't kept, or changed, here")
  password <- case mfilter (not . txt_null) form.password of
    Just p  -> Just <$> Users.hashPassword p
    Nothing -> pure (existing >>= (.password) . snd)
  Users.putUser aid User
    { name, email = maybe email ((.email) . snd) existing
    , provider = maybe provider ((.provider) . snd) existing
    , password, admin = form.admin, isRoot = maybe False ((.isRoot) . snd) existing, grants = form.grants }
  -- A new password: the old one's sessions end.
  when (isJust existing && isJust (mfilter (not . txt_null) form.password)) (endSessionsOf aid)
  -- Whoever stepped down has no more to see here.
  stillAdmin <- sessionIsAdmin sessionId
  if stillAdmin then adminState sessionId login else pure Null
  where
    parser = withObject "user" \o -> do
      uid      <- o .:? "id"
      name     <- fromMaybe "" <$> o .:? "name"
      email    <- o .:? "email"
      provider <- o .:? "provider"
      password <- o .:? "password"
      admin    <- fromMaybe False <$> o .:? "admin"
      grants   <- fromMaybe [] <$> o .:? "grants"
      pure UserForm { id = uid, name, email, provider, password, admin, grants }


adminDeleteUser :: Text -> SessionId -> ConfirmLogin -> NoodleOS Value
adminDeleteUser key sessionId login = do
  requireAdmin sessionId
  me    <- requireUser sessionId
  aid   <- maybe (throwIO (HTTPError err404 { errBody = "No such user" })) pure (authIdFromKey key :: Maybe AuthId)
  env   <- ask
  users <- readTVarIO env.users
  either badRequest pure (Users.mayChange users me aid False)
  Users.removeUser aid
  endSessionsOf aid
  Room.forget aid
  Avatar.remove aid
  adminState sessionId login


-- | Make a room, or change what one grants: those in it may do that, besides
-- what they may do anyway.
adminPutRoom :: SessionId -> ConfirmLogin -> Value -> NoodleOS Value
adminPutRoom sessionId login body = do
  requireAdmin sessionId
  (raw, grants) <- either (const (badRequest "Bad request")) pure
    (parseEither (withObject "room" \o -> (,) <$> o .: "name" <*> (fromMaybe [] <$> o .:? "grants")) body)
  name <- maybe (badRequest "A room needs a name, of at most 64 characters") pure (roomName raw)
  saveRoom name grants
  adminState sessionId login


-- | A room goes, with what was on it: everyone in it is back in their own.
adminDeleteRoom :: Text -> SessionId -> ConfirmLogin -> NoodleOS Value
adminDeleteRoom name sessionId login = do
  requireAdmin sessionId
  removeRoom name
  adminState sessionId login


-- | Add someone to a room: they may go there when they like.
adminAddToRoom :: Text -> Text -> SessionId -> ConfirmLogin -> NoodleOS Value
adminAddToRoom name key sessionId login = inRoom Room.add name key sessionId login


-- | Take someone out of a room. If they're in it, they're back in their own.
adminRemoveFromRoom :: Text -> Text -> SessionId -> ConfirmLogin -> NoodleOS Value
adminRemoveFromRoom name key sessionId login = inRoom Room.remove name key sessionId login


inRoom :: (Text -> AuthId -> NoodleOS Bool) -> Text -> Text -> SessionId -> ConfirmLogin -> NoodleOS Value
inRoom change name key sessionId login = do
  requireAdmin sessionId
  env   <- ask
  users <- readTVarIO env.users
  aid   <- maybe (throwIO (HTTPError err404 { errBody = "No such user" })) pure
    (mfilter (`map_member` users) (authIdFromKey key))
  found <- change name aid
  unless found (throwIO (HTTPError err404 { errBody = "There's no such room" }))
  adminState sessionId login


-- | The programs noodleOS runs (backend and auth plugins): whether each is
-- running now, how long ago it answered the heartbeat (a running program can
-- be stuck), and what they last said (Settings → Debug).
adminPlugins :: SessionId -> ConfirmLogin -> NoodleOS Value
adminPlugins sessionId _ = do
  requireAdmin sessionId
  env <- ask
  now <- liftIO time_now
  let shown :: Text -> Text -> Plugin m -> NoodleOS Value
      shown kind label p = do
        running  <- isJust <$> readTVarIO p.conn
        answered <- readTVarIO p.answered
        pure (object [ "name" .= p.config.typeName, "kind" .= kind, "label" .= label, "running" .= running
                     , "answered" .= fmap (\t -> round (now `time_diff` t) :: Int) answered ])
  backends <- for env.backendPlugins \p -> shown "backend" p.manifest.label p
  auths    <- for env.authPlugins \p -> shown "auth" p.manifest.label p
  said     <- liftIO (Sidecar.Log.recent env.pluginLog)
  pure $ object
    [ "plugins" .= (backends <> auths)
    , "log"     .= [ object [ "at" .= at, "line" .= line ] | (at, line) <- said ]
    ]


-- | Log a user out everywhere, without removing them or their grants.
adminLogoutUser :: Text -> SessionId -> ConfirmLogin -> NoodleOS Value
adminLogoutUser key sessionId login = do
  requireAdmin sessionId
  aid <- maybe (throwIO (HTTPError err404 { errBody = "No such user" })) pure (authIdFromKey key :: Maybe AuthId)
  endSessionsOf aid
  adminState sessionId login


data UserForm = UserForm
  { id       :: Maybe Text
  , name     :: Text
  , email    :: Maybe Text
  , provider :: Maybe Text     -- ^ an OIDC user's: sign in through this one only
  , password :: Maybe Text
  , admin    :: Bool
  , grants   :: [Grant]
  }
