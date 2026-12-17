{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE TupleSections #-}
-- | Managing users and their grants: what the admin plugin (data/admin.js)
-- talks to. Every request here is an admin's, or refused.
module Filehub.Server.Admin
  ( adminState
  , adminPutUser
  , adminDeleteUser
  , adminLogoutUser
  , adminSetDesktop
  ) where

import Filehub.Prelude
import Prelude hiding (id)
import Control.Monad (mfilter)
import Control.Monad.Reader (ask)
import Data.Aeson (Value, object, (.=), (.:), (.:?), withObject)
import Filehub.Desktop (setDesktop)
import Data.Aeson.Types (parseEither)
import Filehub.Access (Grant(..), User(..), rightName)
import Filehub.Auth.Types (AuthId, OIDCAuthProviders(..), Provider(..), SimpleAuthUserDB(..), Username(..), authIdFromKey, authIdKey)
import Filehub.Backend (TargetDisplay(..), targetDisplay)
import Filehub.Error (FilehubError(..))
import Filehub.Handler (ConfirmLogin)
import Filehub.Monad (Filehub)
import Filehub.Server.Profile (sessionsOf)
import Filehub.Session (endSessionsOf, isHome, requireAdmin)
import Filehub.Template.Profile (SessionView(..))
import Filehub.Types (Env(..), SessionId)
import Filehub.Users qualified as Users
import Servant (err400, err404, errBody)
import Target.Types (toText)


-- | Everything the plugin shows: the users, the targets a grant can name,
-- the rights there are, and the config's own admins (not to be edited).
adminState :: SessionId -> ConfirmLogin -> Filehub Value
adminState sessionId _ = do
  requireAdmin sessionId
  env     <- ask
  users   <- readTVarIO env.users
  targets <- readTVarIO env.targets
  let SimpleAuthUserDB logins = env.simpleAuthUserDB
      shown s = object [ "browser" .= s.browser, "device" .= s.device, "address" .= s.address
                       , "lastSeen" .= s.lastSeen, "current" .= s.current ]
  -- Where each user is signed in right now.
  signedIn <- map_fromList <$> for (map_keys users) \aid -> (aid,) . map shown <$> sessionsOf sessionId aid
  desktops <- readTVarIO env.desktops
  pure $ object
    [ "users" .=
        [ object [ "id" .= authIdKey aid, "name" .= u.name, "email" .= u.email, "admin" .= u.admin
                 -- Made before the config had a login of the same name: now
                 -- that login, with no way in of their own.
                 , "shadowed" .= (isNothing u.email && map_member (Username u.name) logins)
                 , "provider" .= u.provider, "hasPassword" .= isJust u.password, "grants" .= u.grants
                 , "sessions" .= map_findWithDefault [] aid signedIn ]
        | (aid, u) <- map_toList users ]
    , "configAdmins" .= [ name | Username name <- map_keys logins ]
    -- Everyone who can be put on a shared desktop (Filehub.Desktop), and
    -- which one they're on: the config's logins, then the users made here.
    , "people" .=
        [ object [ "id" .= authIdKey aid, "name" .= name, "desktop" .= map_lookup aid desktops ]
        | (aid, name) <- map_toList . map_fromList $
            -- By id, so someone who is both (see "shadowed") is listed once, as the config's.
            [ (aid, u.name) | (aid, u) <- map_toList users ]
            <> [ (Users.passwordUserId name, name) | Username name <- map_keys logins ] ]
    -- The OIDC providers a user can be made for.
    , "providers" .= [ p.name | let OIDCAuthProviders ps = env.oidcAuthProviders, p <- ps ]
    , "targets" .=
        [ object [ "id" .= toText tid, "name" .= maybe (toText tid) (.name) (targetDisplay t)
                 , "location" .= maybe "" (.location) (targetDisplay t) ]
        | (tid, t) <- targets, not (isHome t) ]
    , "rights" .= map rightName [minBound .. maxBound]
    ]


-- | Make a user, or change one (given its id). A password user has a name
-- and a password; an OIDC user an email (who may sign in as them). A changed
-- password logs the user out everywhere.
adminPutUser :: SessionId -> ConfirmLogin -> Value -> Filehub Value
adminPutUser sessionId login body = do
  requireAdmin sessionId
  env   <- ask
  users <- readTVarIO env.users
  form  <- either (bad . ("Bad request: " <>)) pure (parseEither parser body)
  let SimpleAuthUserDB logins = env.simpleAuthUserDB
      name  = txt_strip form.name
      email = txt_toLower . txt_strip <$> mfilter (not . txt_null . txt_strip) form.email
  existing <- case form.id of
    Nothing -> pure Nothing
    Just k  -> case authIdFromKey k >>= \aid -> (aid,) <$> map_lookup aid users of
      Nothing -> throwIO (HTTPError err404 { errBody = "No such user" })
      found   -> pure found
  when (txt_null name) (bad "A user needs a name")
  let OIDCAuthProviders providers = env.oidcAuthProviders
      provider = mfilter (not . txt_null) (txt_strip <$> form.provider)
  aid <- case existing of
    Just (aid, u) -> do
      -- The name is what a password user logs in with, and who an OIDC user
      -- is shown as: it stays as made.
      when (name /= u.name) (bad "A user's name can't be changed: remove them and add them again")
      pure aid
    Nothing -> do
      when (isJust email && maybe False (`notElem` map (.name) providers) provider) (bad "No such OIDC provider")
      let aid = maybe (Users.passwordUserId name) Users.oidcUserId email
      when (isNothing email && map_member (Username name) logins) (bad "That name is a login of the config file")
      when (map_member aid users) (bad "That user already exists")
      -- One name, one person: names are how people are told apart (here, in
      -- History), whatever they sign in with.
      let taken = map fold' ([ n | Username n <- map_keys logins ] <> map (.name) (map_elems users))
          fold' = txt_toCaseFold . txt_strip
      when (fold' name `elem` taken) (bad "Someone already has that name")
      when (isNothing email && maybe True txt_null form.password) (bad "A user needs a password, or an email to sign in with")
      pure aid
  password <- case mfilter (not . txt_null) form.password of
    Just p  -> Just <$> Users.hashPassword p
    Nothing -> pure (existing >>= (.password) . snd)
  Users.putUser aid User
    { name, email = maybe email ((.email) . snd) existing
    , provider = maybe (if isJust email then provider else Nothing) ((.provider) . snd) existing
    , password, admin = form.admin, grants = form.grants }
  -- A new password: the old one's sessions end.
  when (isJust existing && isJust (mfilter (not . txt_null) form.password)) (endSessionsOf aid)
  adminState sessionId login
  where
    bad :: String -> Filehub a
    bad msg = throwIO (HTTPError err400 { errBody = lBS_fromStrict (txt_encode (txt_pack msg)) })
    parser = withObject "user" \o -> do
      uid      <- o .:? "id"
      name     <- fromMaybe "" <$> o .:? "name"
      email    <- o .:? "email"
      provider <- o .:? "provider"
      password <- o .:? "password"
      admin    <- fromMaybe False <$> o .:? "admin"
      grants   <- fromMaybe [] <$> o .:? "grants"
      pure UserForm { id = uid, name, email, provider, password, admin, grants }


adminDeleteUser :: Text -> SessionId -> ConfirmLogin -> Filehub Value
adminDeleteUser key sessionId login = do
  requireAdmin sessionId
  aid <- maybe (throwIO (HTTPError err404 { errBody = "No such user" })) pure (authIdFromKey key :: Maybe AuthId)
  Users.removeUser aid
  setDesktop aid Nothing
  adminState sessionId login


-- | Put someone on a shared desktop (by its name: a new name makes one), or
-- with no name, back on their own. Their open tabs load it at once.
adminSetDesktop :: SessionId -> ConfirmLogin -> Value -> Filehub Value
adminSetDesktop sessionId login body = do
  requireAdmin sessionId
  (key, desktop) <- either (const (throwIO (HTTPError err400 { errBody = "Bad request" }))) pure
    (parseEither (withObject "desktop" \o -> (,) <$> o .: "id" <*> o .:? "desktop") body)
  aid <- maybe (throwIO (HTTPError err404 { errBody = "No such user" })) pure (authIdFromKey key :: Maybe AuthId)
  when (maybe False ((> 64) . txt_length) desktop) (throwIO (HTTPError err400 { errBody = "That name is too long" }))
  setDesktop aid desktop
  adminState sessionId login


-- | Log a user out everywhere, without removing them or their grants.
adminLogoutUser :: Text -> SessionId -> ConfirmLogin -> Filehub Value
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
