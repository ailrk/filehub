{-# LANGUAGE NamedFieldPuns #-}
-- | The users admins make (Filehub.Access.Types), kept in the state file:
-- loading them, changing them, and telling who a login is.
module Filehub.Users
  ( loadUsers
  , passwordUserId
  , oidcUserId
  , putUser
  , removeUser
  , hashPassword
  , checkPassword
  , oidcAllowed
  ) where

import Filehub.Prelude
import Control.Monad.Reader (ask)
import Crypto.BCrypt qualified as BCrypt
import Filehub.Access.Types (User(..), Users)
import Filehub.Auth.Types (AuthId, PasswordHash(..), authIdFromKey, authIdFromText, authIdKey)
import Filehub.Monad (Filehub)
import Filehub.Session (endSessionsOf)
import Filehub.Store (Collection(..), Store(..), CollectionName(Users), allDocs, putDoc)
import Filehub.Types (Env(..))


loadUsers :: (Text -> IO ()) -> Collection -> IO Users
loadUsers warn c = do
  docs <- allDocs warn c
  pure (map_fromList [ (aid, u) | (k, u) <- docs, Just aid <- [authIdFromKey k] ])


-- | A password user is known by their name; an OIDC user by their email.
passwordUserId :: Text -> AuthId
passwordUserId = authIdFromText

oidcUserId :: Text -> AuthId
oidcUserId email = authIdFromText ("oidc:" <> txt_toLower (txt_strip email))


-- | Make or change a user: in memory and in the state file at once.
putUser :: AuthId -> User -> Filehub ()
putUser aid user = do
  env <- ask
  atomically (modifyTVar' env.users (map_insert aid user))
  liftIO (putDoc (env.store.collection Users) (authIdKey aid) user)


-- | Remove a user, and log them out everywhere.
removeUser :: AuthId -> Filehub ()
removeUser aid = do
  env <- ask
  atomically (modifyTVar' env.users (map_delete aid))
  liftIO ((env.store.collection Users).delete (authIdKey aid))
  endSessionsOf aid


hashPassword :: MonadIO m => Text -> m PasswordHash
hashPassword p = liftIO do
  BCrypt.hashPasswordUsingPolicy BCrypt.slowerBcryptHashingPolicy (txt_encode p)
    >>= maybe (throwIO (userError "can't hash the password")) (pure . PasswordHash)


-- | Is this the password of a user an admin made?
checkPassword :: Users -> Text -> Text -> Bool
checkPassword users name password =
  case map_lookup (passwordUserId name) users >>= (.password) of
    Just (PasswordHash h) -> BCrypt.validatePassword h (txt_encode password)
    Nothing               -> False


-- | May someone signing in through OIDC with this email come in? Only one
-- an admin made a user for, or one the config names an admin.
oidcAllowed :: Set AuthId -> Users -> Text -> Bool
oidcAllowed configAdmins users email =
  let aid = oidcUserId email
  in set_member aid configAdmins || map_member aid users
