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
  , oidcSignIn
  ) where

import Filehub.Prelude
import Control.Monad.Reader (ask)
import Crypto.BCrypt qualified as BCrypt
import Filehub.Access.Types (User(..), Users)
import Filehub.Auth.Types (AuthId, PasswordHash(..), Provider(..), authIdFromKey, authIdFromText, authIdKey)
import Filehub.Auth.Types qualified as OIDC (User)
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


-- | Who a sign-in through OIDC is, or why it's refused. The token is already
-- known to be the provider's (its signature checked); this is everything
-- else:
--
--   * it was issued for Filehub (`aud`), and hasn't expired;
--   * it names an email, and the provider says the email is verified (the
--     email is who they are here: an unverified one could be anyone's);
--   * the email is one the config names an admin for this provider, or one
--     an admin made a user for, through this provider if they said which.
oidcSignIn :: Provider -> Users -> UTCTime -> OIDC.User -> Either String AuthId
oidcSignIn provider users now user = do
  unless (provider.clientId `elem` user.aud) (Left "The sign-in wasn't made for Filehub")
  when (maybe False (<= now) user.exp) (Left "The sign-in has expired: try again")
  email <- maybe (Left "Your sign-in gave no email address") (Right . txt_toLower . txt_strip) user.email
  case user.emailVerified of
    Just True -> Right ()
    Nothing | not provider.requireVerifiedEmail -> Right ()
    _ -> Left ("Your provider hasn't verified " <> txt_unpack email)
  let aid     = oidcUserId email
      isAdmin = email `elem` provider.admins
      isUser  = case map_lookup aid users of
        Just u  -> maybe True (== provider.name) u.provider
        Nothing -> False
  unless (isAdmin || isUser) (Left ("No account for " <> txt_unpack email <> ": ask an admin to add you"))
  Right aid
