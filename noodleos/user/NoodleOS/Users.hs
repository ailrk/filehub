{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE MultiWayIf #-}
-- | The users admins make (NoodleOS.Access.Types), kept in the state file:
-- loading them, changing them, and telling who a login is.
module NoodleOS.Users
  ( loadUsers
  , passwordUserId
  , oidcUserId
  , putUser
  , removeUser
  , hashPassword
  , checkPassword
  , oidcSignIn
  , needsSetup
  , setUp
  , mayChange
  ) where

import NoodleOS.Prelude
import Control.Monad.Reader (ask)
import Crypto.BCrypt qualified as BCrypt
import NoodleOS.Access.Types (User(..), Users)
import NoodleOS.Auth.Types (AuthId, PasswordHash(..), Provider(..), authIdFromKey, authIdFromText, authIdKey)
import NoodleOS.Auth.Types qualified as OIDC (User)
import NoodleOS.Monad (NoodleOS)
import NoodleOS.Session (endSessionsOf)
import NoodleOS.Store (Collection(..), Store(..), CollectionName(Users), allDocs, putDoc)
import NoodleOS.Types (Env(..))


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
putUser :: AuthId -> User -> NoodleOS ()
putUser aid user = do
  env <- ask
  atomically (modifyTVar' env.users (map_insert aid user))
  liftIO (putDoc (env.store.collection Users) (authIdKey aid) user)


-- | Remove a user, and log them out everywhere.
removeUser :: AuthId -> NoodleOS ()
removeUser aid = do
  env <- ask
  atomically (modifyTVar' env.users (map_delete aid))
  liftIO ((env.store.collection Users).delete (authIdKey aid))
  endSessionsOf aid


hashPassword :: MonadIO m => Text -> m PasswordHash
hashPassword p = liftIO do
  BCrypt.hashPasswordUsingPolicy BCrypt.slowerBcryptHashingPolicy (txt_encode p)
    >>= maybe (throwIO (userError "can't hash the password")) (pure . PasswordHash)


-- | Is this the password noodleOS keeps for a user an admin made? (One made
-- through an auth plugin has none here: see NoodleOS.Auth.Method.)
checkPassword :: Users -> Text -> Text -> Bool
checkPassword users name password =
  case map_lookup (passwordUserId name) users >>= (.password) of
    Just (PasswordHash h) -> BCrypt.validatePassword h (txt_encode password)
    Nothing               -> False


-- | Who a sign-in through OIDC is, or why it's refused. The token is already
-- known to be the provider's (its signature checked); this is everything
-- else:
--
--   * it was issued for noodleOS (`aud`), and hasn't expired;
--   * it names an email, and the provider says the email is verified (the
--     email is who they are here: an unverified one could be anyone's);
--   * the email is one a user was made for, through this provider if it
--     was said which.
oidcSignIn :: Provider -> Users -> UTCTime -> OIDC.User -> Either String AuthId
oidcSignIn provider users now user = do
  unless (provider.clientId `elem` user.aud) (Left "The sign-in wasn't made for noodleOS")
  when (maybe False (<= now) user.exp) (Left "The sign-in has expired: try again")
  email <- maybe (Left "Your sign-in gave no email address") (Right . txt_toLower . txt_strip) user.email
  case user.emailVerified of
    Just True -> Right ()
    Nothing | not provider.requireVerifiedEmail -> Right ()
    _ -> Left ("Your provider hasn't verified " <> txt_unpack email)
  let aid    = oidcUserId email
      isUser = case map_lookup aid users of
        Just u  -> maybe True (== provider.name) u.provider
        Nothing -> False
  unless isUser (Left ("No account for " <> txt_unpack email <> ": ask an admin to add you"))
  Right aid


------------------------------------------------------------
-- Setup: the first admin
--
-- No one is in the config. noodleOS starts without users; whoever has the
-- setup secret (`setup_secret`, or NOODLEOS_SETUP_SECRET) makes the first
-- admin in the browser, and everyone else comes from an admin. Once there
-- is an admin the secret does nothing, unless noodleOS was started with
-- --recover: then it makes one more (for a forgotten password).

-- | Is the setup page what the login page should be?
needsSetup :: NoodleOS Bool
needsSetup = do
  env        <- ask
  users      <- readTVarIO env.users
  recovering <- readTVarIO env.recovering
  pure (env.loginRequired && (recovering || not (any (.admin) (map_elems users))))


-- | Make an admin with the setup secret: that one is root. Right their id, or Left why not.
setUp :: Text -> User -> NoodleOS (Either String AuthId)
setUp secret user = do
  env   <- ask
  setup <- needsSetup
  users <- readTVarIO env.users
  let aid = maybe (passwordUserId user.name) oidcUserId user.email
  if | not setup                                  -> pure (Left "noodleOS is already set up")
     | maybe True (not . sameSecret secret) env.setupSecret -> pure (Left "That isn't the setup secret")
     | txt_null (txt_strip user.name)             -> pure (Left "The admin needs a name")
     | isNothing user.email && isNothing user.password -> pure (Left "The admin needs a password, or an email to sign in with")
     -- Recovering: a new admin, not a way to take over someone who's there.
     | map_member aid users                       -> pure (Left "Someone already has that name")
     | otherwise -> do
         putUser aid user { admin = True, isRoot = True }
         atomically (writeTVar env.recovering False)
         pure (Right aid)
  where
    -- Compared in full whatever differs, so timing doesn't tell how much was right.
    sameSecret a b = txt_length a == txt_length b
                  && sum (zipWith (\x y -> if x == y then 0 else 1 :: Int) (txt_unpack a) (txt_unpack b)) == 0


-- | May this admin change or remove that user (`stays`: they're still an
-- admin afterwards)? Left why not.
--
-- Admins manage everyone who isn't one, and themselves. Another admin is
-- changed or removed only by root: the admin made with the setup secret, so
-- the first one. Otherwise any admin could unseat the rest, or take one over
-- with a new password. Root doesn't step down or remove themselves: there's
-- always one left.
mayChange :: Users -> AuthId -> AuthId -> Bool -> Either String ()
mayChange users actor target stays
  | not (is (.admin) target)                           = Right ()
  | actor == target && is (.isRoot) target && not stays = Left "You're root: that stays"
  | actor == target || is (.isRoot) actor               = Right ()
  | otherwise                                          = Left "Only root changes or removes another admin"
  where is what aid = maybe False what (map_lookup aid users)
