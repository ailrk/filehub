{-# LANGUAGE MultiWayIf #-}
-- | Setup: the first admin.
--
-- No one is in the config. noodleOS starts without users; whoever has the
-- setup secret (`setup_secret`, or NOODLEOS_SETUP_SECRET) makes the first
-- admin in the browser, and everyone else comes from an admin. Once there
-- is an admin the secret does nothing, unless noodleOS was started with
-- --recover: then it makes one more (for a forgotten password).
module NoodleOS.Setup
  ( needsSetup
  , setUp
  , userEvents
  ) where

import NoodleOS.Prelude
import Control.Monad.Reader (ask)
import NoodleOS.Access.Types (User(..))
import NoodleOS.Auth.Types (AuthId)
import NoodleOS.Monad (NoodleOS, runNoodleOS)
import NoodleOS.Room qualified as Room
import NoodleOS.Session (endSessionsOf)
import NoodleOS.Users.State (UserEvents(..))
import NoodleOS.Types (Env(..))
import NoodleOS.Users (oidcUserId, passwordUserId, putUser)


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


-- | What the rest of noodleOS does when an account changes (the user layer
-- says when: NoodleOS.Users.State). It's the environment's `userEvents`, so
-- it holds wherever an account is removed or changed from.
--
--   * removed: they're logged out everywhere, and out of every room;
--   * a new password: they're logged out everywhere.
userEvents :: Env -> UserEvents
userEvents env = UserEvents
  { removed         = \aid -> run (endSessionsOf aid >> Room.forget aid)
  , passwordChanged = \aid -> run (endSessionsOf aid)
  }
  where run act = runNoodleOS env act >>= either throwIO pure
