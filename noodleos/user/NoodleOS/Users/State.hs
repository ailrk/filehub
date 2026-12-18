-- | What the user layer keeps, how its functions get at it, and what it
-- tells those built on it.
--
-- The layer knows who people are and what they may do; it doesn't know
-- noodleOS's environment, sessions or the web. What it reads and changes
-- (the accounts, their pictures, the plugins that check passwords, the state
-- file) it is handed, by whatever monad it runs in: noodleOS's own
-- (NoodleOS.Monad) gives its environment's.
--
-- And it says when something happened to an account (`UserEvents`), so that
-- what depends on accounts (sessions, rooms) follows without whoever made the
-- change having to remember them: removing a user is one call.
module NoodleOS.Users.State
  ( UserState(..)
  , UserEvents(..)
  , MonadUsers(..)
  ) where

import NoodleOS.Prelude
import NoodleOS.Access.Types (Users)
import NoodleOS.Auth.Plugin (AuthManifest)
import NoodleOS.Auth.Types (AuthId)
import NoodleOS.Avatar.Types (Avatar)
import NoodleOS.Sidecar.Client (Plugin)
import NoodleOS.Store (Store)


data UserState = UserState
  { users       :: TVar Users                      -- ^ the accounts, as they are now
  , avatars     :: TVar (Map AuthId Avatar)        -- ^ the pictures people uploaded of themselves
  , authPlugins :: [Plugin AuthManifest]           -- ^ the programs that check passwords (NoodleOS.Auth.Plugin)
  , store       :: Store                           -- ^ the state file: accounts and pictures are kept there
  , events      :: UserEvents
  }


-- | What happens to accounts, for the layers above to act on. Each runs
-- after the change is made and kept.
data UserEvents = UserEvents
  { removed         :: AuthId -> IO ()   -- ^ the user is gone
  , passwordChanged :: AuthId -> IO ()   -- ^ whoever knew the old password is no longer who this is
  }


class MonadIO m => MonadUsers m where
  userState :: m UserState
