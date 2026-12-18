-- | What the user layer keeps, and how its functions get at it.
--
-- The layer knows who people are and what they may do; it doesn't know
-- noodleOS's environment, sessions or the web. What it reads and changes
-- (the accounts, their pictures, the plugins that check passwords, the state
-- file) it is handed, by whatever monad it runs in: noodleOS's own
-- (NoodleOS.Monad) gives its environment's.
module NoodleOS.Users.State
  ( UserState(..)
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
  }


class MonadIO m => MonadUsers m where
  userState :: m UserState
