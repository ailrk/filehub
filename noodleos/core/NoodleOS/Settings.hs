-- | What Settings keeps in the state file: the plugins and targets added
-- there, the language for new sign-ins. They live in the environment while
-- noodleOS runs; a change to them is only kept once it's written.
module NoodleOS.Settings (changingSettings) where

import NoodleOS.Prelude
import Control.Monad.Reader (ask)
import NoodleOS.Monad (NoodleOS)
import NoodleOS.Types (Env(..))


-- | Change them, and keep the change: the state file is written before this
-- returns. Every change is made through here, so none can be made and then
-- lost at the next start for want of a save.
changingSettings :: (Env -> STM a) -> NoodleOS a
changingSettings change = do
  env <- ask
  a   <- atomically (change env)
  liftIO env.saveSettings
  pure a
