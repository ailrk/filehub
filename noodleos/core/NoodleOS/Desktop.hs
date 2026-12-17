-- | Shared desktops. A user's desktop (their workspace document: windows,
-- Home links, workspaces) is their own, unless an admin put them on a shared
-- one: then it's that one's, the same for everyone on it.
--
-- Which shared desktop each user is on is kept in the state file. The
-- documents themselves are kept where personal ones are, under an id made
-- from the desktop's name.
module NoodleOS.Desktop
  ( loadDesktops
  , documentOf
  , documentFor
  , sessionsOn
  , setDesktop
  ) where

import NoodleOS.Prelude
import Control.Monad.Reader (ask)
import Data.Aeson (Value(..))
import NoodleOS.Auth.Types (AuthId, authIdFromKey, authIdFromText, authIdKey)
import NoodleOS.Monad (NoodleOS)
import NoodleOS.Notification.Notifier qualified as Notifier
import NoodleOS.Notification.Types (Notification(..))
import NoodleOS.Session.Types (Pool(..), Session(..))
import NoodleOS.Store (Collection(..), Store(..), CollectionName(Desktops))
import NoodleOS.Types (Env(..))


loadDesktops :: Collection -> IO (Map AuthId Text)
loadDesktops c = do
  rows <- c.list
  pure (map_fromList [ (aid, name) | (k, String name) <- rows, Just aid <- [authIdFromKey k] ])


-- | Whose workspace document a user has: a shared desktop's, or their own.
documentOf :: Map AuthId Text -> AuthId -> AuthId
documentOf desktops aid = maybe aid (\name -> authIdFromText ("desktop:" <> name)) (map_lookup aid desktops)


documentFor :: AuthId -> NoodleOS AuthId
documentFor aid = do
  env <- ask
  (`documentOf` aid) <$> readTVarIO env.desktops


-- | The sessions open on a document: of everyone who has it.
sessionsOn :: AuthId -> NoodleOS [Session]
sessionsOn document = do
  env      <- ask
  desktops <- readTVarIO env.desktops
  sessions <- readTVarIO env.sessionPool.pool
  pure [ s | s <- map_elems sessions, Just aid <- [s.authId], documentOf desktops aid == document ]


-- | Put a user on a shared desktop, or (Nothing) back on their own. Their
-- open tabs are told, and load the other document.
setDesktop :: AuthId -> Maybe Text -> NoodleOS ()
setDesktop aid desktop = do
  env <- ask
  let name = mfilterText desktop
  atomically (modifyTVar' env.desktops (maybe (map_delete aid) (map_insert aid) name))
  liftIO $ case name of
    Just n  -> (env.store.collection Desktops).put (authIdKey aid) (String n)
    Nothing -> (env.store.collection Desktops).delete (authIdKey aid)
  sessions <- readTVarIO env.sessionPool.pool
  for_ [ s | s <- map_elems sessions, s.authId == Just aid ] \s ->
    atomically (Notifier.notify s.notifications WorkspaceMoved)
  where
    mfilterText = (>>= \t -> let t' = txt_strip t in if txt_null t' then Nothing else Just t')
