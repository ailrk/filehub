-- | The JavaScript plugins added in Settings: the list of them, and
-- everything that follows a change to it. A plugin there isn't only an entry
-- in a list: Settings keeps it across a restart, every code it has had is
-- kept as a version (NoodleOS.Plugin.Versions), and every page that's open
-- runs it. Adding one, giving one new code and removing one each are one
-- call here, which sees to all of that.
module NoodleOS.Plugin.Added
  ( added
  , find
  , add
  , replace
  , remove
  ) where

import NoodleOS.Prelude hiding (find)
import NoodleOS.Prelude qualified as Prelude
import Control.Monad.Reader (ask)
import NoodleOS.Monad (NoodleOS)
import NoodleOS.Notification.Notifier qualified as Notifier
import NoodleOS.Notification.Types (Notification(..))
import NoodleOS.Plugin (JsPluginSource(..))
import NoodleOS.Plugin.Versions qualified as Versions
import NoodleOS.Session.Types (Pool(..), Session(..))
import NoodleOS.Settings (changingSettings)
import NoodleOS.Types (Env(..))


added :: NoodleOS [JsPluginSource]
added = ask >>= \env -> readTVarIO env.addedJsPlugins


find :: Text -> NoodleOS (Maybe JsPluginSource)
find name = Prelude.find ((== name) . (.name)) <$> added


-- | A new plugin, after the others.
add :: JsPluginSource -> NoodleOS ()
add plugin = do
  changingSettings \env -> modifyTVar' env.addedJsPlugins (<> [plugin])
  changed (Just plugin)


-- | A plugin with new code, in the place of the one by its name.
replace :: JsPluginSource -> NoodleOS ()
replace plugin = do
  changingSettings \env -> modifyTVar' env.addedJsPlugins (map \p -> if p.name == plugin.name then plugin else p)
  changed (Just plugin)


-- | A plugin goes, and its versions with it.
remove :: Text -> NoodleOS ()
remove name = do
  changingSettings \env -> modifyTVar' env.addedJsPlugins (filter ((/= name) . (.name)))
  Versions.forget name
  changed Nothing


-- | After a change: the code a plugin has now is noted among its versions,
-- and every open page is told to load the plugins again.
changed :: Maybe JsPluginSource -> NoodleOS ()
changed plugin = do
  for_ plugin (void . Versions.versionsOf)
  env      <- ask
  sessions <- readTVarIO env.sessionPool.pool
  for_ sessions \s -> atomically (Notifier.notify s.notifications PluginsChanged)
