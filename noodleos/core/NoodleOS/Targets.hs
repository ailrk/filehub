{-# LANGUAGE NamedFieldPuns #-}
-- | The targets added while noodleOS runs (in Settings), and everything that
-- follows a change to them. A target isn't only an entry in a list: every
-- session has its own view of it (a current folder, a selection), a backend
-- that signs in somewhere has what that gave, and Settings keeps it across a
-- restart. Adding one, removing one and signing in to one each are one call
-- here, which sees to all of that.
module NoodleOS.Targets
  ( add
  , remove
  , signedIn
  , checkHealth
  ) where

import NoodleOS.Prelude
import Control.Monad.Reader (ask)
import Data.Aeson (Value)
import Data.ClientPath (Root(..))
import NoodleOS.Monad (NoodleOS)
import NoodleOS.Access (Access(..))
import NoodleOS.Backend (targetReachable, targetRoot)
import UnliftIO (timeout, tryAny)
import NoodleOS.Session.Types (Pool(..), Selected(..), Session(..), TargetSessionData(..))
import NoodleOS.Sort (SortFileBy(..))
import NoodleOS.Settings (changingSettings)
import NoodleOS.Sidecar.Client (Plugin(..))
import NoodleOS.Store (Collection(..), Store(..), CollectionName(TargetCredentials))
import NoodleOS.Target.Sidecar (Sidecar, Target(..), Config(..))
import NoodleOS.Target.Sidecar qualified as Sidecar
import NoodleOS.Target.Types (AnyTarget(..), TargetId, getTargetId, toText)
import NoodleOS.Types (Env(..))


-- | A new target: listed, kept, and there for every session that's open.
--
-- There's one of each target (its id comes from where its files are): False,
-- and nothing done, when it's already there.
add :: AnyTarget -> NoodleOS Bool
add target = do
  env <- ask
  let tid = getTargetId target
  new <- changingSettings \e -> do
    new <- isNothing . lookup tid <$> readTVar e.targets
    when new do
      modifyTVar' e.targets      ((tid, target) :)
      modifyTVar' e.addedTargets (target :)
    pure new
  when new do
    addViews env tid target
  pure new


-- | Each open session gets its own view of a new target: made outside a
-- transaction, then given to the sessions still there.
addViews :: Env -> TargetId -> AnyTarget -> NoodleOS ()
addViews env tid target = do
  sessions <- readTVarIO env.sessionPool.pool
  views    <- traverse (const (newView target)) sessions
  atomically $ modifyTVar' env.sessionPool.pool \pool ->
    map_intersectionWith (\s view -> (s :: Session) { targets = map_insert tid view s.targets }) pool views <> pool


-- | A session's view of a target it hasn't been to: at its root, nothing selected.
newView :: MonadIO m => AnyTarget -> m TargetSessionData
newView target = do
  currentDir   <- newTVarIO (coerce (targetRoot target))
  sortedFileBy <- newTVarIO ByModifiedDown
  selected     <- newTVarIO NoSelection
  pure TargetSessionData { currentDir, sortedFileBy, selected, access = Only [] }


-- | A target goes: from the list, from every session, and with what signing
-- in to it had made.
remove :: TargetId -> NoodleOS ()
remove tid = do
  env <- ask
  changingSettings \e -> do
    modifyTVar' e.targets      (filter ((/= tid) . fst))
    modifyTVar' e.addedTargets (filter ((/= tid) . getTargetId))
    modifyTVar' e.sessionPool.pool (map_map \s -> (s :: Session) { targets = map_delete tid s.targets })
    for_ e.backendPlugins \p -> modifyTVar' p.credentials (map_delete (toText tid))
  liftIO ((env.store.collection TargetCredentials).delete (toText tid))


-- | Someone signed in to a target (NoodleOS.Server.TargetSignIn): what that
-- gave is kept, and the target is opened with it, in place of the one that
-- was signed out. It says who it is now, in the sidebar too.
signedIn :: Target Sidecar -> Value -> NoodleOS ()
signedIn target credential = do
  env <- ask
  let tid = target.targetId
  atomically (modifyTVar' target.plugin.credentials (map_insert (toText tid) credential))
  liftIO ((env.store.collection TargetCredentials).put (toText tid) credential)
  opened <- Sidecar.initialize SidecarConfig { plugin = target.plugin, settings = target.settings }
  atomically (modifyTVar' env.targets (map \(tid', old) -> (tid', if tid' == tid then AnyTarget opened else old)))


-- | Ask every target whether its files can be got at right now, and note the
-- answers (the mark beside a target in the sidebar). Run every so often.
-- One that doesn't answer in a few seconds, or fails to, counts as not.
checkHealth :: NoodleOS ()
checkHealth = do
  env     <- ask
  targets <- readTVarIO env.targets
  answers <- forConcurrently targets \(tid, target) -> do
    answer <- timeout (8 * 1000000) (tryAny (targetReachable target))
    pure (tid, case answer of
      Just (Right known) -> known
      _                  -> Just False)
  atomically (writeTVar env.targetHealth (map_fromList [ (tid, up) | (tid, Just up) <- answers ]))
