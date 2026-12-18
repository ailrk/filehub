{-# LANGUAGE NamedFieldPuns #-}
-- | Keeping what noodleOS knows of its targets fresh. Others write to a
-- bucket or a drive too, so every target is followed
-- (NoodleOS.Storage.Follow: however the target can tell of changes, or by
-- walking it), and whatever is learnt of a folder ends up here, in `noted`:
--
--   * from following a target,
--   * from anyone listing a folder (NoodleOS.Session.makeStorage), which is
--     also how a change made through noodleOS itself is learnt of.
--
-- A folder that isn't what it was is put right in the index of names
-- (NoodleOS.FileIndex), and everyone looking at it sees it change.
module NoodleOS.Freshness
  ( noted
  , followTargets
  ) where

import NoodleOS.Prelude
import Control.Monad.Reader (ask)
import Data.ClientPath (AbsPath(..))
import Data.File (FileInfo)
import NoodleOS.Env (Env(..))
import NoodleOS.FileIndex (FileIndex(..), Status(..))
import NoodleOS.FileIndex qualified as FileIndex
import NoodleOS.Monad (NoodleOS, runNoodleOS)
import NoodleOS.Notification.Notifier qualified as Notifier
import NoodleOS.Notification.Types (Notification(..))
import NoodleOS.Session.Types (Pool(..), Session(..), TargetSessionData(..))
import NoodleOS.Storage.Follow (Follower(..))
import NoodleOS.Storage.Follow qualified as Follow
import NoodleOS.Target.Types (AnyTarget, getTargetId)
import NoodleOS.Location (Location)
import NoodleOS.Location qualified as Location


-- | What a folder holds now. If that's not what it held, every session
-- that's in the folder is told to show it again. (The page that was just
-- shown it, having listed it, takes no notice: see js/liveFolder.ts.)
noted :: Env -> Location -> [FileInfo] -> IO ()
noted env at files = do
  changed <- FileIndex.replaceFolder env.fileIndex at files
  when changed do
    sessions <- readTVarIO env.sessionPool.pool
    for_ sessions \s -> for_ (map_lookup (Location.targetOf at) s.targets) \td -> atomically do
      there <- readTVar td.currentDir
      when (plain there == plain (Location.pathOf at)) $
        Notifier.notify s.notifications FolderChanged { at }
  where
    plain (AbsPath p) = reverse (dropWhile (== '/') (reverse p))


-- | Follow every target there is, and stop following those that are gone
-- (forgetting what was known of them). Run now and then: a target added in
-- Settings is followed from the next time on.
followTargets :: NoodleOS ()
followTargets = do
  env     <- ask
  targets <- readTVarIO env.targets
  gone    <- atomically do
    followed <- readTVar env.followers
    let here tid _   = isJust (lookup tid targets)
        (kept, gone) = (map_filterWithKey here followed, map_filterWithKey (\tid a -> not (here tid a)) followed)
    gone <$ writeTVar env.followers kept
  traverse_ cancel gone
  liftIO (FileIndex.keepOnly env.fileIndex (map fst targets))
  for_ targets \(tid, target) -> do
    followed <- map_member tid <$> readTVarIO env.followers
    unless followed do
      following <- async (liftIO (Follow.follow (run env) (follower env target) target))
      -- (If two of these ran at once: the one that got there first follows.)
      mine <- atomically do
        taken <- map_member tid <$> readTVar env.followers
        unless taken (modifyTVar' env.followers (map_insert tid following))
        pure (not taken)
      unless mine (cancel following)
  where
    run env action = runNoodleOS env action >>= either throwIO pure


-- | What following a target does with what it finds: every folder is noted,
-- and the index keeps how far it got (whether the target has been walked
-- whole, where its change feed was read to).
follower :: Env -> AnyTarget -> Follower NoodleOS
follower env target = Follower
  { listed = \dir files -> liftIO (for_ (Location.inside target dir) \at -> noted env at files)
  , around = \walk -> do
      walking True
      (walk >> liftIO (FileIndex.walked env.fileIndex tid)) `onException` walking False
  , cursor = liftIO (FileIndex.cursorOf env.fileIndex tid)
  , keep   = liftIO . FileIndex.keepCursor env.fileIndex tid
  }
  where
    tid = getTargetId target
    walking :: Bool -> NoodleOS ()
    walking going = atomically $ modifyTVar' env.fileIndex.status $
      map_alter (\s -> Just Status { walking = going, finished = s >>= (.finished) }) tid
