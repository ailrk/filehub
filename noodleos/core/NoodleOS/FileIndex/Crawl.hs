{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TupleSections #-}
-- | Filling the index of file names (NoodleOS.FileIndex): each target is
-- walked, folder by folder, now and then. A target on this machine every
-- half hour; one that's somewhere else, where each folder is a request,
-- every six hours, and only while it answers. In between, the folders
-- people open keep themselves up to date.
module NoodleOS.FileIndex.Crawl
  ( walkDue
  ) where

import NoodleOS.Prelude
import Control.Monad.Reader (ask)
import Data.ClientPath (AbsPath, Root(..))
import Data.File (File(..), FileType(..), IsLink(..))
import NoodleOS.Backend (targetRoot)
import NoodleOS.Env (Env(..))
import NoodleOS.FileIndex (FileIndex(..), Status(..))
import NoodleOS.FileIndex qualified as FileIndex
import NoodleOS.Monad (NoodleOS, forkNoodleOS)
import NoodleOS.Session (isHome, targetStorageOf)
import NoodleOS.Storage (Storage(..))
import NoodleOS.Target.Types (AnyTarget, TargetId)
import UnliftIO.Exception (tryAny)


-- | Seconds between two walks of a target on this machine, and of one that isn't.
walkLocalEvery, walkRemoteEvery :: NominalDiffTime
walkLocalEvery  = 30 * 60
walkRemoteEvery = 6 * 60 * 60


-- | A walk stops at this many files: a target larger than that is searched
-- as far as the walk got (and wherever people have been).
walkAtMost :: Int
walkAtMost = 2000000


-- | Start a walk of every target that's due one, and forget the targets
-- that are gone. Run every minute or so: it only starts the walks.
walkDue :: NoodleOS ()
walkDue = do
  env     <- ask
  targets <- filter (not . isHome . snd) <$> readTVarIO env.targets
  liftIO (FileIndex.keepOnly env.fileIndex (map fst targets))
  now     <- liftIO time_now
  health  <- readTVarIO env.targetHealth
  for_ targets \(tid, target) -> do
    -- (Targets on this machine aren't in `health`: there's nothing to ask them.)
    let (answers, every) = maybe (True, walkLocalEvery) (, walkRemoteEvery) (map_lookup tid health)
    start <- atomically do
      status <- map_lookup tid <$> readTVar env.fileIndex.status
      let due = case status of
            Nothing                                     -> True
            Just Status { walking = True }              -> False
            Just Status { finished = Nothing }          -> True
            Just Status { finished = Just at }          -> now `time_diff` at >= every
      when (answers && due) $
        modifyTVar' env.fileIndex.status (map_insert tid Status { walking = True, finished = status >>= (.finished) })
      pure (answers && due)
    when start (void (forkNoodleOS env (walk tid target)))


-- | Every folder of the target, from its root down. A folder that can't be
-- listed is passed over; links aren't followed (they'd go round, or out).
walk :: TargetId -> AnyTarget -> NoodleOS ()
walk tid target = do
  env     <- ask
  storage <- targetStorageOf target
  let done :: Bool -> NoodleOS ()
      done whole = do
        now <- liftIO time_now
        atomically $ modifyTVar' env.fileIndex.status $ map_adjust
          (\s -> s { walking = False, finished = if whole then Just now else s.finished }) tid
      go :: Int -> [AbsPath] -> NoodleOS ()
      go _ [] = pure ()
      go seen (dir : rest)
        | seen >= walkAtMost = pure ()
        | otherwise = tryAny (storage.ls dir) >>= \case
            Left _      -> go seen rest
            Right files -> do
              liftIO (FileIndex.replaceFolder env.fileIndex tid dir files)
              go (seen + length files) ([ f.path | f <- files, f.content == Dir, f.isLink == NotLink ] <> rest)
  (go 0 [coerce (targetRoot target)] >> done True) `onException` done False
