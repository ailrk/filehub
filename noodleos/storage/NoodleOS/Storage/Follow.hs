{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RankNTypes #-}
-- | Keeping up with a target: one driver for however the target tells of
-- changes (NoodleOS.Storage.Changes). Whoever follows is handed every folder
-- that may have changed, as it is now.
--
-- Every target is walked whole when following starts, and again now and
-- then: often where there's no other way to know, seldom (in case something
-- was missed) where the target says what changed. A target that doesn't
-- answer isn't walked until it does.
module NoodleOS.Storage.Follow
  ( Follower(..)
  , follow
  ) where

import NoodleOS.Prelude
import Control.Concurrent (threadDelay)
import Control.Monad (forever, replicateM_)
import Data.ClientPath (AbsPath, Root(..))
import Data.File (File(..), FileInfo, FileType(..), IsLink(..))
import NoodleOS.Backend (targetChanges, targetReachable, targetRoot, targetStorage)
import NoodleOS.Storage (MonadStorage, Storage(..))
import NoodleOS.Storage.Changes (Change(..), ChangeSource(..))
import NoodleOS.Target.Types (AnyTarget)
import UnliftIO.Async (race_)
import UnliftIO.Exception (catchAny, tryAny)
import UnliftIO.STM (swapTVar)


data Follower m = Follower
  { -- | What a folder holds now.
    listed :: AbsPath -> [FileInfo] -> m ()
    -- | Run around each walk of the whole target (to say it's going on, and when it ended).
  , around :: m () -> m ()
  }


-- | Seconds between two walks of a target that tells nothing: one on this
-- machine, and one that isn't (where each folder is a request).
walkLocalEvery, walkRemoteEvery :: Int
walkLocalEvery  = 30 * 60
walkRemoteEvery = 6 * 60 * 60

-- | Seconds between two walks of a target that says what changed: only in
-- case something was missed.
walkAnywayEvery :: Int
walkAnywayEvery = 6 * 60 * 60

-- | Seconds between asking a feed what changed, and between handing on what
-- a target pushed (so a file being written is one change a second, not hundreds).
askEvery, handOnEvery :: Int
askEvery    = 60
handOnEvery = 1

-- | A walk stops at this many files: a target larger than that is known as
-- far as the walk got (and wherever people have been).
walkAtMost :: Int
walkAtMost = 2000000


-- | Follow a target for as long as this runs (forever: cancel it to stop).
-- `run` runs one piece of work; each walk and each handful of changes is
-- one, so nothing is held open from one to the next. A target with no
-- storage of its own (Home) isn't followed.
follow :: forall m. MonadStorage m => (forall a. m a -> IO a) -> Follower m -> AnyTarget -> IO ()
follow run to target = for_ (targetStorage target) \(storage :: Storage m) -> do
  let root = coerce (targetRoot target) :: AbsPath

      -- Folders from these down, as they are now. One that can't be listed
      -- is passed over; links aren't followed (they'd go round, or out).
      below :: Int -> [AbsPath] -> m ()
      below _ [] = pure ()
      below seen (dir : rest)
        | seen >= walkAtMost = pure ()
        | otherwise = tryAny (storage.ls dir) >>= \case
            Left _      -> below seen rest
            Right files -> do
              to.listed dir files
              below (seen + length files) ([ f.path | f <- files, f.content == Dir, f.isLink == NotLink ] <> rest)

      heed :: Change -> m ()
      heed = \case
        Dirty dir -> tryAny (storage.ls dir) >>= traverse_ (to.listed dir)
        Below dir -> below 0 [dir]

      -- Nothing: on this machine. One that fails to say counts as not answering.
      reach :: IO (Maybe Bool)
      reach = either (const (Just False)) id <$> tryAny (run (targetReachable target))

      -- A whole walk, then `steps` times: wait, and whatever `changes` has by then. For ever.
      rounds :: Int -> Int -> IO [Change] -> IO ()
      rounds wait steps changes = forever do
        untilM ((/= Just False) <$> reach) (sleep 60)
        void (tryAny (run (to.around (below 0 [root]))))
        replicateM_ steps do
          sleep wait
          found <- changes
          unless (null found) (void (tryAny (run (traverse_ heed (set_toList (set_fromList found))))))

      walking = do
        local <- isNothing <$> reach
        let every = if local then walkLocalEvery else walkRemoteEvery
        rounds every 1 (pure [])

  case targetChanges target of
    NoSignal -> walking

    Since ask -> do
      cursor <- newIORef Nothing
      let changes = tryAny (run . ask =<< readIORef cursor) >>= \case
            Right (next, found) -> found <$ writeIORef cursor (Just next)
            Left _              -> pure []
      -- Where the feed is now, before the first walk: nothing between the two is missed.
      void changes
      rounds askEvery (walkAnywayEvery `div` askEvery) changes

    Pushed subscribe -> do
      pushed <- newTVarIO []
      let told    = run (subscribe (\change -> atomically (modifyTVar' pushed (change :))))
          changes = atomically (swapTVar pushed [])
      -- Not being told (no more watches to be had, say) leaves walking.
      race_ told (rounds handOnEvery (walkAnywayEvery `div` handOnEvery) changes) `catchAny` \_ -> pure ()
      walking
  where
    sleep seconds = threadDelay (seconds * 1000000)
    untilM cond wait = cond >>= \ok -> unless ok (wait >> untilM cond wait)
