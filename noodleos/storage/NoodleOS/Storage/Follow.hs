{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RankNTypes #-}
-- | Keeping up with a target: one driver for however the target tells of
-- changes (NoodleOS.Storage.Changes). Whoever follows is handed every folder
-- that may have changed, as it is now.
--
-- A target is walked whole when following starts, and again now and then:
-- often where there's no other way to know, seldom (in case something was
-- missed) where the target says what changed. A target that doesn't answer
-- isn't walked until it does. The one time no walk starts it off: a change
-- feed whose cursor was kept from before, which just goes on from there.
module NoodleOS.Storage.Follow
  ( Follower(..)
  , Followed(..)
  , Pace(..)
  , follow
  , followWith
  , paceOf
  ) where

import NoodleOS.Prelude
import Control.Concurrent (threadDelay)
import Control.Monad (forever, replicateM_)
import Data.ClientPath (AbsPath, Root(..))
import Data.File (File(..), FileInfo, FileType(..), IsLink(..))
import NoodleOS.Backend (targetChanges, targetReachable, targetRoot, targetStorage)
import NoodleOS.Storage (MonadStorage, Storage(..))
import NoodleOS.Storage.Changes (Change(..), ChangeSource(..), Cursor)
import NoodleOS.Target.Types (AnyTarget)
import UnliftIO.Async (race_)
import UnliftIO.Exception (catchAny, tryAny)
import UnliftIO.STM (swapTVar)


-- | Whoever follows a target.
data Follower m = Follower
  { -- | What a folder holds now.
    listed :: AbsPath -> [FileInfo] -> m ()
    -- | Run around each walk of the whole target (to say it's going on, and when it ended).
  , around :: m () -> m ()
    -- | Where a change feed was read to, if that was kept (from before a restart, even).
  , cursor :: m (Maybe Cursor)
    -- | The feed has been read to here, and all before it handed on.
  , keep   :: Cursor -> m ()
  }


-- | What's followed: a target, as far as following it goes.
data Followed m = Followed
  { root    :: AbsPath
  , ls      :: AbsPath -> m [FileInfo]
  , changes :: ChangeSource m
    -- | Does it answer right now? Nothing: it's on this machine, there's nothing to ask.
  , reach   :: m (Maybe Bool)
  }


-- | How often, in seconds.
data Pace = Pace
  { walkEvery   :: Double   -- ^ between two walks of a target that tells nothing
  , probeEvery  :: Double   -- ^ between two walks of one whose folders have validators (cheap ones)
  , walkAnyway  :: Double   -- ^ between two whole walks of a target that says what changed: in case something was missed
  , askEvery    :: Double   -- ^ between asking a feed what changed
  , handOnEvery :: Double   -- ^ between handing on what was pushed (a file being written is one change in that time, not hundreds)
  , retryEvery  :: Double   -- ^ between looking whether a target that didn't answer does now
  }


-- | A target on this machine is walked every half hour if it can't be
-- watched; one that isn't, where each folder is a request, every six.
paceOf :: Bool -> Pace
paceOf local = Pace
  { walkEvery   = if local then 30 * 60 else 6 * 60 * 60
  , probeEvery  = 5 * 60
  , walkAnyway  = 6 * 60 * 60
  , askEvery    = 60
  , handOnEvery = 1
  , retryEvery  = 60
  }


-- | A walk stops at this many files: a target larger than that is known as
-- far as the walk got (and wherever people have been).
walkAtMost :: Int
walkAtMost = 2000000


-- | Follow a target for as long as this runs (forever: cancel it to stop).
-- A target with no storage of its own (Home) isn't followed.
follow :: forall m. MonadStorage m => (forall a. m a -> IO a) -> Follower m -> AnyTarget -> IO ()
follow run to target = for_ (targetStorage target) \(storage :: Storage m) -> do
  let reach = targetReachable target
  local <- either (const False) isNothing <$> tryAny (run reach)
  followWith run (paceOf local) to Followed
    { root = coerce (targetRoot target), ls = storage.ls, changes = targetChanges target, reach }


-- | `run` runs one piece of work; each walk and each handful of changes is
-- one, so nothing is held open from one to the next.
followWith :: forall m. MonadStorage m => (forall a. m a -> IO a) -> Pace -> Follower m -> Followed m -> IO ()
followWith run pace to followed = do
  validators <- newIORef map_empty
  let -- This folder and all under it, as they are now. A folder that can't
      -- be listed is passed over; links aren't followed (they'd go round, or
      -- out). True: all of it was seen.
      below :: (AbsPath -> m (Maybe Text)) -> IORef Int -> AbsPath -> m Bool
      below probe seen dir = do
        full   <- (>= walkAtMost) <$> readIORef seen
        now    <- either (const Nothing) id <$> tryAny (probe dir)
        before <- map_lookup dir <$> readIORef validators
        if | full                         -> pure False
           | isJust now && now == before  -> pure True
           | otherwise -> tryAny (followed.ls dir) >>= \case
               Left _      -> pure False
               Right files -> do
                 to.listed dir files
                 modifyIORef' seen (+ length files)
                 whole <- and <$> traverse (below probe seen) [ f.path | f <- files, f.content == Dir, f.isLink == NotLink ]
                 -- Only a folder seen whole can be passed over next time.
                 when whole (for_ now \v -> modifyIORef' validators (map_insert dir v))
                 pure whole

      heed :: Change -> m ()
      heed = \case
        Dirty dir -> tryAny (followed.ls dir) >>= traverse_ (to.listed dir)
        Below dir -> newIORef 0 >>= \seen -> void (below (\_ -> pure Nothing) seen dir)

      walkWith :: (AbsPath -> m (Maybe Text)) -> IO ()
      walkWith probe = do
        untilM ((/= Just False) . either (const (Just False)) id <$> tryAny (run followed.reach)) (sleep pace.retryEvery)
        void (tryAny (run (to.around (newIORef 0 >>= \seen -> void (below probe seen followed.root)))))

      wholeWalk :: IO ()
      wholeWalk = walkWith (\_ -> pure Nothing)

      -- `steps` times: pause, then `step`; then the whole target again. For ever.
      rounds :: IO () -> Int -> IO () -> IO ()
      rounds pause steps step = forever do
        replicateM_ (max 1 steps) (pause >> void (tryAny step))
        wholeWalk

      every :: Double -> Double -> Int
      every period gap = ceiling (period / gap)

      walking = wholeWalk >> rounds (sleep pace.walkEvery) 1 (pure ())

  case followed.changes of
    NoSignal -> walking

    Probe probe -> forever do
      -- Has the target validators at all (its top says)? Then it's walked
      -- often, passing over what hasn't moved; now and then they're let go
      -- of, for a walk that looks at everything. If not, it tells nothing.
      has <- either (const False) isJust <$> tryAny (run (probe followed.root))
      if has
        then do
          replicateM_ (every pace.walkAnyway pace.probeEvery) (walkWith probe >> sleep pace.probeEvery)
          writeIORef validators map_empty
        else wholeWalk >> sleep pace.walkEvery

    Since ask woken -> do
      -- Where the feed is, before the first walk: nothing between the two is
      -- missed. The cursor is kept once the walk is over, so a walk that was
      -- cut short is made again.
      from <- run to.cursor >>= \case
        Just kept -> pure (Just kept)
        Nothing   -> tryAny (run (ask Nothing)) >>= \case
          Left _         -> pure Nothing
          Right (now, _) -> Just now <$ (wholeWalk >> run (to.keep now))
      case from of
        -- A feed that can't even say where it is leaves walking.
        Nothing    -> walking
        Just start -> do
          at <- newIORef start
          -- Until it's time to ask, or the source says there's something to
          -- ask about (and then a moment more: what happens comes in bursts).
          let pause = race_ (sleep pace.askEvery)
                            ((run woken >> sleep pace.handOnEvery) `catchAny` \_ -> sleep pace.askEvery)
          rounds pause (every pace.walkAnyway pace.askEvery) do
            (next, found) <- run . ask . Just =<< readIORef at
            run (traverse_ heed (set_toList (set_fromList found)) >> to.keep next)
            writeIORef at next

    Pushed subscribe -> do
      pushed <- newTVarIO []
      let told = run (subscribe (\change -> atomically (modifyTVar' pushed (change :))))
          hear = wholeWalk >> rounds (sleep pace.handOnEvery) (every pace.walkAnyway pace.handOnEvery) do
            found <- atomically (swapTVar pushed [])
            unless (null found) (run (traverse_ heed (set_toList (set_fromList found))))
      -- Not being told (no more watches to be had, say) leaves walking.
      race_ told hear `catchAny` \_ -> pure ()
      walking
  where
    sleep seconds = threadDelay (round (seconds * 1000000))
    untilM cond retry = cond >>= \ok -> unless ok (retry >> untilM cond retry)
