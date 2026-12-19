{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TupleSections #-}
-- | Following a target (NoodleOS.Storage.Follow), with a made-up target for
-- each way one can tell of changes: the folders handed on are the ones that
-- may have changed, and no others.
module Test.Follow (spec) where

import NoodleOS.Prelude
import Data.ClientPath (AbsPath(..))
import Data.File (File(..), FileInfo, FileType(..), defaultFileInfo)
import NoodleOS.Monad (NoodleOS, runNoodleOS)
import NoodleOS.Storage.Changes (Change(..), ChangeSource(..))
import NoodleOS.Storage.Follow (Followed(..), Follower(..), Pace(..), followWith)
import Test.Hspec
import UnliftIO.Async (withAsync)
import Control.Monad (replicateM_)
import UnliftIO.Concurrent (newEmptyMVar, putMVar, takeMVar, threadDelay)
import Util.Env (defaultEnv)


-- | Everything quick: a walk every 0.3 s where that's all there is, a look
-- at what a source says every 0.05 s, and no walking "anyway" within a test.
quick :: Pace
quick = Pace { walkEvery = 0.3, probeEvery = 0.3, walkAnyway = 3600, askEvery = 0.05, handOnEvery = 0.05, retryEvery = 0.05 }


-- | A made-up target: "/" holds the folders "/a" and "/b", each a file.
data World = World
  { tree   :: IORef (Map FilePath [FilePath])   -- ^ a folder's entries (those that are keys are folders)
  , seen   :: IORef [FilePath]                  -- ^ the folders handed on, latest first
  , kept   :: IORef (Maybe Text)                -- ^ the cursor kept
  }

newWorld :: IO World
newWorld = World <$> newIORef (map_fromList [("/", ["/a", "/b"]), ("/a", ["/a/1"]), ("/b", ["/b/1"])]) <*> newIORef [] <*> newIORef Nothing

-- | Follow the world with this source for a while, doing `during` meanwhile.
following :: World -> ChangeSource NoodleOS -> IO a -> IO a
following = followingAt quick

followingAt :: Pace -> World -> ChangeSource NoodleOS -> IO a -> IO a
followingAt pace w source during = do
  env <- defaultEnv
  let run :: NoodleOS x -> IO x
      run m = runNoodleOS env m >>= either throwIO pure
      entries dir = do
        t <- readIORef w.tree
        pure [ (defaultFileInfo { path = AbsPath p, content = if map_member p t then Dir else Regular }) :: FileInfo
             | p <- map_findWithDefault [] dir t ]
      to = Follower
        { listed = \(AbsPath dir) _ -> modifyIORef' w.seen (dir :)
        , around = id
        , cursor = readIORef w.kept
        , keep   = writeIORef w.kept . Just
        }
      it' = Followed { root = AbsPath "/", ls = \(AbsPath d) -> entries d, changes = source, reach = pure (Just True) }
  withAsync (followWith run pace to it') \_ -> during

-- | The folders handed on since last asked, in order.
handedOn :: World -> IO [FilePath]
handedOn w = reverse <$> atomicModifyIORef' w.seen ([],)

moment :: IO ()
moment = threadDelay 150000

-- | A source that never says there's something to ask about.
never :: NoodleOS ()
never = liftIO (threadDelay maxBound)


spec :: Spec
spec = describe "following a target" do
  it "walks it whole, and again now and then, where it tells nothing" do
    w <- newWorld
    following w NoSignal do
      moment
      handedOn w `shouldReturn` ["/", "/a", "/b"]
      threadDelay 350000
      handedOn w `shouldReturn` ["/", "/a", "/b"]

  it "walks once, then hands on only what a change feed names; the cursor is kept as it's read" do
    w    <- newWorld
    feed <- newIORef [[Dirty (AbsPath "/b")]]
    let source = flip Since never \case
          Nothing -> pure ("c0", [])
          Just _  -> atomicModifyIORef' feed \case
            (next : later) -> (later, ("c1", next))
            []             -> ([], ("c1", []))
    following w source do
      moment
      -- The walk, then the one folder the feed named.
      handedOn w `shouldReturn` ["/", "/a", "/b", "/b"]
      readIORef w.kept `shouldReturn` Just "c1"

  it "goes on from a cursor that was kept, without walking" do
    w    <- newWorld
    writeIORef w.kept (Just "from-before")
    asked <- newIORef []
    let source = flip Since never \from -> do
          modifyIORef' asked (from :)
          pure ("c9", [ Dirty (AbsPath "/a") | from == Just "from-before" ])
    following w source do
      moment
      handedOn w `shouldReturn` ["/a"]
      (Just "from-before" `elem`) <$> readIORef asked `shouldReturn` True
      (Nothing `elem`) <$> readIORef asked `shouldReturn` False

  it "walks everything under a folder a feed says changed whole" do
    w <- newWorld
    writeIORef w.kept (Just "c")
    said <- newIORef False
    let source = flip Since never \_ -> do
          first <- not <$> atomicModifyIORef' said (True,)
          pure ("c", [ Below (AbsPath "/") | first ])
    following w source do
      moment
      handedOn w `shouldReturn` ["/", "/a", "/b"]

  it "asks a feed at once when the source says there's something to ask about" do
    w    <- newWorld
    writeIORef w.kept (Just "c")
    wake <- newEmptyMVar
    let source = Since (\_ -> pure ("c", [Dirty (AbsPath "/b")])) (takeMVar wake)
        slow   = quick { askEvery = 3600, walkAnyway = 360000 }
    followingAt slow w source do
      moment
      handedOn w `shouldReturn` []
      putMVar wake ()
      moment
      handedOn w `shouldReturn` ["/b"]

  it "walks once, then hands on what's pushed, each folder once however often it's named" do
    w    <- newWorld
    tell <- newEmptyMVar
    let source = Pushed \push -> putMVar tell push >> liftIO (threadDelay maxBound)
    following w source do
      push <- takeMVar tell
      moment
      handedOn w `shouldReturn` ["/", "/a", "/b"]
      env <- defaultEnv
      _ <- runNoodleOS env (replicateM_ 20 (push (Dirty (AbsPath "/a"))))
      moment
      handedOn w `shouldReturn` ["/a"]

  it "passes over a folder whose validator hasn't moved, and all under it" do
    w      <- newWorld
    stamps <- newIORef (map_fromList [("/", "r1"), ("/a", "a1"), ("/b", "b1")])
    let source = Probe \(AbsPath dir) -> map_lookup dir <$> readIORef stamps
    following w source do
      moment
      handedOn w `shouldReturn` ["/", "/a", "/b"]
      -- Nothing moved: the next walk lists nothing.
      threadDelay 350000
      handedOn w `shouldReturn` []
      -- Something under /b changed: its validator moved, and so did the root's.
      modifyIORef' stamps (map_insert "/b" "b2" . map_insert "/" "r2")
      threadDelay 350000
      handedOn w `shouldReturn` ["/", "/b"]

  it "walks a target with no validators as one that tells nothing: listing, not asking each folder" do
    w     <- newWorld
    asked <- newIORef (0 :: Int)
    let source = Probe \_ -> Nothing <$ modifyIORef' asked (+ 1)
    following w source do
      moment
      handedOn w `shouldReturn` ["/", "/a", "/b"]
      -- Only its top was asked.
      readIORef asked `shouldReturn` 1
