{-# LANGUAGE NamedFieldPuns #-}
{-# OPTIONS_GHC -Wno-orphans #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE UndecidableInstances #-}
-- |
-- Maintainer  :  jimmy@ailrk.com
-- Copyright   :  (c) 2025-present Jinyang yao
--
-- The effect of noodleos.
module NoodleOS.Monad
  ( runNoodleOS
  , forkNoodleOS
  , forkNoodleOS_
  , toIO
  , NoodleOS
  )
  where

import NoodleOS.Prelude
import Control.Monad.Reader
import NoodleOS.Env (Env(..))
import NoodleOS.Users.State (MonadUsers(..), UserState(..))
import NoodleOS.Error (NoodleOSError, toServerError)
import Servant (ServerError)
import Log (MonadLog(..), LogT, runLogT)
import Control.Service.Cache (MonadCache (..))
import Control.Service.LockManager (MonadLockManager (..))
import Control.Handle.Cache (Cache(..))
import Control.Handle.LockManager (LockManager(..))
import Prelude hiding (lookup)
import Control.Monad.Trans.Resource (MonadResource (..), ResourceT, runResourceT)
import Control.Monad.Base (MonadBase (..))


-- | The core Application monad.
--
-- `noodleOS` is a concrete reader monad and all capabilities including handles
-- and caches are based on `Env`. To test, swap `Env` with a stubbed one.
newtype NoodleOS a = NoodleOS
  { unNoodleOS :: ReaderT Env (LogT (ResourceT IO)) a
  } deriving newtype
    ( Functor
    , Applicative
    , Monad
    , MonadIO
    , MonadUnliftIO
    , MonadReader Env
    , MonadLog
    )


instance MonadBase b m => MonadBase b (ResourceT m) where
    liftBase = lift . liftBase
    {-# INLINE liftBase #-}


instance MonadResource m => MonadResource (LogT m) where
  liftResourceT = lift . liftResourceT
  {-# INLINE liftResourceT #-}


instance MonadResource NoodleOS where
    liftResourceT = NoodleOS . lift . lift . liftResourceT
    {-# INLINE liftResourceT #-}


-- | What the user layer keeps is the environment's.
instance MonadUsers NoodleOS where
  userState = asks \env -> UserState
    { users = env.users, avatars = env.avatars, authPlugins = env.authPlugins, store = env.store, events = env.userEvents }
  {-# INLINE userState #-}


instance MonadCache NoodleOS where
  cacheLookup key = do
    Cache{lookup} <- asks (.cache)
    liftIO $ lookup key
  {-# INLINE cacheLookup #-}

  cacheInsert key mDeps mTTL value = do
    Cache{insert} <- asks (.cache)
    liftIO $ insert key mDeps mTTL value
  {-# INLINE cacheInsert #-}

  cacheDelete key = do
    cache <- asks (.cache)
    liftIO $ cache.delete key
  {-# INLINE cacheDelete #-}

  cacheFlush = do
    cache <- asks (.cache)
    liftIO $ cache.flush
  {-# INLINE cacheFlush #-}


instance MonadLockManager NoodleOS where
  withLock key action = do
    LockManager {withLock = withLock'} <- asks (.lockManager)
    withRunInIO \run -> do
      withLock' key (run action)
  {-# INLINE withLock #-}

  withLocks keys action = do
    LockManager {withLocks = withLocks'} <- asks (.lockManager)
    withRunInIO \run -> do
      withLocks' keys (run action)
  {-# INLINE withLocks #-}


-- | Discharge the noodleOS stack into IO
runNoodleOS :: Env -> NoodleOS a -> IO (Either NoodleOSError a)
runNoodleOS env action = try
                      . runResourceT
                      . runLogT "noodleos" env.logger env.logLevel
                      . (`runReaderT` env)
                      . (.unNoodleOS)
                      $ action
{-# INLINE runNoodleOS #-}



-- | Fork a new threads runs the noodleos
-- forkNoodleOS :: Env -> noodleOS a -> IO (Async (Either NoodleOSError a))
forkNoodleOS :: MonadUnliftIO m => Env -> NoodleOS a -> m (Async (Either NoodleOSError a))
forkNoodleOS env = async . liftIO . runNoodleOS env
{-# INLINE forkNoodleOS #-}


forkNoodleOS_ :: MonadUnliftIO m => Env -> NoodleOS a -> m ()
forkNoodleOS_ env = void . forkNoodleOS env
{-# INLINE forkNoodleOS_ #-}


-- | Convenient helper to run noodleOS in IO, mapping errors to Servant ServerError.
toIO :: (ServerError -> IO a) -> Env -> NoodleOS a -> IO a
toIO onErr env action = do
  result <- runNoodleOS env action
  case result of
    Left err -> onErr (toServerError err)
    Right val -> pure val
{-# INLINE toIO #-}
