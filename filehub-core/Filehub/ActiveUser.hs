{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
module Filehub.ActiveUser
  ( ActiveUser(..)
  , Pool(..)
  , HasActiveUsers(..)
  , new
  , add
  , removeSession
  , lookupUser
  , restoreSession
  )
  where

import Filehub.Prelude
import Control.Monad.Reader (MonadReader, asks)
import Data.HashTable.IO (BasicHashTable)
import Data.HashTable.IO qualified as HashTable
import Filehub.Auth.Types (Auth, AuthId, authIdKey)
import Filehub.Session.Persist (StoredUser(..), storedUser, userAuth)
import Filehub.Store (Collection(..), getDoc, putDoc)
import Filehub.Session.Types (SessionId)
import Prelude hiding (readFile)


data ActiveUser = ActiveUser
  { authId   :: AuthId
  , loginAt  :: UTCTime
  , sessions :: [SessionId]
  , auth     :: Auth
  }


data Pool = Pool
  { pool  :: BasicHashTable AuthId ActiveUser
  , store :: Collection        -- ^ who's logged in, kept between runs (Filehub.Session.Persist)
  }


class HasActiveUsers env where
  getActiveUsersPool :: env -> Pool


new :: MonadIO m => Collection -> m Pool
new store = do
  table <- liftIO HashTable.new
  pure Pool { pool = table, store }


-- | Add a session for a user. If the user already exists (same AuthId from
-- a prior login on another device), appends the new session rather than
-- replacing the entry so all devices stay in the fan-out list.
add
  :: (MonadReader env m, HasActiveUsers env, MonadIO m)
  => ActiveUser -> m ()
add activeUser = do
  p <- asks getActiveUsersPool
  isNew <- liftIO $ HashTable.mutate p.pool activeUser.authId \mExisting -> case mExisting of
    Nothing       -> (Just activeUser, True)
    Just existing -> (Just existing { sessions = activeUser.sessions <> existing.sessions }, False)
  when isNew $ liftIO $
    putDoc p.store (authIdKey activeUser.authId) (storedUser activeUser.loginAt activeUser.auth)


-- | Remove one session from the user's session list. Deletes the user entry
-- entirely when no sessions remain.
removeSession
  :: (MonadReader env m, HasActiveUsers env, MonadIO m)
  => AuthId -> SessionId -> m ()
removeSession authId sessionId = do
  p <- asks getActiveUsersPool
  gone <- liftIO $ HashTable.mutate p.pool authId \mUser -> case mUser of
    Nothing   -> (Nothing, False)
    Just user ->
      let remaining = filter (/= sessionId) user.sessions
      in if null remaining
           then (Nothing, True)
           else (Just user { sessions = remaining }, False)
  when gone $ liftIO $ p.store.delete (authIdKey authId)


-- | A session restored from the store: its user, known again (from the store,
-- after a restart). False if the store doesn't know the user.
restoreSession
  :: (MonadReader env m, HasActiveUsers env, MonadIO m)
  => AuthId -> SessionId -> m Bool
restoreSession authId sessionId = do
  p <- asks getActiveUsersPool
  liftIO (HashTable.lookup p.pool authId) >>= \case
    Just user -> do
      liftIO $ HashTable.insert p.pool authId user { sessions = sessionId : user.sessions }
      pure True
    Nothing -> liftIO (getDoc (\_ -> pure ()) p.store (authIdKey authId)) >>= \case
      Nothing -> pure False
      Just stored -> do
        liftIO $ HashTable.insert p.pool authId ActiveUser
          { authId, loginAt = stored.loginAt, sessions = [sessionId], auth = userAuth stored }
        pure True


lookupUser
  :: (MonadReader env m, HasActiveUsers env, MonadIO m)
  => AuthId -> m (Maybe ActiveUser)
lookupUser authId = do
  p <- asks getActiveUsersPool
  liftIO $ HashTable.lookup p.pool authId
