{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
module NoodleOS.ActiveUser
  ( ActiveUser(..)
  , Pool(..)
  , HasActiveUsers(..)
  , new
  , add
  , removeSession
  , removeSessionFrom
  , lookupUser
  , restoreSession
  )
  where

import NoodleOS.Prelude
import Control.Concurrent.STM (stateTVar)
import Control.Monad.Reader (MonadReader, asks)
import NoodleOS.Auth.Types (Auth, AuthId, authIdKey)
import NoodleOS.Session.Persist (StoredUser(..), storedUser, userAuth)
import NoodleOS.Store (Collection(..), getDoc, putDoc)
import NoodleOS.Session.Types (SessionId)
import Prelude hiding (readFile)


data ActiveUser = ActiveUser
  { authId   :: AuthId
  , loginAt  :: UTCTime
  , sessions :: [SessionId]
  , auth     :: Auth
  }


data Pool = Pool
  { pool  :: TVar (Map AuthId ActiveUser)
  , store :: Collection        -- ^ who's logged in, kept between runs (NoodleOS.Session.Persist)
  }


class HasActiveUsers env where
  getActiveUsersPool :: env -> Pool


new :: MonadIO m => Collection -> m Pool
new store = do
  table <- newTVarIO mempty
  pure Pool { pool = table, store }


-- | Add a session for a user. If the user already exists (same AuthId from
-- a prior login on another device), appends the new session rather than
-- replacing the entry so all devices stay in the fan-out list.
add
  :: (MonadReader env m, HasActiveUsers env, MonadIO m)
  => ActiveUser -> m ()
add activeUser = do
  p <- asks getActiveUsersPool
  isNew <- atomically $ stateTVar p.pool \m -> case map_lookup activeUser.authId m of
    Nothing       -> (True, map_insert activeUser.authId activeUser m)
    Just existing -> (False, map_insert activeUser.authId existing { sessions = activeUser.sessions <> existing.sessions } m)
  when isNew $ liftIO $
    putDoc p.store (authIdKey activeUser.authId) (storedUser activeUser.loginAt activeUser.auth)


-- | Remove one session from the user's session list. Deletes the user entry
-- entirely when no sessions remain.
removeSession
  :: (MonadReader env m, HasActiveUsers env, MonadIO m)
  => AuthId -> SessionId -> m ()
removeSession authId sessionId = do
  p <- asks getActiveUsersPool
  liftIO (removeSessionFrom p authId sessionId)


-- | `removeSession`, given the pool.
removeSessionFrom :: Pool -> AuthId -> SessionId -> IO ()
removeSessionFrom p authId sessionId = do
  gone <- atomically $ stateTVar p.pool \m -> case map_lookup authId m of
    Nothing   -> (False, m)
    Just user ->
      let remaining = filter (/= sessionId) user.sessions
      in if null remaining
           then (True, map_delete authId m)
           else (False, map_insert authId user { sessions = remaining } m)
  when gone $ p.store.delete (authIdKey authId)


-- | A session restored from the store: its user, known again (from the store,
-- after a restart). False if the store doesn't know the user.
restoreSession
  :: (MonadReader env m, HasActiveUsers env, MonadIO m)
  => AuthId -> SessionId -> m Bool
restoreSession authId sessionId = do
  p <- asks getActiveUsersPool
  let addTo user = user { sessions = sessionId : filter (/= sessionId) user.sessions }
  known <- atomically $ stateTVar p.pool \m -> case map_lookup authId m of
    Just user -> (True, map_insert authId (addTo user) m)
    Nothing   -> (False, m)
  if known then pure True else
    liftIO (getDoc (\_ -> pure ()) p.store (authIdKey authId)) >>= \case
      Nothing -> pure False
      Just stored -> do
        let fresh = ActiveUser { authId, loginAt = stored.loginAt, sessions = [], auth = userAuth stored }
        atomically $ modifyTVar' p.pool (map_alter (Just . addTo . fromMaybe fresh) authId)
        pure True


lookupUser
  :: (MonadReader env m, HasActiveUsers env, MonadIO m)
  => AuthId -> m (Maybe ActiveUser)
lookupUser authId = do
  p <- asks getActiveUsersPool
  map_lookup authId <$> readTVarIO p.pool
