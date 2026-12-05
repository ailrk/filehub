module Filehub.ActiveUser
  ( ActiveUser(..)
  , Pool(..)
  , HasActiveUsers(..)
  , new
  , add
  , removeSession
  , lookupUser
  )
  where

import Filehub.Prelude
import Control.Monad.Reader (MonadReader, asks)
import Data.HashTable.IO (BasicHashTable)
import Data.HashTable.IO qualified as HashTable
import Filehub.Auth.Types (Auth, AuthId)
import Filehub.Session.Types (SessionId)
import Prelude hiding (readFile)


data ActiveUser = ActiveUser
  { authId   :: AuthId
  , loginAt  :: UTCTime
  , sessions :: [SessionId]
  , auth     :: Auth
  }


data Pool = Pool
  { pool :: BasicHashTable AuthId ActiveUser
  }


class HasActiveUsers env where
  getActiveUsersPool :: env -> Pool


new :: MonadIO m => m Pool
new = do
  table <- liftIO HashTable.new
  pure $ Pool table


-- | Add a session for a user. If the user already exists (same AuthId from
-- a prior login on another device), appends the new session rather than
-- replacing the entry so all devices stay in the fan-out list.
add
  :: (MonadReader env m, HasActiveUsers env, MonadIO m)
  => ActiveUser -> m ()
add activeUser = do
  Pool pool <- asks getActiveUsersPool
  liftIO $ HashTable.mutate pool activeUser.authId \mExisting -> case mExisting of
    Nothing       -> (Just activeUser, ())
    Just existing -> (Just existing { sessions = activeUser.sessions <> existing.sessions }, ())


-- | Remove one session from the user's session list. Deletes the user entry
-- entirely when no sessions remain.
removeSession
  :: (MonadReader env m, HasActiveUsers env, MonadIO m)
  => AuthId -> SessionId -> m ()
removeSession authId sessionId = do
  Pool pool <- asks getActiveUsersPool
  liftIO $ HashTable.mutate pool authId \mUser -> case mUser of
    Nothing   -> (Nothing, ())
    Just user ->
      let remaining = filter (/= sessionId) user.sessions
      in if null remaining
           then (Nothing, ())
           else (Just user { sessions = remaining }, ())


lookupUser
  :: (MonadReader env m, HasActiveUsers env, MonadIO m)
  => AuthId -> m (Maybe ActiveUser)
lookupUser authId = do
  Pool pool <- asks getActiveUsersPool
  liftIO $ HashTable.lookup pool authId
