module Filehub.ActiveUser.Pool
  ( new
  , add
  , removeSession
  , lookupUser
  )
  where

import Filehub.Prelude
import Filehub.ActiveUser.Types qualified as ActiveUser
import Filehub.ActiveUser.Types (ActiveUser(..))
import Data.HashTable.IO qualified as HashTable
import Filehub.Env
import Filehub.Auth.Types (AuthId)
import Filehub.Monad (Filehub)
import Filehub.Session.Types.SessionId (SessionId)
import Control.Monad.Reader (asks)


new :: MonadIO m => m ActiveUser.Pool
new = do
  table <- liftIO HashTable.new
  pure $ ActiveUser.Pool table


-- | Add a session for a user. If the user already exists (same AuthId from
-- a prior login on another device), appends the new session rather than
-- replacing the entry so all devices stay in the fan-out list.
add :: ActiveUser -> Filehub ()
add activeUser = do
  ActiveUser.Pool pool <- asks (.activeUsers)
  liftIO $ HashTable.mutate pool activeUser.authId \mExisting -> case mExisting of
    Nothing       -> (Just activeUser, ())
    Just existing -> (Just existing { sessions = activeUser.sessions <> existing.sessions }, ())


-- | Remove one session from the user's session list. Deletes the user entry
-- entirely when no sessions remain.
removeSession :: AuthId -> SessionId -> Filehub ()
removeSession authId sessionId = do
  ActiveUser.Pool pool <- asks (.activeUsers)
  liftIO $ HashTable.mutate pool authId \mUser -> case mUser of
    Nothing   -> (Nothing, ())
    Just user ->
      let remaining = filter (/= sessionId) user.sessions
      in if null remaining
           then (Nothing, ())
           else (Just user { sessions = remaining }, ())


lookupUser :: AuthId -> Filehub (Maybe ActiveUser)
lookupUser authId = do
  ActiveUser.Pool pool <- asks (.activeUsers)
  liftIO $ HashTable.lookup pool authId
