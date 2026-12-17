-- | Logging in with a name and a password: a user's, as an admin made them
-- (NoodleOS.Users).
module NoodleOS.Auth.Simple
  ( authenticateSession
  , createActiveUser
  )
  where

import NoodleOS.Users (checkPassword)
import NoodleOS.Prelude
import NoodleOS.ActiveUser qualified as ActiveUser
import NoodleOS.ActiveUser (ActiveUser (..))
import NoodleOS.Auth.Types (authIdFromText, AuthId, Auth (..), Username(..))
import NoodleOS.Env (Env(..))
import NoodleOS.Session (SessionId, Session(..), modifySession, getSession)
import NoodleOS.Types (LoginForm (..))
import Prelude hiding (readFile)
import NoodleOS.Monad (NoodleOS)
import Control.Monad.Reader (asks)


authenticateSession :: SessionId -> LoginForm -> NoodleOS (Maybe Session)
authenticateSession sessionId (LoginForm username password) = do
  users <- asks (.users) >>= readTVarIO
  if checkPassword users username password then do
    let authId = authIdFromText username
    modifySession sessionId \s -> pure $ s { authId = (Just authId) }
    activeUser <- createActiveUser authId sessionId (Username username)
    ActiveUser.add activeUser
    Just <$> (getSession sessionId >>= atomically)
  else pure Nothing


createActiveUser :: AuthId -> SessionId -> Username -> NoodleOS ActiveUser
createActiveUser authId sessionId username = do
  now <- liftIO time_now
  pure ActiveUser
    { authId   = authId
    , loginAt  = now
    , sessions = [sessionId]
    , auth     = Simple username
    }
