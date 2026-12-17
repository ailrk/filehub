-- | Logging in with a name and a password: a user's, as an admin made them
-- (Filehub.Users).
module Filehub.Auth.Simple
  ( authenticateSession
  , createActiveUser
  )
  where

import Filehub.Users (checkPassword)
import Filehub.Prelude
import Filehub.ActiveUser qualified as ActiveUser
import Filehub.ActiveUser (ActiveUser (..))
import Filehub.Auth.Types (authIdFromText, AuthId, Auth (..), Username(..))
import Filehub.Env (Env(..))
import Filehub.Session (SessionId, Session(..), modifySession, getSession)
import Filehub.Types (LoginForm (..))
import Prelude hiding (readFile)
import Filehub.Monad (Filehub)
import Control.Monad.Reader (asks)


authenticateSession :: SessionId -> LoginForm -> Filehub (Maybe Session)
authenticateSession sessionId (LoginForm username password) = do
  users <- asks (.users) >>= readTVarIO
  if checkPassword users username password then do
    let authId = authIdFromText username
    modifySession sessionId \s -> pure $ s { authId = (Just authId) }
    activeUser <- createActiveUser authId sessionId (Username username)
    ActiveUser.add activeUser
    Just <$> (getSession sessionId >>= atomically)
  else pure Nothing


createActiveUser :: AuthId -> SessionId -> Username -> Filehub ActiveUser
createActiveUser authId sessionId username = do
  now <- liftIO time_now
  pure ActiveUser
    { authId   = authId
    , loginAt  = now
    , sessions = [sessionId]
    , auth     = Simple username
    }
