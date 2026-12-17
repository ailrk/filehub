-- | Logging in with a name and a password: a session becomes its user's
-- once the password is found to be theirs (NoodleOS.Auth.Method says by whom).
module NoodleOS.Auth.Simple
  ( authenticateSession
  , createActiveUser
  )
  where

import NoodleOS.Auth.Method (passwordLogin)
import NoodleOS.Prelude
import NoodleOS.ActiveUser qualified as ActiveUser
import NoodleOS.ActiveUser (ActiveUser (..))
import NoodleOS.Auth.Types (AuthId, Auth (..), Username(..))
import NoodleOS.Session (SessionId, Session(..), modifySession, getSession)
import NoodleOS.Types (LoginForm (..))
import Prelude hiding (readFile)
import NoodleOS.Monad (NoodleOS)


-- | The session, logged in; or Left why not (as `passwordLogin` says it).
authenticateSession :: SessionId -> LoginForm -> NoodleOS (Either (Maybe Text) Session)
authenticateSession sessionId (LoginForm username password) =
  passwordLogin username password >>= traverse \authId -> do
    modifySession sessionId \s -> pure $ s { authId = (Just authId) }
    activeUser <- createActiveUser authId sessionId (Username username)
    ActiveUser.add activeUser
    getSession sessionId >>= atomically


createActiveUser :: AuthId -> SessionId -> Username -> NoodleOS ActiveUser
createActiveUser authId sessionId username = do
  now <- liftIO time_now
  pure ActiveUser
    { authId   = authId
    , loginAt  = now
    , sessions = [sessionId]
    , auth     = Simple username
    }
