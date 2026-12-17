module Filehub.Auth.Simple
  ( matchesHash
  , validate
  , createSimpleAuthUserDB
  , authenticateSession
  , createActiveUser
  )
  where

import Filehub.Users (checkPassword)
import Filehub.Prelude
import Crypto.BCrypt qualified as BCrypt
import Filehub.ActiveUser qualified as ActiveUser
import Filehub.ActiveUser (ActiveUser (..))
import Filehub.Auth.Types (authIdFromText, AuthId, Auth (..), Username(..), PasswordHash(..), SimpleAuthUserDB(..), UserRecord(..))
import Filehub.Env (Env(..))
import Filehub.Session (SessionId, Session(..), modifySession, getSession)
import Filehub.Types (LoginForm (..))
import Prelude hiding (readFile)
import Filehub.Monad (Filehub)
import Control.Monad.Reader (asks)


-- | Whether a password is the one a hash was made of.
matchesHash :: PasswordHash -> ByteString -> Bool
matchesHash (PasswordHash h) = BCrypt.validatePassword h


validate :: Username -> ByteString -> SimpleAuthUserDB -> Bool
validate name password (SimpleAuthUserDB db) =
  case map_lookup name db of
    Just (PasswordHash hash) -> BCrypt.validatePassword hash password
    Nothing                  -> False


createSimpleAuthUserDB :: MonadIO m => [UserRecord] -> m SimpleAuthUserDB
createSimpleAuthUserDB loginInfo =
  case loginInfo of
    [] -> pure (SimpleAuthUserDB mempty)
    infos -> fromList infos
  where
    fromList xs = liftIO $ do
      infos <- forM xs \(UserRecord u p) -> do
        let username = Username (txt_pack u)
        mHash <- BCrypt.hashPasswordUsingPolicy BCrypt.slowerBcryptHashingPolicy (bs_packChars p)
        pure $ maybeToList (fmap (\hash -> (username, PasswordHash hash)) mHash)
      pure
        . SimpleAuthUserDB
        . map_fromList
        . mconcat
        $ infos


-- | Handle the simple authetication login.
authenticateSession :: SessionId -> LoginForm -> Filehub (Maybe Session)
authenticateSession sessionId (LoginForm username password) = do
  db <- asks (.simpleAuthUserDB)
  users <- asks (.users) >>= readTVarIO
  let username' =  Username username
  -- A login of the config file, or a user an admin made. A name the config
  -- has is the config's alone: a user of the same name (made before the
  -- config had it) is the same identity, and their password must not be a
  -- second way in as that admin.
  let SimpleAuthUserDB logins = db
      accepted | map_member username' logins = validate username' (txt_encode password) db
               | otherwise                   = checkPassword users username password
  if accepted then do
    let authId = authIdFromText (coerce username')
    modifySession sessionId \s -> pure $ s { authId = (Just authId) }
    activeUser <- createActiveUser authId sessionId username'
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
