-- | Signing in to Google. A target names a credentials file in one of Google's
-- own formats:
--
-- * a service account key (`"type": "service_account"`), from the Cloud
--   console; with `subject`, acting as a user of the domain (domain-wide
--   delegation);
-- * an `authorized_user` file: a refresh token for a person's own Drive, made
--   by `noodleos-gdrive login` (or `gcloud auth application-default login`).
--
-- Access tokens are kept until a minute before they expire.
module NoodleOS.GDrive.Auth
  ( Credentials(..)
  , Tokens
  , driveScope
  , readCredentials
  , credentialsFrom
  , newTokens
  , accessToken
  , forgetToken
  , requestToken
  ) where

import Control.Concurrent.MVar (MVar, modifyMVar, modifyMVar_, newMVar)
import Control.Exception (IOException, throwIO, try)
import Crypto.PubKey.RSA (PrivateKey)
import Data.Aeson (FromJSON(..), Value(Object), (.:), (.:?), withObject)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson qualified as Aeson
import Data.Aeson.Types (parseEither)
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time.Clock (UTCTime, addUTCTime, getCurrentTime)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import NoodleOS.GDrive.Http (backoff, retryable)
import NoodleOS.Sidecar.Plugin (PluginError(..), failWith)
import Network.HTTP.Client
import Network.HTTP.Types (Status(..))
import Web.JWT qualified as JWT


driveScope :: Text
driveScope = "https://www.googleapis.com/auth/drive"


data Credentials
  = ServiceAccount
      { email    :: Text
      , keyId    :: Maybe Text
      , key      :: PrivateKey
      , tokenUri :: Text
      , subject  :: Maybe Text      -- ^ the user to act as
      }
  | AuthorizedUser
      { clientId     :: Text
      , clientSecret :: Text
      , refreshToken :: Text
      , tokenUri     :: Text
      }


defaultTokenUri :: Text
defaultTokenUri = "https://oauth2.googleapis.com/token"


-- | Read a credentials file. Its contents never appear in an error: it holds secrets.
readCredentials :: FilePath -> Maybe Text -> IO Credentials
readCredentials path subject = do
  bytes <- try (LBS.readFile path) >>= \case
    Left (_ :: IOException) -> failWith "invalid_path" ("can't read the credentials file " <> T.pack path)
    Right b -> pure b
  v <- maybe (failWith "invalid_path" (T.pack path <> " isn't a Google credentials file: not JSON")) pure (Aeson.decode bytes :: Maybe Value)
  -- The file the Cloud console downloads for an OAuth client is what signs
  -- you in, not what a target uses: say so.
  case v of
    Object o | any (`KeyMap.member` o) ["installed", "web"] -> failWith "invalid_path" $
      T.pack path <> " is an OAuth client file, which signs you in, not credentials. Set it as the target's "
      <> "client instead and sign in from noodleOS, or run `noodleos-gdrive login " <> T.pack path <> " gdrive.json` "
      <> "and set credentials to gdrive.json."
    _ -> pure ()
  credentialsFrom (T.pack path <> " isn't a Google credentials file") subject v


-- | Credentials from their JSON: a file's, or what a sign-in made
-- (NoodleOS.GDrive.Login.exchange). `what` starts the error if it isn't.
credentialsFrom :: Text -> Maybe Text -> Value -> IO Credentials
credentialsFrom what subject v = do
  let bad why = failWith "invalid_path" (what <> ": " <> why)
  case parseEither parser v of
    Left e -> bad (T.pack (lastLine e))
    Right (Left (email, keyId, pem, tokenUri)) ->
      case JWT.readRsaSecret (TE.encodeUtf8 pem) of
        Nothing  -> bad "its private_key isn't an RSA key"
        Just key -> pure ServiceAccount { email, keyId, key, tokenUri, subject }
    Right (Right c) -> pure c
  where
    lastLine = reverse . takeWhile (/= ':') . reverse
    parser = withObject "credentials" \o -> do
      typ <- o .: "type"
      case typ :: Text of
        "service_account" -> do
          email <- o .: "client_email"
          keyId <- o .:? "private_key_id"
          pem   <- o .: "private_key"
          uri   <- fromMaybe defaultTokenUri <$> o .:? "token_uri"
          pure (Left (email, keyId, pem, uri))
        "authorized_user" -> do
          clientId     <- o .: "client_id"
          clientSecret <- o .: "client_secret"
          refreshToken <- o .: "refresh_token"
          tokenUri     <- fromMaybe defaultTokenUri <$> o .:? "token_uri"
          pure (Right AuthorizedUser { clientId, clientSecret, refreshToken, tokenUri })
        other -> fail ("type is " <> T.unpack other <> ", not service_account or authorized_user")


data Tokens = Tokens
  { manager     :: Manager
  , credentials :: Credentials
  , current     :: MVar (Maybe (Text, UTCTime))
  }


newTokens :: Manager -> Credentials -> IO Tokens
newTokens manager credentials = Tokens manager credentials <$> newMVar Nothing


-- | A token good for at least another minute; one refresh at a time.
accessToken :: Tokens -> IO Text
accessToken t = modifyMVar t.current \cached -> do
  now <- getCurrentTime
  case cached of
    Just (tok, expires) | addUTCTime 60 now < expires -> pure (cached, tok)
    _ -> do
      (tok, life) <- requestToken t.manager t.credentials
      pure (Just (tok, addUTCTime (fromIntegral life) now), tok)


forgetToken :: Tokens -> IO ()
forgetToken t = modifyMVar_ t.current (const (pure Nothing))


newtype TokenAnswer = TokenAnswer (Text, Int)

instance FromJSON TokenAnswer where
  parseJSON = withObject "token" \o -> do
    tok  <- o .: "access_token"
    life <- fromMaybe 3600 <$> o .:? "expires_in"
    pure (TokenAnswer (tok, life))


-- | A new access token, and how many seconds it's good for.
requestToken :: Manager -> Credentials -> IO (Text, Int)
requestToken manager creds = do
  now <- getCurrentTime
  form <- case creds of
    AuthorizedUser { clientId, clientSecret, refreshToken } -> pure
      [ ("grant_type", "refresh_token"), ("client_id", clientId), ("client_secret", clientSecret), ("refresh_token", refreshToken) ]
    ServiceAccount { email, keyId, key, tokenUri, subject } -> do
      let secs = truncate (utcTimeToPOSIXSeconds now) :: Integer
          claims = mempty
            { JWT.iss = JWT.stringOrURI email
            , JWT.aud = Left <$> JWT.stringOrURI tokenUri
            , JWT.iat = JWT.numericDate (fromIntegral secs)
            , JWT.exp = JWT.numericDate (fromIntegral (secs + 3600))
            , JWT.sub = subject >>= JWT.stringOrURI
            , JWT.unregisteredClaims = JWT.ClaimsMap (Map.fromList [ ("scope", Aeson.String driveScope) ])
            }
          header = mempty { JWT.typ = Just "JWT", JWT.alg = Just JWT.RS256, JWT.kid = keyId }
      pure [ ("grant_type", "urn:ietf:params:oauth:grant-type:jwt-bearer"), ("assertion", JWT.encodeSigned (JWT.EncodeRSAPrivateKey key) header claims) ]
  go form (0 :: Int)
  where
    go form attempt = do
      req <- urlEncodedBody [ (TE.encodeUtf8 k, TE.encodeUtf8 v) | (k, v) <- form ] <$> parseRequest (T.unpack creds.tokenUri)
      r <- try (httpLbs req manager)
      case r of
        Left (e :: HttpException)
          | attempt < 3 -> backoff attempt >> go form (attempt + 1)
          | otherwise   -> failWith "unavailable" ("can't reach Google to sign in: " <> T.pack (take 300 (show e)))
        Right resp -> do
          let code = statusCode (responseStatus resp)
          if | code == 200 -> case Aeson.decode (responseBody resp) of
                 Just (TokenAnswer a) -> pure a
                 Nothing -> failWith "internal" "Google's sign-in answered oddly"
             | retryable code (responseBody resp) && attempt < 3 -> backoff attempt >> go form (attempt + 1)
             | otherwise -> throwIO PluginError
                 { kind = "denied"
                 , message = "Google refused the credentials: " <> oauthError (responseBody resp) }

    oauthError bytes = case Aeson.decode bytes >>= parseMaybe' of
      Just (e, d) -> e <> maybe "" (": " <>) d
      Nothing     -> "error"
    parseMaybe' v = either (const Nothing) Just (parseEither (withObject "error" \o -> (,) <$> o .: "error" <*> o .:? "error_description") v)
