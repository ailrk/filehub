{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE StandaloneDeriving #-}
module Filehub.Auth.Types
  ( -- * AuthId
    AuthId(..)
  , authIdFromText
  , authIdKey
  , authIdFromKey
    -- * Auth
  , Auth(..)
    -- * Simple auth
  , Username(..)
  , PasswordHash(..)
  , SimpleAuthUserDB(..)
  , UserRecord(..)
    -- * OIDC auth
  , Provider(..)
  , OIDCAuthProviders(..)
  , TokenUnverified(..)
  , Token(..)
  , User(..)
  , Authorization(..)
  , WellKnownConfig(..)
  , OIDCState(..)
  , CodeVerifier(..)
  , AuthUrl(..)
  , OIDCCode(..)
  , OIDCFlow(..)
  , SomeOIDCFlow(..)
  , Inited
  , AuthRequestPrepared
  , CallbackCalled
  , TokenExchanged
  , TokenVerified
  , SessionAuthenticated
  )
  where

import Filehub.Prelude
import Crypto.Hash.SHA256 qualified as SHA256
import Data.Aeson (FromJSON)
import Data.Aeson qualified as Aeson
import Data.Hashable (Hashable)
import Data.UUID (UUID)
import Data.UUID qualified as UUID
import GHC.Records (HasField(..))
import Network.URI (URI(..))
import Prelude hiding (init, readFile)
import Servant.Conduit ()
import Text.Debug (Debug(..))
import Web.JWT (JWT, VerifiedJWT, JWTClaimsSet(..))
import Web.JWT qualified as JWT


--------------------------------------------------------------------------------
-- AuthId

newtype AuthId = AuthId UUID
  deriving (Show, Eq, Ord)
  deriving newtype (Hashable)


-- | An AuthId as the state file's key, and back.
authIdKey :: AuthId -> Text
authIdKey (AuthId uuid) = UUID.toText uuid

authIdFromKey :: Text -> Maybe AuthId
authIdFromKey = fmap AuthId . UUID.fromText


-- | Derive a stable AuthId from an identity string (username or OIDC sub).
-- Uses the first 16 bytes of SHA256 to produce a deterministic UUID.
authIdFromText :: Text -> AuthId
authIdFromText t =
  let digest = SHA256.hash (txt_encode t)
  in AuthId $ fromMaybe (error "unreachable") $ UUID.fromByteString (lBS_fromStrict (bs_take 16 digest))


--------------------------------------------------------------------------------
-- Auth

data Auth
  = Simple Username
  | OIDC User
  deriving (Generic, Debug)


--------------------------------------------------------------------------------
-- Simple auth

newtype Username = Username Text
  deriving (Show, Eq, Ord)
  deriving newtype (Hashable)


newtype PasswordHash = PasswordHash ByteString deriving (Show, Eq, Ord)


newtype SimpleAuthUserDB = SimpleAuthUserDB (Map Username PasswordHash) deriving (Show, Eq)


-- | A single user record
data UserRecord = UserRecord
  { username :: String
  , password :: String
  }
  deriving (Show, Eq)


instance Debug Username where         debug = show
instance Debug PasswordHash where     debug = show
instance Debug SimpleAuthUserDB where debug = show
instance Debug UserRecord where       debug = show


--------------------------------------------------------------------------------
-- OIDC auth

newtype OIDCState    = OIDCState Text
newtype CodeVerifier = CodeVerifier Text
newtype AuthUrl      = AuthUrl URI
newtype OIDCCode     = OIDCCode Text


data Inited
data AuthRequestPrepared
data CallbackCalled
data TokenExchanged
data TokenVerified
data SessionAuthenticated


-- | Return value of Wellknown URI registry
-- https://openid.net/specs/openid-connect-discovery-1_0.html#IANA
data WellKnownConfig f = WellKnownConfig
  { issuer                                :: f URI
  , authorization_endpoint                :: f URI
  , token_endpoint                        :: f URI
  , jwks_uri                              :: f URI
  , response_types_supported              :: f [Text]
  , subject_types_supported               :: f [Text]
  , id_token_signing_alg_values_supported :: f [Text]
  , userinfo_endpoint                     :: (Maybe Text)
  , end_session_endpoint                  :: (Maybe Text)
  } deriving (Generic)
deriving instance Show (WellKnownConfig Maybe)
deriving instance Show (WellKnownConfig Identity)
instance FromJSON (WellKnownConfig Maybe)


-- | The OIDC stages
data OIDCFlow s where
  Inited               :: Provider -> OIDCFlow Inited
  AuthRequestPrepared  :: Provider -> WellKnownConfig Identity -> OIDCState -> CodeVerifier -> AuthUrl -> OIDCFlow AuthRequestPrepared
  CallbackCalled       :: Provider -> WellKnownConfig Identity -> CodeVerifier -> OIDCCode -> OIDCFlow CallbackCalled
  TokenExchanged       :: Provider -> WellKnownConfig Identity -> TokenUnverified -> OIDCFlow TokenExchanged
  TokenVerified        :: Provider -> Token -> OIDCFlow TokenVerified
  SessionAuthenticated :: OIDCFlow SessionAuthenticated


data SomeOIDCFlow = forall s . SomeOIDCFlow (OIDCFlow s)


-- | Unveried token from the IdP
data TokenUnverified = TokenUnverified
  { id_token      :: Text
  , access_token  :: Maybe Text
  , refresh_token :: Maybe Text
  , expires_in    :: Int
  , token_type    :: Text
  }
  deriving (Show, Eq, Generic)
instance FromJSON TokenUnverified


-- | Verified Token from the IdP
data Token = Token
  { idToken      :: JWT VerifiedJWT
  , accessToken  :: Maybe Text
  , refreshToken :: Maybe Text
  , expiresIn    :: Int
  , tokenType    :: Text
  }
  deriving (Show, Generic, Debug)


-- | User is a newtype wrapper over the token, which provies all necessary user information through
-- the JWT claim set. User has a set of virtual record fields that simplifies the access of the JWT claims
-- of `.idToken` of `Token`.
newtype User = User Token
  deriving (Show, Generic)


instance Debug User


instance HasField "iss" User (Maybe Text) where
  getField (User (Token { idToken })) = JWT.stringOrURIToText <$> (JWT.claims idToken).iss

instance HasField "sub" User (Maybe Text) where
  getField (User (Token { idToken })) = JWT.stringOrURIToText <$> (JWT.claims idToken).sub

instance HasField "exp" User (Maybe UTCTime) where
  getField (User (Token { idToken })) = time_posixToUTC . JWT.secondsSinceEpoch <$> (JWT.claims idToken).exp

-- | Who the token was issued for: the client ids.
instance HasField "aud" User [Text] where
  getField (User (Token { idToken })) = case (JWT.claims idToken).aud of
    Nothing         -> []
    Just (Left a)   -> [JWT.stringOrURIToText a]
    Just (Right as) -> map JWT.stringOrURIToText as

instance HasField "iat" User (Maybe UTCTime) where
  getField (User (Token { idToken })) = time_posixToUTC . JWT.secondsSinceEpoch <$> (JWT.claims idToken).iat

-- Standard OIDC profile claims (scope "openid profile email"); absent if the
-- provider doesn't send them.
instance HasField "name" User (Maybe Text) where
  getField = textClaim "name"

instance HasField "preferredUsername" User (Maybe Text) where
  getField = textClaim "preferred_username"

instance HasField "email" User (Maybe Text) where
  getField = textClaim "email"

-- | What the provider says of the email: checked, or not. Nothing when it
-- doesn't say (some send "true" as text).
instance HasField "emailVerified" User (Maybe Bool) where
  getField (User (Token { idToken })) =
    case map_lookup "email_verified" (JWT.unClaimsMap (JWT.unregisteredClaims (JWT.claims idToken))) of
      Just (Aeson.Bool b)   -> Just b
      Just (Aeson.String t) -> Just (txt_toLower t == "true")
      _                     -> Nothing

instance HasField "picture" User (Maybe Text) where
  getField = textClaim "picture"

textClaim :: Text -> User -> Maybe Text
textClaim key (User (Token { idToken })) =
  case map_lookup key (JWT.unClaimsMap (JWT.unregisteredClaims (JWT.claims idToken))) of
    Just (Aeson.String t) | not (txt_null t) -> Just t
    _                                        -> Nothing

instance HasField "accessToken"  User (Maybe Text) where
  getField (User (Token { accessToken })) = accessToken

instance HasField "refreshToken" User (Maybe Text) where
  getField (User (Token { refreshToken })) = refreshToken


-- | A subset of the OIDC authorization endpoint query parameters.
-- https://openid.net/specs/openid-connect-core-1_0.html#AuthorizationEndpoint
data Authorization = Authorization
  { responseType        :: Text
  , clientId            :: Text
  , redirectUri         :: Text
  , scope               :: Text
  , state               :: Text
  , nonce               :: Text
  , codeChallenge       :: Maybe Text
  , codeChallengeMethod :: Maybe Text
  }


-- | OIDC Provider
data Provider = Provider
  { name         :: Text
  , issuer       :: URI
  , clientId     :: Text
  , clientSecret :: Text
  , grantType    :: Text
  , allowedUsers :: [Text]
  , redirectURI  :: URI
    -- | Take an email only when the provider says it's verified
    -- (`email_verified: true`). Off only for a provider known to check its
    -- users' emails without saying so.
  , requireVerifiedEmail :: Bool
    -- | Emails that are admins when they sign in through this provider
    -- (lower case; the config's top-level `admins` are in every provider's).
  , admins       :: [Text]
  }
  deriving (Show, Eq)


newtype OIDCAuthProviders = OIDCAuthProviders [Provider]
  deriving (Show, Eq)
