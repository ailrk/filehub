module OidcSignInSpec (spec) where

import Filehub.Prelude
import Data.Aeson (Value(..))
import Data.Maybe (fromJust)
import Data.Time (UTCTime(..), fromGregorian)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Filehub.Access.Types qualified as Access
import Filehub.Auth.Types (Provider(..), Token(..))
import Filehub.Auth.Types qualified as OIDC
import Filehub.Users (oidcSignIn, oidcUserId)
import Network.URI (parseURI)
import Test.Hspec
import Web.JWT qualified as JWT


now :: UTCTime
now = UTCTime (fromGregorian 2026 12 17) 0


provider :: Provider
provider = Provider
  { name = "work", issuer = uri "https://id.example.com", clientId = "filehub", clientSecret = "-"
  , grantType = "authorization_code", allowedUsers = [], redirectURI = uri "https://files.example.com/cb"
  , requireVerifiedEmail = True, admins = ["boss@example.com"] }
  where uri = fromJust . parseURI


-- | A sign-in as the provider would send it: for this client, an hour left,
-- with these claims besides.
signIn :: [(Text, Value)] -> OIDC.User
signIn = signInFor "filehub" 3600

signInFor :: Text -> Integer -> [(Text, Value)] -> OIDC.User
signInFor audience secondsLeft claims =
  let key = JWT.hmacSecret "test"
      set = mempty
        { JWT.aud = Left <$> JWT.stringOrURI audience
        , JWT.exp = JWT.numericDate (utcTimeToPOSIXSeconds now + fromInteger secondsLeft)
        , JWT.unregisteredClaims = JWT.ClaimsMap (map_fromList claims) }
      token = fromJust (JWT.decodeAndVerifySignature (JWT.toVerify key) (JWT.encodeSigned key mempty set))
  in OIDC.User Token { idToken = token, accessToken = Nothing, refreshToken = Nothing, expiresIn = 3600, tokenType = "Bearer" }


user :: Maybe Text -> Access.User
user through = Access.User { name = "Ann", email = Just "ann@example.com", provider = through, password = Nothing, admin = False, grants = [] }

usersWith :: Access.User -> Access.Users
usersWith u = map_fromList [(oidcUserId "ann@example.com", u)]

verified, unverified, unsaid :: Text -> [(Text, Value)]
verified e   = [("email", String e), ("email_verified", Bool True)]
unverified e = [("email", String e), ("email_verified", Bool False)]
unsaid e     = [("email", String e)]


spec :: Spec
spec = describe "Signing in through OIDC" do
  let accepted = either (const False) (const True)

  it "a user an admin added, with a verified email, comes in as that user" do
    oidcSignIn provider (usersWith (user Nothing)) now (signIn (verified "Ann@Example.com"))
      `shouldBe` Right (oidcUserId "ann@example.com")

  it "an email no one added is refused; one the provider's admins name is an admin's" do
    accepted (oidcSignIn provider mempty now (signIn (verified "stranger@example.com"))) `shouldBe` False
    oidcSignIn provider mempty now (signIn (verified "boss@example.com")) `shouldBe` Right (oidcUserId "boss@example.com")

  it "an email the provider hasn't verified is refused, an admin's too" do
    accepted (oidcSignIn provider (usersWith (user Nothing)) now (signIn (unverified "ann@example.com"))) `shouldBe` False
    accepted (oidcSignIn provider mempty now (signIn (unverified "boss@example.com"))) `shouldBe` False

  it "a provider that doesn't say is refused, unless the config says to take its word" do
    let users = usersWith (user Nothing)
    accepted (oidcSignIn provider users now (signIn (unsaid "ann@example.com"))) `shouldBe` False
    let trusting = provider { requireVerifiedEmail = False }
    accepted (oidcSignIn trusting users now (signIn (unsaid "ann@example.com"))) `shouldBe` True
    -- Taking its word isn't ignoring it: "not verified" is still refused.
    accepted (oidcSignIn trusting users now (signIn (unverified "ann@example.com"))) `shouldBe` False

  it "a user added for one provider can't come in through another with the same email" do
    let users = usersWith (user (Just "work"))
        other = provider { name = "social", admins = [] }
    accepted (oidcSignIn provider users now (signIn (verified "ann@example.com"))) `shouldBe` True
    accepted (oidcSignIn other users now (signIn (verified "ann@example.com"))) `shouldBe` False
    -- Nor is one provider's admin an admin through another.
    accepted (oidcSignIn other mempty now (signIn (verified "boss@example.com"))) `shouldBe` False

  it "a token made for another app, or one that has expired, is refused" do
    let users = usersWith (user Nothing)
    accepted (oidcSignIn provider users now (signInFor "someone-else" 3600 (verified "ann@example.com"))) `shouldBe` False
    accepted (oidcSignIn provider users now (signInFor "filehub" (-60) (verified "ann@example.com"))) `shouldBe` False
