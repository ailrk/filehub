{-# LANGUAGE LambdaCase #-}
-- | Auth plugins: programs that check passwords for noodleOS (against LDAP, a
-- company directory, a file, …). They are started and spoken to like backend
-- plugins (NoodleOS.Sidecar.Client; README: "Auth plugins"); an auth plugin
-- says @"kind": "auth"@ in the handshake and answers one request, @verify@.
--
-- An admin makes a user "through" a plugin (the user's `provider`). From
-- then on the plugin, not noodleOS, says whether a password is theirs:
-- noodleOS keeps none for them.
module NoodleOS.Auth.Plugin
  ( AuthPlugin
  , AuthManifest(..)
  , Verdict(..)
  , authManifest
  , verify
  ) where

import NoodleOS.Prelude
import Data.Aeson (Object, Value(..), object, (.:), (.:?), (.=))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Parser)
import NoodleOS.Sidecar.Client (Plugin, requestEither)
import NoodleOS.Sidecar.Protocol (RpcError(..))


type AuthPlugin = Plugin AuthManifest


-- | What an auth plugin says about itself in the handshake.
data AuthManifest = AuthManifest
  { label :: Text   -- ^ what people call it: "Company directory"
  , icon  :: Text   -- ^ a boxicons class
  }


-- | What came of checking a password.
data Verdict
  = Accepted
  | Refused              -- ^ not their password (or no such person there)
  | Unavailable Text     -- ^ it couldn't be checked, and why


authManifest :: Object -> Parser AuthManifest
authManifest o = do
  kind <- o .:? "kind"
  when (kind /= Just ("auth" :: Text)) (fail "it isn't an auth plugin: its handshake doesn't say \"kind\": \"auth\"")
  AuthManifest <$> o .: "label" <*> (fromMaybe "bx-id-card" <$> o .:? "icon")


-- | Ask the plugin whether this is the person's password. Only a plain
-- @{"ok": true}@ accepts: anything unexpected is a failure to check, never
-- a yes.
verify :: AuthPlugin -> Text -> Text -> IO Verdict
verify plugin username password =
  requestEither plugin "verify" (object [ "username" .= username, "password" .= password ]) <&> \case
    Right (Object o) | Just (Bool ok) <- KeyMap.lookup "ok" o -> if ok then Accepted else Refused
    Right _ -> Unavailable "the auth plugin gave an answer noodleOS doesn't understand"
    Left e  -> Unavailable e.message
