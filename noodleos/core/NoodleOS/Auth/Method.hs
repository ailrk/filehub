{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
-- | Whose word noodleOS takes for a password.
--
-- A user logs in with their name and a password. What checks the password
-- is the user's *method*: noodleOS itself (the hash kept with the user), or
-- an auth plugin the admin made them through (NoodleOS.Auth.Plugin). The
-- login form is the same either way; the user's record says who to ask.
--
-- (Signing in through an OIDC provider is another road altogether: the
-- browser is sent to the provider and comes back. See NoodleOS.Auth.OIDC.)
module NoodleOS.Auth.Method
  ( Method(..)
  , builtIn
  , methods
  , methodOf
  , passwordLogin
  ) where

import NoodleOS.Prelude
import Control.Monad.Reader (ask)
import NoodleOS.Access.Types (User(..))
import NoodleOS.Auth.Plugin (AuthManifest(..), Verdict(..), verify)
import NoodleOS.Auth.Types (AuthId)
import NoodleOS.Env (Env(..))
import NoodleOS.Monad (NoodleOS)
import NoodleOS.Sidecar.Client (Plugin(..), PluginConfig(..))
import NoodleOS.Users (checkPassword, passwordUserId)


-- | Something that checks passwords.
data Method = Method
  { name  :: Text                                 -- ^ what a user's `provider` says
  , label :: Text                                 -- ^ what people call it
  , icon  :: Text
  , check :: Text -> Text -> NoodleOS Verdict     -- ^ is this password that name's?
  }


-- | noodleOS's own: the password an admin set, kept hashed with the user.
builtIn :: Method
builtIn = Method
  { name  = "password"
  , label = "Password"
  , icon  = "bx-key"
  , check = \name password -> do
      users <- readTVarIO . (.users) =<< ask
      pure (if checkPassword users name password then Accepted else Refused)
  }


-- | Every method: noodleOS's own, and one for each auth plugin.
methods :: NoodleOS [Method]
methods = do
  env <- ask
  pure (builtIn : [ Method { name = p.config.typeName, label = p.manifest.label, icon = p.manifest.icon
                           , check = \name password -> liftIO (verify p name password) }
                  | p <- env.authPlugins ])


-- | The method that checks a user's password (for one who has a password at all).
methodOf :: User -> Text
methodOf user = fromMaybe builtIn.name user.provider


-- | Who logs in with this name and password: their id; or Left why not:
-- Nothing when it's simply wrong (which of the two isn't said), or what
-- kept it from being checked.
passwordLogin :: Text -> Text -> NoodleOS (Either (Maybe Text) AuthId)
passwordLogin name password = do
  env   <- ask
  users <- readTVarIO env.users
  let aid = passwordUserId name
  case map_lookup aid users of
    -- Someone who signs in with an email (through OIDC) has no password anywhere.
    Just user | isNothing user.email -> do
      found <- filter (\m -> m.name == methodOf user) <$> methods
      case found of
        method : _ -> method.check name password <&> \case
          Accepted        -> Right aid
          Refused         -> Left Nothing
          Unavailable why -> Left (Just ("Your password couldn't be checked: " <> why))
        -- Made through a plugin that's no longer in the config.
        [] -> pure (Left (Just "The way you sign in isn't set up any more: ask an admin"))
    _ -> pure (Left Nothing)
