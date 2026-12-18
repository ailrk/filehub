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
  , builtInName
  , methods
  , methodOf
  , passwordLogin
  ) where

import NoodleOS.Prelude
import NoodleOS.Access.Types (User(..), Users)
import NoodleOS.Auth.Plugin (AuthManifest(..), Verdict(..), verify)
import NoodleOS.Auth.Types (AuthId)
import NoodleOS.Users.State (MonadUsers(..), UserState(..))
import NoodleOS.Sidecar.Client (Plugin(..), PluginConfig(..))
import NoodleOS.Users (checkPassword, passwordUserId)


-- | Something that checks passwords.
data Method = Method
  { name  :: Text                                 -- ^ what a user's `provider` says
  , label :: Text                                 -- ^ what people call it
  , icon  :: Text
  , check :: Text -> Text -> IO Verdict           -- ^ is this password that name's?
  }


-- | noodleOS's own: the password an admin set, kept hashed with the user.
builtIn :: TVar Users -> Method
builtIn users = Method
  { name  = builtInName
  , label = "Password"
  , icon  = "bx-key"
  , check = \name password -> do
      known <- readTVarIO users
      pure (if checkPassword known name password then Accepted else Refused)
  }


-- | What the built-in method is called: a user with no `provider` signs in with it.
builtInName :: Text
builtInName = "password"


-- | Every method: noodleOS's own, and one for each auth plugin.
methods :: MonadUsers m => m [Method]
methods = do
  state <- userState
  pure (builtIn state.users : [ Method { name = p.config.typeName, label = p.manifest.label, icon = p.manifest.icon
                                       , check = verify p }
                              | p <- state.authPlugins ])


-- | The method that checks a user's password (for one who has a password at all).
methodOf :: User -> Text
methodOf user = fromMaybe builtInName user.provider


-- | Who logs in with this name and password: their id; or Left why not:
-- Nothing when it's simply wrong (which of the two isn't said), or what
-- kept it from being checked.
passwordLogin :: MonadUsers m => Text -> Text -> m (Either (Maybe Text) AuthId)
passwordLogin name password = do
  state <- userState
  users <- readTVarIO state.users
  let aid = passwordUserId name
  case map_lookup aid users of
    -- Someone who signs in with an email (through OIDC) has no password anywhere.
    Just user | isNothing user.email -> do
      found <- filter (\m -> m.name == methodOf user) <$> methods
      case found of
        method : _ -> liftIO (method.check name password) <&> \case
          Accepted        -> Right aid
          Refused         -> Left Nothing
          Unavailable why -> Left (Just ("Your password couldn't be checked: " <> why))
        -- Made through a plugin that's no longer in the config.
        [] -> pure (Left (Just "The way you sign in isn't set up any more: ask an admin"))
    _ -> pure (Left Nothing)
