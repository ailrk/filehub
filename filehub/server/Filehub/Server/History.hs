{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE ScopedTypeVariables #-}
module Filehub.Server.History (history) where

import Filehub.Prelude
import Control.Monad.Reader (ask)
import Filehub.Access (User(..))
import Filehub.Auth.Types (SimpleAuthUserDB(..), Username(..), authIdFromText, authIdKey)
import Filehub.Env (Env(..), hasNoLogin)
import Filehub.Handler (ConfirmLogin)
import Filehub.History (HistoryEntry(..), getHistory)
import Filehub.Monad
import Filehub.Locale (phrase)
import Filehub.Session (SessionId, Session(..), sessionIsAdmin, withSession)
import Filehub.Template.History (historyModal)
import Lucid (Html)
import Filehub.Backend (TargetDisplay(..), targetDisplay)
import Target.Types (AnyTarget)


targetLabel :: AnyTarget -> Text
targetLabel t = maybe "?" (.name) (targetDisplay t)


history :: SessionId -> ConfirmLogin -> Filehub (Html ())
history sessionId _ = do
  env     <- ask
  targets <- readTVarIO env.targets
  users   <- readTVarIO env.users
  admin   <- sessionIsAdmin sessionId
  (locale, me) <- withSession sessionId \s -> pure (s.locale, authIdKey <$> s.authId)
  entries <- liftIO (getHistory env.history)
  let labelOf tid = fromMaybe "?" (lookup tid targets >>= \t -> Just (targetLabel t))
      SimpleAuthUserDB logins = env.simpleAuthUserDB
      -- Who an entry's user is: someone an admin made, or a login of the config.
      names = map_fromList $
        [ (authIdKey (authIdFromText n), n) | Username n <- map_keys logins ]
        <> [ (authIdKey aid, u.name) | (aid, u) <- map_toList users ]
      whoOf e = maybe "" (\k -> map_findWithDefault "(removed user)" k names) e.user
  pure if admin
    -- An admin sees everyone's, and whose each is (where there are logins at all).
    then historyModal (phrase locale) labelOf (if hasNoLogin env then Nothing else Just whoOf) entries
    -- Anyone else: their own.
    else historyModal (phrase locale) labelOf Nothing (filter (\e -> isJust me && e.user == me) entries)
