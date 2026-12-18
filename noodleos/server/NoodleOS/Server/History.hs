{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE ScopedTypeVariables #-}
module NoodleOS.Server.History (history) where

import NoodleOS.Prelude
import Control.Monad.Reader (ask)
import NoodleOS.Access (User(..))
import NoodleOS.Auth.Types (authIdKey)
import NoodleOS.Env (Env(..), hasNoLogin)
import NoodleOS.Server.Handler (ConfirmLogin)
import NoodleOS.History (HistoryEntry(..), getHistory)
import NoodleOS.Monad
import NoodleOS.Locale (phrase)
import NoodleOS.Session (SessionId, Session(..), sessionIsAdmin, withSession)
import NoodleOS.Template.History (historyModal)
import Lucid (Html)
import NoodleOS.Backend (TargetDisplay(..), targetDisplay)
import NoodleOS.Target.Types (AnyTarget)


targetLabel :: AnyTarget -> Text
targetLabel t = maybe "?" (.name) (targetDisplay t)


history :: SessionId -> ConfirmLogin -> NoodleOS (Html ())
history sessionId _ = do
  env     <- ask
  targets <- readTVarIO env.targets
  users   <- readTVarIO env.users
  admin   <- sessionIsAdmin sessionId
  (locale, me) <- withSession sessionId \s -> pure (s.locale, authIdKey <$> s.authId)
  entries <- liftIO (getHistory env.history)
  let labelOf tid = fromMaybe "?" (lookup tid targets >>= \t -> Just (targetLabel t))
      names = map_fromList [ (authIdKey aid, u.name) | (aid, u) <- map_toList users ]
      whoOf e = maybe "" (\k -> map_findWithDefault "(removed user)" k names) e.user
  pure if admin
    -- An admin sees everyone's, and whose each is (where there are logins at all).
    then historyModal (phrase locale) labelOf (if hasNoLogin env then Nothing else Just whoOf) entries
    -- Anyone else: their own.
    else historyModal (phrase locale) labelOf Nothing (filter (\e -> isJust me && e.user == me) entries)
