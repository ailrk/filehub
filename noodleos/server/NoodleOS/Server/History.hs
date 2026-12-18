{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE ScopedTypeVariables #-}
module NoodleOS.Server.History (history, settingsHistory) where

import NoodleOS.Prelude
import Control.Monad.Reader (ask)
import NoodleOS.Access (User(..))
import NoodleOS.Auth.Types (authIdKey)
import NoodleOS.Env (Env(..), hasNoLogin)
import NoodleOS.Server.Handler (ConfirmLogin)
import NoodleOS.History (HistoryEntry(..), getHistory)
import NoodleOS.Monad
import NoodleOS.Locale (Phrase, phrase)
import NoodleOS.Session (SessionId, Session(..), sessionIsAdmin, withSession)
import NoodleOS.Template.History (historyModal, historyList)
import Lucid (Html)
import NoodleOS.Backend (TargetDisplay(..), targetDisplay)
import NoodleOS.Target.Types (AnyTarget, TargetId)


targetLabel :: AnyTarget -> Text
targetLabel t = maybe "?" (.name) (targetDisplay t)


-- | The history as a modal (phones).
history :: SessionId -> ConfirmLogin -> NoodleOS (Html ())
history sessionId _ = shown historyModal sessionId


-- | The history as Settings shows it.
settingsHistory :: SessionId -> ConfirmLogin -> NoodleOS (Html ())
settingsHistory sessionId _ = shown historyList sessionId


-- | What was done, for whoever asks: an admin sees everyone's, and whose each
-- is (where there are logins at all); anyone else their own.
shown :: (Phrase -> (TargetId -> Text) -> Maybe (HistoryEntry -> Text) -> [HistoryEntry] -> Html ()) -> SessionId -> NoodleOS (Html ())
shown draw sessionId = do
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
    then draw (phrase locale) labelOf (if hasNoLogin env then Nothing else Just whoOf) entries
    else draw (phrase locale) labelOf Nothing (filter (\e -> isJust me && e.user == me) entries)
