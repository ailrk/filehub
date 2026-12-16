{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE ScopedTypeVariables #-}
module Filehub.Server.History (history) where

import Filehub.Prelude
import Control.Monad.Reader (asks)
import Filehub.Env (Env(..))
import Filehub.Handler (ConfirmLogin)
import Filehub.History (getHistory)
import Filehub.Monad
import Filehub.Locale (phrase)
import Filehub.Session (SessionId, Session(..), withSession)
import Filehub.Template.History (historyModal)
import Lucid (Html)
import Filehub.Backend (TargetDisplay(..), targetDisplay)
import Target.Types (AnyTarget)


targetLabel :: AnyTarget -> Text
targetLabel t = maybe "?" (.name) (targetDisplay t)


history :: SessionId -> ConfirmLogin -> Filehub (Html ())
history sessionId _ = do
  h       <- asks (.history)
  targets <- liftIO . readTVarIO =<< asks (.targets)
  locale  <- withSession sessionId \(Session { locale = loc }) -> pure loc
  entries <- liftIO (getHistory h)
  let labelOf tid = fromMaybe "?" (lookup tid targets >>= \t -> Just (targetLabel t))
  pure (historyModal (phrase locale) labelOf entries)
