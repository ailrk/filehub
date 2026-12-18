{-# LANGUAGE NamedFieldPuns #-}
module NoodleOS.Server.UI.Platform.Common
  ( sideBar
  , sidebarUsage
  )
  where

import NoodleOS.Prelude
import NoodleOS.Backend (targetUsage)
import NoodleOS.Monad (NoodleOS)
import NoodleOS.Session (SessionId, sessionIsAdmin, TargetView(..), getTargetViews, getTarget, withSession, TargetSessionData(..), Selected(..))
import NoodleOS.Template (runTemplate, makeTemplateContext)
import NoodleOS.Template.Common qualified as Template
import Lucid
import Control.Monad.Reader (ask)
import NoodleOS.Target.Types (TargetId)


sideBar :: SessionId -> TargetId -> NoodleOS (Html ())
sideBar sessionId targetId = do
  env   <- ask
  admin <- sessionIsAdmin sessionId
  join $ withSession sessionId \s -> do
    targetViews   <- getTargetViews env s
    currentTarget <- getTarget env s targetId
    pure do
      ctx      <- makeTemplateContext sessionId targetId
      targets' <- for targetViews \(TargetView target td) -> do
        selected' <- readTVarIO td.selected
        let selCount = case selected' of
              Selected _ sels -> length sels + 1
              NoSelection     -> 0
        pure (target, selCount)
      pure $ runTemplate ctx (Template.sideBar admin targets' currentTarget)


sidebarUsage :: SessionId -> TargetId -> NoodleOS (Html ())
sidebarUsage sessionId targetId = do
  env <- ask
  TargetView target _ <- withSession sessionId \s -> getTarget env s targetId
  Template.sidebarUsage <$> targetUsage target
