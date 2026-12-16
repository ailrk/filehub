{-# LANGUAGE NamedFieldPuns #-}
module Filehub.Server.UI.Platform.Common
  ( sideBar
  , sidebarUsage
  )
  where

import Filehub.Prelude
import Filehub.Backend (targetUsage)
import Filehub.Monad (Filehub)
import Filehub.Session (SessionId, TargetView(..), getTargetViews, getTarget, withSession, TargetSessionData(..), Selected(..))
import Filehub.Template (runTemplate, makeTemplateContext)
import Filehub.Template.Common qualified as Template
import Lucid
import Control.Monad.Reader (ask)
import Target.Types (TargetId)


sideBar :: SessionId -> TargetId -> Filehub (Html ())
sideBar sessionId targetId = do
  env <- ask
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
      pure $ runTemplate ctx (Template.sideBar targets' currentTarget)


sidebarUsage :: SessionId -> TargetId -> Filehub (Html ())
sidebarUsage sessionId targetId = do
  env <- ask
  TargetView target _ <- withSession sessionId \s -> getTarget env s targetId
  Template.sidebarUsage <$> targetUsage target
