{-# LANGUAGE NamedFieldPuns #-}
module Filehub.Server.UI.Platform.Common
  ( sideBar
  , sidebarUsage
  )
  where

import Filehub.Prelude
import Data.ClientPath (AbsPath(..), Root(..))
import Data.DiskUsage (getDiskUsage, DiskUsage(..))
import Filehub.Monad (Filehub)
import Filehub.Session (SessionId, TargetView(..), getTargetViews, getTarget, withSession, TargetSessionData(..), Selected(..))
import Filehub.Storage.S3 qualified as S3
import Filehub.Template (runTemplate, makeTemplateContext)
import Filehub.Template.Common qualified as Template
import Lucid
import Control.Monad.Reader (ask)
import UnliftIO (tryAny)
import Target.File (FileSys, Target(..))
import Target.S3 (S3)
import Target.Types (TargetId, targetHandler, handleTarget)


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
  mUsage <- case handleTarget target
    [ targetHandler @FileSys \(FileBackend { root = Root (AbsPath p) }) -> Left p
    , targetHandler @S3      \s3                                         -> Right s3
    ] of
      Just (Left fsPath) -> getDiskUsage fsPath
      Just (Right s3)    -> either (const Nothing) (\used -> Just DiskUsage { total = 0, used })
                              <$> tryAny (S3.getBucketSize s3)
      Nothing            -> pure Nothing
  pure (Template.sidebarUsage mUsage)
