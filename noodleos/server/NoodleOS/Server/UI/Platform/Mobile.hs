{-# LANGUAGE PartialTypeSignatures #-}
{-# LANGUAGE NamedFieldPuns #-}
module NoodleOS.Server.UI.Platform.Mobile
  ( index
  , editorModal
  , toolBar
  , view
  )
  where

import NoodleOS.Prelude
import NoodleOS.Location qualified as Location
import Data.ClientPath (AbsPath(..))
import NoodleOS.Server.UI.Platform.Common (sideBar)
import NoodleOS.Server.Util (withQueryParam)
import NoodleOS.Template (makeTemplateContext, runTemplate, TemplateContext(..))
import NoodleOS.Session (SessionId, TargetView(..), Storage(..), getTargetViews, getRoot, makeStorageForTargetId, makeStorageForTarget, targetRoot, fromClientPathChecked, AllSelected(..), withSession, firstTargetId, getAllSelected, lsCurrentDir)
import NoodleOS.Storage (readAll)
import NoodleOS.Target.Types (TargetId)
import NoodleOS.Sort (sortFiles)
import NoodleOS.Template.Mobile qualified as Template.Mobile
import NoodleOS.Types (ClientPath, Env(..))
import Lucid
import Prelude hiding (readFile)
import System.FilePath (takeFileName)
import NoodleOS.Monad (NoodleOS)
import Control.Monad.Reader (MonadReader (..))


index :: SessionId -> TargetId -> NoodleOS (Html ())
index sessionId targetId = do
  env         <- ask
  ctx         <- makeTemplateContext sessionId targetId
  sideBar'    <- sideBar sessionId targetId
  view'       <- view sessionId targetId
  toolBar'    <- toolBar sessionId targetId
  targetViews <- withSession sessionId \s -> getTargetViews env s

  AllSelected {count} <- atomically do
    getAllSelected targetViews

  pure $ runTemplate ctx (Template.Mobile.index sideBar' toolBar' view' count)


toolBar :: SessionId -> TargetId -> NoodleOS (Html ())
toolBar sessionId targetId = do
  ctx <- makeTemplateContext sessionId targetId
  pure $ runTemplate ctx (Template.Mobile.toolBar)


editorModal :: SessionId -> Maybe TargetId -> Maybe ClientPath -> Maybe TargetId -> NoodleOS (Html ())
editorModal sessionId mTargetId mClientPath mFileTargetId = do
  env <- ask
  navTargetId <- case mTargetId of
    Just tid -> pure tid
    Nothing  -> firstTargetId sessionId
  ctx <- makeTemplateContext sessionId navTargetId
  (root, storage) <- case mFileTargetId of
    Just tid -> do
      targets <- readTVarIO env.targets
      case lookup tid targets of
        Just anyTarget -> do
          s <- makeStorageForTarget sessionId anyTarget
          pure (targetRoot anyTarget, s)
        Nothing -> do
          r <- withSession sessionId \s -> getRoot env s navTargetId
          s <- makeStorageForTargetId sessionId navTargetId
          pure (r, s)
    Nothing -> do
      r <- withSession sessionId \s -> getRoot env s navTargetId
      s <- makeStorageForTargetId sessionId navTargetId
      pure (r, s)
  clientPath   <- withQueryParam mClientPath
  p            <- fromClientPathChecked root clientPath
  file         <- storage.get p
  content      <- readAll storage file
  let filename = coerce takeFileName p
  pure $ runTemplate ctx (Template.Mobile.editorModal (clientPath, filename) content)


view :: SessionId -> TargetId -> NoodleOS (Html ())
view sessionId targetId = do
  ctx@TemplateContext{ sortedBy = order, currentTarget = TargetView target _ } <- makeTemplateContext sessionId targetId
  table <- do
    files   <- sortFiles order <$> lsCurrentDir ctx.currentTarget
    pure $ runTemplate ctx (Template.Mobile.table files)
  pure $ Template.Mobile.view (Location.inside target ctx.currentDir) table
