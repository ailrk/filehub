{-# LANGUAGE PartialTypeSignatures #-}
{-# LANGUAGE NamedFieldPuns #-}
module Filehub.Server.UI.Platform.Mobile
  ( index
  , editorModal
  , toolBar
  , view
  )
  where

import Filehub.Prelude
import Data.ClientPath (AbsPath(..))
import Filehub.Server.UI.Platform.Common (sideBar)
import Filehub.Server.Util (withQueryParam)
import Filehub.Template (makeTemplateContext, runTemplate, TemplateContext(..))
import Filehub.Session (SessionId, Storage(..), getTargetViews, getRoot, makeStorageForTargetId, makeStorageForTarget, targetRoot, fromClientPathChecked, AllSelected(..), withSession, firstTargetId)
import Target.Types (TargetId, AnyTarget(..))
import Filehub.Session.Selected qualified as Selected
import Filehub.Sort (sortFiles)
import Filehub.Template.Mobile qualified as Template.Mobile
import Filehub.Types (ClientPath, Env(..))
import Lucid
import Prelude hiding (readFile)
import System.FilePath (takeFileName)
import Filehub.Monad (Filehub)
import Control.Monad.Reader (MonadReader (..))


index :: SessionId -> TargetId -> Filehub (Html ())
index sessionId targetId = do
  env         <- ask
  ctx         <- makeTemplateContext sessionId targetId
  sideBar'    <- sideBar sessionId targetId
  view'       <- view sessionId targetId
  toolBar'    <- toolBar sessionId targetId
  targetViews <- withSession sessionId \s -> getTargetViews env s

  AllSelected {count} <- atomically do
    Selected.getAllSelected targetViews

  pure $ runTemplate ctx (Template.Mobile.index sideBar' toolBar' view' count)


toolBar :: SessionId -> TargetId -> Filehub (Html ())
toolBar sessionId targetId = do
  ctx <- makeTemplateContext sessionId targetId
  pure $ runTemplate ctx (Template.Mobile.toolBar)


editorModal :: SessionId -> Maybe TargetId -> Maybe ClientPath -> Maybe TargetId -> Filehub (Html ())
editorModal sessionId mTargetId mClientPath mFileTargetId = do
  env <- ask
  navTargetId <- case mTargetId of
    Just tid -> pure tid
    Nothing  -> withSession sessionId \s -> pure (firstTargetId s)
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
  content      <- storage.read file
  let filename = coerce takeFileName p
  pure $ runTemplate ctx (Template.Mobile.editorModal (clientPath, filename) content)


view :: SessionId -> TargetId -> Filehub (Html ())
view sessionId targetId = do
  storage <- makeStorageForTargetId sessionId targetId
  ctx@TemplateContext{ sortedBy = order } <- makeTemplateContext sessionId targetId
  table <- do
    files   <- sortFiles order <$> storage.lsCwd
    pure $ runTemplate ctx (Template.Mobile.table files)
  pure $ Template.Mobile.view table
