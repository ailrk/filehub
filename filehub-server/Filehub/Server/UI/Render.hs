{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE PartialTypeSignatures #-}
-- |
-- Maintainer  :  jimmy@ailrk.com
-- Copyright   :  (c) 2025-present Jinyang yao
--
-- Utilities for Server.
module Filehub.Server.UI.Render
  ( index
  , view
  , sideBar
  , toolBar
  , controlPanel
  , editorModal
  , entry
  , entries
  , UIPartialUpdate(..)
  , runUIPartialUpdate
  )
  where

import Filehub.Prelude
import Data.File (FileInfo)
import Filehub.Handler (ConfirmLogin)
import Filehub.Monad
import Filehub.Orphan ()
import Filehub.Orphan ()
import Filehub.Server.UI.Platform.Common qualified as Server.Common
import Filehub.Server.UI.Platform.Desktop qualified as Server.Desktop
import Filehub.Server.UI.Platform.Mobile qualified as Server.Mobile
import Filehub.Session (getDisplay, withSession, Layout(..))
import Target.Types (TargetId)
import Filehub.Template (runTemplate, makeTemplateContext)
import Filehub.Template.Desktop qualified as Template.Desktop
import Filehub.Template.Mobile qualified as Template.Mobile
import Filehub.Template.Common qualified as Template
import Filehub.Types
import Lucid hiding ()
import Prelude hiding (elem, readFile, init)
import Prelude hiding (init, readFile)
import Lucid.Htmx (HxSwapOOB(..), HxOn (..), Trigger (..))
import Control.Monad.Reader (ask)


entry :: SessionId -> TargetId -> FileInfo -> Filehub (Html ())
entry sessionId targetId file = do
  ctx <- makeTemplateContext sessionId targetId
  withSession sessionId \s -> do
    display <- getDisplay s
    pure $ runTemplate ctx
      case display of
        NoDisplay -> Template.Mobile.entry file
        Mobile    -> Template.Mobile.entry file
        Desktop   -> case s.layout of
                       ListLayout      -> Template.Desktop.entry file
                       ThumbnailLayout -> Template.Desktop.thumbnail file


entries :: SessionId -> TargetId -> [FileInfo] -> Filehub (Html ())
entries sessionId targetId files = do
  ctx <- makeTemplateContext sessionId targetId
  withSession sessionId \s -> do
    display <- getDisplay s

    pure $ runTemplate ctx
      case display of
        NoDisplay -> Template.Mobile.entries files
        Mobile    -> Template.Mobile.entries files
        Desktop   -> case s.layout of
                       ListLayout      -> Template.Desktop.entries files
                       ThumbnailLayout -> Template.Desktop.entries files


index :: SessionId -> TargetId -> Filehub (Html ())
index sessionId targetId = do
  display <- withSession sessionId getDisplay
  case display of
    NoDisplay -> pure Template.bootstrap
    Desktop   -> Server.Desktop.index sessionId targetId
    Mobile    -> Server.Mobile.index sessionId targetId


view :: SessionId -> TargetId -> Filehub (Html ())
view sessionId targetId = do
  display <- withSession sessionId getDisplay
  case display of
    Desktop   -> Server.Desktop.view sessionId targetId
    Mobile    -> Server.Mobile.view sessionId targetId
    NoDisplay -> Server.Mobile.view sessionId targetId


controlPanel :: SessionId -> TargetId -> Filehub (Html ())
controlPanel sessionId targetId = do
  display <- withSession sessionId getDisplay
  ctx     <- makeTemplateContext sessionId targetId
  pure $
    case display of
      Desktop -> runTemplate ctx Template.Desktop.controlPanel
      Mobile  -> runTemplate ctx Template.Mobile.controlPanel
      _       -> runTemplate ctx Template.Mobile.controlPanel


sideBar :: SessionId -> TargetId -> Filehub (Html ())
sideBar sessionId targetId = Server.Common.sideBar sessionId targetId


toolBar :: SessionId -> TargetId -> Filehub (Html ())
toolBar sessionId targetId = do
  display <- withSession sessionId getDisplay
  case display of
    Desktop -> Server.Desktop.toolBar sessionId targetId
    _       -> Server.Mobile.toolBar sessionId targetId


editorModal :: SessionId -> ConfirmLogin -> Maybe TargetId -> Maybe ClientPath -> Maybe TargetId -> Filehub (Html ())
editorModal sessionId _ mTargetId mClientPath mFileTargetId = do
  display <- withSession sessionId getDisplay
  case display of
    Mobile    -> Server.Mobile.editorModal sessionId mTargetId mClientPath mFileTargetId
    Desktop   -> Server.Desktop.editorModal sessionId mTargetId mClientPath mFileTargetId
    NoDisplay -> error "impossible"


data UIPartialUpdate
  = UpdateControlPanel
  | UpdateSideBar
  | UpdateToolBar
  | UpdateEntries [FileInfo]
  | UpdateEntry { target :: Text, file :: FileInfo }
  | UpdateView
  | UpdatePlugins


runUIPartialUpdate1 :: SessionId -> TargetId -> UIPartialUpdate -> Filehub (Html ())
runUIPartialUpdate1 sessionId targetId = \case
  UpdateControlPanel -> do
    controlPanel' <- controlPanel sessionId targetId
    pure (controlPanel' `with` [ hxSwapOOB True ])

  UpdateSideBar -> do
    sideBar' <- sideBar sessionId targetId
    pure (sideBar' `with` [ hxSwapOOB True ])

  UpdateToolBar -> do
    toolBar' <- toolBar sessionId targetId
    pure (toolBar' `with` [ hxSwapOOB True ])

  UpdateEntries files -> do
    rs <- traverse (\f -> (`with` [hxSwapOOB True]) <$> entry sessionId targetId f) files
    pure (mconcat rs)

  UpdateEntry tgt file -> do
    entry'  <- entry sessionId targetId file
    pure do
      div_  [ hxSwapOOB tgt ] do
        entry' `with` [ hxOn Load "this.focus();"
                      , tabindex_ "-1" ]

  UpdateView -> do
    view' <- view sessionId targetId
    pure (view' `with` [ hxSwapOOB True ])

  UpdatePlugins -> do
    env     <- ask
    ps      <- readTVarIO env.plugins
    pure (Server.Desktop.pluginsDataEl ps env.pluginJsFiles `with` [ hxSwapOOB True ])


runUIPartialUpdate :: SessionId -> TargetId -> [UIPartialUpdate] -> Filehub (Html ())
runUIPartialUpdate sessionId targetId ups = do
  rs <- traverse (runUIPartialUpdate1 sessionId targetId) ups
  pure (mconcat rs)
