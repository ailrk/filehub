{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE PartialTypeSignatures #-}
-- |
-- Maintainer  :  jimmy@ailrk.com
-- Copyright   :  (c) 2025-present Jinyang yao
--
-- Utilities for Server.
module NoodleOS.Server.UI.Render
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

import NoodleOS.Session qualified as Session
import NoodleOS.Prelude
import Data.File (FileInfo)
import NoodleOS.Handler (ConfirmLogin)
import NoodleOS.Monad
import NoodleOS.Server.UI.Platform.Common qualified as Server.Common
import NoodleOS.Server.UI.Platform.Desktop qualified as Server.Desktop
import NoodleOS.Server.UI.Platform.Mobile qualified as Server.Mobile
import NoodleOS.Session (getDisplay, withSession, Layout(..))
import Target.Types (TargetId)
import NoodleOS.Template (runTemplate, makeTemplateContext)
import NoodleOS.Template.Desktop qualified as Template.Desktop
import NoodleOS.Template.Mobile qualified as Template.Mobile
import NoodleOS.Template.Common qualified as Template
import NoodleOS.Types
import Lucid hiding ()
import Prelude hiding (elem, readFile, init)
import Prelude hiding (init, readFile)
import Lucid.Htmx (HxSwapOOB(..), HxOn (..), Trigger (..))
import Control.Monad.Reader (ask)


entry :: SessionId -> TargetId -> FileInfo -> NoodleOS (Html ())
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


entries :: SessionId -> TargetId -> [FileInfo] -> NoodleOS (Html ())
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


index :: SessionId -> TargetId -> NoodleOS (Html ())
index sessionId targetId = do
  display <- withSession sessionId getDisplay
  case display of
    NoDisplay -> pure Template.bootstrap
    Desktop   -> Server.Desktop.index sessionId targetId
    Mobile    -> Server.Mobile.index sessionId targetId


view :: SessionId -> TargetId -> NoodleOS (Html ())
view sessionId targetId = do
  display <- withSession sessionId getDisplay
  case display of
    Desktop   -> Server.Desktop.view sessionId targetId
    Mobile    -> Server.Mobile.view sessionId targetId
    NoDisplay -> Server.Mobile.view sessionId targetId


controlPanel :: SessionId -> TargetId -> NoodleOS (Html ())
controlPanel sessionId targetId = do
  display <- withSession sessionId getDisplay
  ctx     <- makeTemplateContext sessionId targetId
  pure $
    case display of
      Desktop -> runTemplate ctx Template.Desktop.controlPanel
      Mobile  -> runTemplate ctx Template.Mobile.controlPanel
      _       -> runTemplate ctx Template.Mobile.controlPanel


sideBar :: SessionId -> TargetId -> NoodleOS (Html ())
sideBar sessionId targetId = Server.Common.sideBar sessionId targetId


toolBar :: SessionId -> TargetId -> NoodleOS (Html ())
toolBar sessionId targetId = do
  display <- withSession sessionId getDisplay
  case display of
    Desktop -> Server.Desktop.toolBar sessionId targetId
    _       -> Server.Mobile.toolBar sessionId targetId


-- | The modal editor of the mobile layout. Desktop opens text files in the
-- built-in editor window instead (js/hdesktop/editor.ts).
editorModal :: SessionId -> ConfirmLogin -> Maybe TargetId -> Maybe ClientPath -> Maybe TargetId -> NoodleOS (Html ())
editorModal sessionId _ = Server.Mobile.editorModal sessionId


data UIPartialUpdate
  = UpdateControlPanel
  | UpdateSideBar
  | UpdateToolBar
  | UpdateEntries [FileInfo]
  | UpdateEntry { target :: Text, file :: FileInfo }
  | UpdateView
  | UpdatePlugins


runUIPartialUpdate1 :: SessionId -> TargetId -> UIPartialUpdate -> NoodleOS (Html ())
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
    jsFiles <- Session.pluginJsFilesFor sessionId
    pure (Server.Desktop.pluginsDataEl ps jsFiles `with` [ hxSwapOOB True ])


runUIPartialUpdate :: SessionId -> TargetId -> [UIPartialUpdate] -> NoodleOS (Html ())
runUIPartialUpdate sessionId targetId ups = do
  rs <- traverse (runUIPartialUpdate1 sessionId targetId) ups
  pure (mconcat rs)
