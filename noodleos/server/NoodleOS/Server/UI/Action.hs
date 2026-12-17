{-# LANGUAGE PartialTypeSignatures #-}
{-# LANGUAGE NamedFieldPuns #-}
-- |
-- Maintainer  :  jimmy@ailrk.com
-- Copyright   :  (c) 2025-present Jinyang yao
--
-- Utilities for Server.
module NoodleOS.Server.UI.Action
  ( clear
  , selectLayout
  , sortTable
  , toggleTheme
  , toggleSidebar
  , selectRows
  , cancel
  )
  where

import NoodleOS.Prelude hiding (cancel)
import Control.Monad.Reader (MonadReader(ask))
import NoodleOS.Handler (ConfirmLogin)
import NoodleOS.Monad
import NoodleOS.Server.UI.Render (index, UIPartialUpdate (..), runUIPartialUpdate)
import NoodleOS.Server.Util (withQueryParam)
import NoodleOS.Session (TargetView (..), getTargetViews, getTarget, withSession, withSession_, modifySession, AllSelected(..), Selected(..), Layout(..), clearCopyState, clearSelectedAllTargets, getAllSelected)
import NoodleOS.Theme qualified as Theme
import NoodleOS.Types
import Lucid hiding ()
import Prelude hiding (elem, readFile, init)
import Prelude hiding (init, readFile)
import Servant (Header , Headers  , addHeader, NoContent (..))
import Target.Types (TargetId)


-- | Reset navigation-sensitive state: selections and UI.
-- Does NOT clear copy state — that persists across target switches so paste
-- remains available after the user navigates to the destination target.
clear :: SessionId -> NoodleOS ()
clear sessionId =
  clearSelectedAllTargets sessionId


selectLayout :: SessionId -> ConfirmLogin -> Maybe TargetId -> Maybe Layout -> NoodleOS (Headers '[ Header "HX-Trigger" NoodleOSEvent ] (Html ()))
selectLayout sessionId _ mTargetId layout = do
  targetId <- withQueryParam mTargetId
  modifySession sessionId \s -> pure do
    s { layout = (fromMaybe ThumbnailLayout layout)
      }
  addHeader LayoutChanged <$> index sessionId targetId


sortTable :: SessionId -> ConfirmLogin -> Maybe TargetId -> Maybe SortFileBy -> NoodleOS NoContent
sortTable sessionId _ mTargetId order = do
  env      <- ask
  targetId <- withQueryParam mTargetId
  withSession sessionId \s -> do
    TargetView _ td <- getTarget env s targetId
    writeTVar td.sortedFileBy (fromMaybe ByNameUp order)
  pure NoContent


-- | Toggle the frontend theme by triggering the event handler of `ThemeChanged`
-- in the frontend. A fade-in animation is played when the theme toggled, and it needs
-- to be removed by the frontend.
toggleTheme :: SessionId -> ConfirmLogin -> NoodleOS NoContent
toggleTheme sessionId _ = do
  withSession_ sessionId \s -> pure
    case s.theme of
      Theme.Light -> ( s { theme = Dark }, ())
      Theme.Dark  -> ( s { theme = Light }, ())
  pure NoContent


toggleSidebar :: SessionId -> ConfirmLogin -> NoodleOS NoContent
toggleSidebar sessionId _ = do
  withSession_ sessionId \s -> pure
    ( s { sidebarCollapsed = not s.sidebarCollapsed
        }
    , ()
    )
  pure NoContent


selectRows :: SessionId -> ConfirmLogin -> Maybe TargetId -> Selected -> NoodleOS (Headers '[ Header "X-NoodleOS-Selected-Count" Int ] (Html ()))
selectRows sessionId _ mTargetId selected = do
  env      <- ask
  targetId <- withQueryParam mTargetId
  case selected of
    NoSelection -> do
      withSession sessionId \s -> do
        TargetView _ td <- getTarget env s targetId
        writeTVar td.selected NoSelection

    _ -> do
      withSession sessionId \s -> do
        TargetView _ td <- getTarget env s targetId
        writeTVar td.selected selected

  AllSelected { count } <- withSession sessionId \s -> do
    getAllSelected =<< getTargetViews env s

  addHeader count <$> runUIPartialUpdate sessionId targetId
    [ UpdateSideBar
    , UpdateControlPanel
    ]


cancel :: SessionId -> ConfirmLogin -> Maybe TargetId -> NoodleOS (Headers '[Header "X-NoodleOS-Selected-Count" Int] (Html ()))
cancel sessionId _ mTargetId = do
  env      <- ask
  targetId <- withQueryParam mTargetId

  count <- withSession sessionId \s -> do
    AllSelected { count } <- getAllSelected =<< getTargetViews env s
    pure count

  clearCopyState sessionId
  clear sessionId
  addHeader count <$> runUIPartialUpdate sessionId targetId
    [ UpdateControlPanel
    , UpdateSideBar
    , UpdateView
    ]
