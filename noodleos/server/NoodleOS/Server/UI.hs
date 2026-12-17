{-# LANGUAGE PartialTypeSignatures #-}
{-# LANGUAGE NamedFieldPuns #-}
-- |
-- Maintainer  :  jimmy@ailrk.com
-- Copyright   :  (c) 2025-present Jinyang yao
--
-- Utilities for Server.
module NoodleOS.Server.UI
  ( clear
  , index
  , view
  , sideBar
  , toolBar
  , controlPanel
  , editorModal
  , selectLayout
  , sortTable
  , toggleTheme
  , toggleSidebar
  , selectRows
  , entry
  , entries
  , cancel
  )
  where

import NoodleOS.Server.UI.Render
import NoodleOS.Server.UI.Action
