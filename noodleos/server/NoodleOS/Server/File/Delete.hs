{-# LANGUAGE NamedFieldPuns #-}
{-# OPTIONS_GHC -fplugin Debug.Breakpoint #-}

module NoodleOS.Server.File.Delete (delete) where

import NoodleOS.Prelude
import NoodleOS.Notification.Notifier qualified as Notifier
import Control.Monad.Reader (MonadReader(..))
import Data.ClientPath (ClientPath (..), AbsPath)
import Data.ClientPath (ClientPathView(..), asClientPathView)
import Data.Ratio ((%))
import NoodleOS.Server.Handler (ConfirmLogin, ConfirmReadOnly)
import NoodleOS.History (Operation(..), withHistory)
import NoodleOS.Monad
import NoodleOS.Notification.Types (Notification(..))
import NoodleOS.Server.Task (Task(..), withTask)
import NoodleOS.Server.UI qualified as UI
import NoodleOS.Session (SessionId(..), getRoot, getTargetViews, makeStorageForTargetId, makeStorageForTarget, AllSelected(..), Storage(..), withSession, getAllSelected, fromClientPathChecked, targetRoot, selectedToList)
import NoodleOS.Target.Types (getTargetId)
import Lucid hiding (for_)
import Lucid.Htmx (HxSwapOOB(..), Swap (..))
import Prelude hiding (init, readFile)
import Servant (Header , Headers  , addHeader)
import UnliftIO.STM (newTQueueIO, writeTQueue)
import Control.Concurrent.STM (flushTQueue)
import NoodleOS.Server.UI.Render (runUIPartialUpdate, UIPartialUpdate (..))
import NoodleOS.Server.Util (throttle, withQueryParam)
import NoodleOS.Target.Types (TargetId)


-- | Delete files.
-- This handler returns immediately, which command the frontend to open a
-- /listen connection. Meanwhile it spawns a new thread running the deletion
-- task. The new thread periodically report progress to the frontend via
-- /listen, and on complete it will send a htmx response that the frontend can
-- use to update the UI.
delete :: SessionId -> ConfirmLogin -> ConfirmReadOnly
       -> Maybe TargetId -> [ClientPath] -> Bool
       -> NoodleOS (Headers '[ Header "X-NoodleOS-Selected-Count" Int ] (Html ()))
delete sessionId _ _ mTargetId clientPaths deleteSelected = withTask sessionId \Task { taskId, notifications } -> do
  env       <- ask
  targetId  <- withQueryParam mTargetId
  ( root
    , AllSelected { count , allSelected }
    ) <- withSession sessionId \s -> do
    root        <- getRoot env s targetId
    allSelected <- getAllSelected =<< getTargetViews env s
    pure ( root
         , allSelected
         )

  -- Check every path against its target's root before anything is deleted.
  fromParams <- for clientPaths \clientPath -> (\p -> (clientPath, p)) <$> fromClientPathChecked root clientPath
  fromSelection <-
    if not deleteSelected then pure [] else
      for allSelected \(target, selected) -> do
        checked <- for (selectedToList selected) \clientPath ->
          (\p -> (clientPath, p)) <$> fromClientPathChecked (targetRoot target) clientPath
        pure (target, checked)

  -- States
  deleteCounter <- newTVarIO @_ @Integer 0
  deletedPaths  <- newTQueueIO @_ @ClientPath

  let total = fromIntegral (count + length clientPaths)

      -- Record on each successful delete.
      jot clientPath = do
        modifyTVar' deleteCounter (+ 1)
        writeTQueue deletedPaths clientPath
        readTVar deleteCounter

      -- Notify the SSE
      notify n = do
        dPaths <- flushTQueue deletedPaths
        let htmx =
              foldMap (\p ->
                let
                    ClientPathView { hashPath } = asClientPathView root p
                 in
                    div_ [ id_ [i|tr-#{hashPath}|], hxSwapOOB Delete ] mempty)
                dPaths
        Notifier.notify notifications $ DeleteProgressed
          { taskId       = taskId
          , progress     = n % max 1 total
          , htmxResponse = Just htmx
          }

      deleteAll :: Storage NoodleOS -> [(ClientPath, AbsPath)] -> NoodleOS ()
      deleteAll storage paths =
        forConcurrently_ paths \(clientPath, path) -> do
          storage.delete path
          atomically do
            n <- jot clientPath
            throttle n total do
              notify n

      -- Each target's files are one entry in the history: deleted, or not.
      doDelete = do
        unless (null fromParams) $ withHistory sessionId (OpDelete targetId clientPaths) do
          storage <- makeStorageForTargetId sessionId targetId
          deleteAll storage fromParams
        for_ fromSelection \(target, paths) -> unless (null paths) do
          withHistory sessionId (OpDelete (getTargetId target) (map fst paths)) do
            selectionStorage <- makeStorageForTarget sessionId target
            deleteAll selectionStorage paths

      -- The deleting, after this request has answered; then the folder as it is.
      work = do
        atomically do
          Notifier.notify notifications $ DeleteProgressed
            { taskId       = taskId
            , progress     = 0
            , htmxResponse = Nothing
            }
        doDelete `finally` UI.clear sessionId
        Just <$> runUIPartialUpdate sessionId targetId [UpdateView, UpdateSideBar]

  UI.clear sessionId

  AllSelected { count = newCount } <- withSession sessionId \s -> do
      getAllSelected =<< getTargetViews env s

  htmx <- mkHtmx sessionId targetId
  pure (work, addHeader newCount htmx)


mkHtmx :: SessionId -> TargetId -> NoodleOS (Html ())
mkHtmx sessionId targetId = do
  controlPanel' <- UI.controlPanel sessionId targetId
  sideBar'      <- UI.sideBar sessionId targetId
  pure do
    controlPanel' `with` [ hxSwapOOB True ]
    sideBar' `with` [ hxSwapOOB True ]
