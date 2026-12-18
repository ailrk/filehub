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
import NoodleOS.History (Operation(..), recordHistory)
import NoodleOS.Monad
import NoodleOS.Notification.Types (Notification(..), newTaskId)
import NoodleOS.Server.UI qualified as UI
import NoodleOS.Session (SessionId(..), Session(..), getRoot, getTargetViews, makeStorageForTargetId, makeStorageForTarget, AllSelected(..), Selected(..), Storage(..), withSession, getAllSelected, fromClientPathChecked, targetRoot, selectedToList)
import NoodleOS.Target.Types (getTargetId)
import Lucid hiding (for_)
import Lucid.Htmx (HxSwapOOB(..), Swap (..))
import Prelude hiding (init, readFile)
import Servant (Header , Headers  , addHeader)
import UnliftIO.STM (newTQueueIO, writeTQueue)
import Control.Concurrent.STM (flushTQueue)
import UnliftIO (newEmptyMVar, takeMVar, putMVar)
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
delete sessionId _ _ mTargetId clientPaths deleteSelected = do
  taskId    <- newTaskId
  env       <- ask
  targetId  <- withQueryParam mTargetId
  withSession sessionId \s -> modifyTVar' s.pendingTasks (set_insert taskId)
  ( notifications
    , root
    , AllSelected { count , allSelected }
    ) <- withSession sessionId \s -> do
    root        <- getRoot env s targetId
    allSelected <- getAllSelected =<< getTargetViews env s
    pure ( s.notifications
         , root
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
  lk            <- newEmptyMVar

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

      doDelete = do
        storage <- makeStorageForTargetId sessionId targetId
        deleteAll storage fromParams
        for_ fromSelection \(target, paths) -> do
          selectionStorage <- makeStorageForTarget sessionId target
          deleteAll selectionStorage paths

      cleanup = do
        UI.clear sessionId

      handleErr = do
        atomically $
          Notifier.notify notifications $ TaskFailed
            { taskId       = taskId
            , htmxResponse = Nothing
            }


  forkNoodleOS_ env $ do
    _ <- takeMVar lk
    -- Make sure the frontend opens a /listen connection otherwise this will block.
    atomically do
      Notifier.notify notifications $ DeleteProgressed
        { taskId       = taskId
        , progress     = 0
        , htmxResponse = Nothing
        }

    doDelete
      `onException` handleErr
      `finally` cleanup

    when (not (null clientPaths)) do
      recordHistory sessionId (OpDelete targetId clientPaths) True
    when deleteSelected do
      for_ allSelected \(anyTarget, selected) ->
        case selected of
          NoSelection   -> pure ()
          Selected x xs -> recordHistory sessionId (OpDelete (getTargetId anyTarget) (x:xs)) True

    htmxUpdate <- runUIPartialUpdate sessionId targetId [UpdateView, UpdateSideBar]
    atomically do
      Notifier.notify notifications $ TaskCompleted
        { taskId       = taskId
        , htmxResponse = Just htmxUpdate
        }

  UI.clear sessionId

  AllSelected { count = newCount } <- withSession sessionId \s -> do
      getAllSelected =<< getTargetViews env s

  htmx <- mkHtmx sessionId targetId
  putMVar lk ()

  addHeader newCount <$> pure htmx


mkHtmx :: SessionId -> TargetId -> NoodleOS (Html ())
mkHtmx sessionId targetId = do
  controlPanel' <- UI.controlPanel sessionId targetId
  sideBar'      <- UI.sideBar sessionId targetId
  pure do
    controlPanel' `with` [ hxSwapOOB True ]
    sideBar' `with` [ hxSwapOOB True ]
