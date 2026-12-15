{-# LANGUAGE NamedFieldPuns #-}
module Filehub.Server.File.Paste (paste) where

import Filehub.Prelude
import Filehub.Notification.Notifier qualified as Notifier
import Control.Monad.Reader (MonadReader(..))
import Data.ClientPath (AbsPath (..), toClientPath)
import Data.Hashable (hash)
import Data.File (FileType(..), File(..), FileContent (..), withContent, FileInfo, IsLink (..))
import Data.Ratio ((%))
import Filehub.Error ( FilehubError(..), Error' (..) )
import Filehub.Handler (ConfirmLogin, ConfirmReadOnly)
import Filehub.History (Operation(..), recordHistory)
import Filehub.Monad
import Filehub.Notification.Types (Notification(..), newTaskId)
import Filehub.Server.UI qualified as UI
import Filehub.Server.Util (throttle, withQueryParam)
import Data.ClientPath qualified as ClientPath
import Filehub.Session (Session(..), SessionId(..), TargetView(..), makeStorageForTarget, targetRoot, getTarget, getTargetViews, makeStorage, withSession, withSession_, AllSelected(..), CopyState(..), Storage(..), clearCopyState, clearSelectedAllTargets, getAllSelected)
import Filehub.Types (TargetSessionData (..))
import Log (logAttention_)
import Lucid hiding (for_)
import Lucid.Htmx (HxSwapOOB(..))
import Prelude hiding (init, readFile)
import Servant (Header , Headers  , addHeader)
import System.FilePath (takeFileName, (</>), splitExtension, splitDirectories)
import Data.ClientPath ((<./>))
import Target.File (FileSys)
import Target.Types (handleTarget, targetHandler)
import Target.Types (AnyTarget, getTargetId, TargetId)
import UnliftIO (newEmptyMVar, takeMVar, putMVar)
import UnliftIO.Async (pooledForConcurrentlyN_)
import UnliftIO.Concurrent (getNumCapabilities)


data PasteTask
  = PasteFile { from     :: AnyTarget
              , to       :: AnyTarget
              , file     :: FileInfo
              , dst      :: AbsPath
              }
  | CreateDir { to       :: AnyTarget
              , dst      :: AbsPath
              , subTasks :: [PasteTask]
              }
  -- | Copy a symlink as a symlink (filesystem to filesystem).
  | PasteLink { to       :: AnyTarget
              , src      :: AbsPath
              , dst      :: AbsPath
              }


countTasks :: [PasteTask] -> Integer
countTasks ts = sum (map go ts)
  where
    go PasteFile{}            = 1
    go PasteLink{}            = 1
    go CreateDir{ subTasks }  = 1 + countTasks subTasks


-- | Copying makes a copy; moving (cut) removes the originals afterwards.
data PasteMode = Copying | Moving
  deriving Eq


-- Set the current dir to dir. If an exception happens, this always go back to
-- the original dir.
withDir :: TargetView -> AbsPath -> (Storage Filehub -> Filehub a) -> Filehub a
withDir tv@(TargetView _ td) dir action = do
  storage  <- makeStorage tv
  savedDir <- readTVarIO td.currentDir
  storage.cd dir
  action storage `finally` storage.cd savedDir


-- | What to paste where, built before anything is written (so copying a folder
-- into itself copies a snapshot).
--
--   * A top-level name already taken in the destination gets a free one,
--     "report (1).txt", so nothing is overwritten.
--   * Moving something onto itself is skipped.
--   * Symlinks are copied as symlinks between filesystem targets and skipped
--     otherwise. They are never followed, so a copy can't pull in files from
--     outside the root or loop on a link back up the tree.
createPasteTasks :: PasteMode -> SessionId -> AbsPath -> AnyTarget -> [(AnyTarget, [File FileType])] -> Filehub [PasteTask]
createPasteTasks mode sessionId toDir to selections = do
  env       <- ask
  toStorage <- makeStorageForTarget sessionId to
  fmap (catMaybes . concat) . for selections $ \(from, files) ->
    for files \file -> do
      let wanted = toDir <./> AbsPath (coerce takeFileName file.path)
      if mode == Moving && from == to && wanted == file.path
        then pure Nothing
        else do
          dst <- freePath toStorage wanted
          tasksFor env from file dst
  where
    tasksFor env from file dst = case file.isLink of
      NotLink -> case file.content of
        Regular -> pure (Just (PasteFile from to file dst))
        Dir -> do
          targetView <- withSession sessionId \s -> getTarget env s from
          withDir targetView file.path \storage -> do
            children <- storage.lsCwd
            subTasks <- for children \child ->
              tasksFor env from child (dst <./> AbsPath (coerce takeFileName child.path))
            pure (Just (CreateDir to dst (catMaybes subTasks)))
      _ | isFileSystem to -> pure (Just (PasteLink to file.path dst))
        | otherwise -> do
            let linkPath = file.path
            logAttention_ [i|[p4l7nk] paste: skipping symlink #{show linkPath}, the destination can't hold links|]
            pure Nothing

    isFileSystem t = isJust (handleTarget t [ targetHandler @FileSys (const ()) ])


-- | The path itself if it's free, else the first free "name (n).ext".
freePath :: Storage Filehub -> AbsPath -> Filehub AbsPath
freePath storage path = do
  taken <- storage.doesExist path
  if not taken then pure path else go (1 :: Int)
  where
    (base, ext) = splitExtension (coerce path)
    go n = do
      let candidate = AbsPath (base <> " (" <> show n <> ")" <> ext)
      taken <- storage.doesExist candidate
      if taken then go (n + 1) else pure candidate


-- | Whether path is dir or inside it.
isInside :: AbsPath -> AbsPath -> Bool
isInside (AbsPath dir) (AbsPath path) = splitDirectories dir `isPrefixOf` splitDirectories path


paste :: SessionId -> ConfirmLogin -> ConfirmReadOnly -> Maybe TargetId -> Filehub (Headers '[ Header "X-Filehub-Selected-Count" Int ] (Html ()))
paste sessionId _ _ mTargetId = do
  env      <- ask
  targetId <- withQueryParam mTargetId
  taskId   <- newTaskId
  nCores   <- getNumCapabilities
  withSession sessionId \s -> modifyTVar' s.pendingTasks (set_insert taskId)

  ( notifications
    , state
    , TargetView pasteTo sdata
    ) <- withSession sessionId \s -> do
    pasteTarget <- getTarget env s targetId
    pure ( s.notifications
         , s.copyState
         , pasteTarget
         )

  -- States
  pasteCounter <- newTVarIO @_ @Integer 0
  lk           <- newEmptyMVar

  let
      jot = do
        modifyTVar' pasteCounter (+ 1)
        readTVar pasteCounter

      -- Notify the SSE
      notify n totalCount = do
        Notifier.notify notifications $ PasteProgressed
          { taskId       = taskId
          , progress     = (n % max 1 totalCount)
          , htmxResponse = Nothing
          }

      -- Concurrently paste files
      doPaste tasks totalCount = do
        pooledForConcurrentlyN_ (nCores * 3) tasks \task -> do
          case task of
            PasteFile { from, to, file, dst } -> do

              conduit <- do
                storage <- makeStorageForTarget sessionId from
                storage.readStream file Nothing Nothing

              do
                storage <- makeStorageForTarget sessionId to
                storage.write (withContent file (FileContentConduit conduit)) { path = dst }

              atomically do
                n <- jot
                throttle n totalCount do
                  notify n totalCount

            CreateDir { to, dst, subTasks } -> do
              storage <- makeStorageForTarget sessionId to
              void $ storage.newFolder dst
              doPaste subTasks totalCount

            PasteLink { to, src, dst } -> do
              storage <- makeStorageForTarget sessionId to
              storage.copyLink src dst
              atomically do
                n <- jot
                throttle n totalCount do
                  notify n totalCount

      cleanup = do
        withSession_ sessionId \s -> pure (s { copyState = NoCopyPaste } , ())
        clearSelectedAllTargets sessionId
        UI.clear sessionId

      handleErr (e :: SomeException) = do
        atomically $
          Notifier.notify notifications $ TaskFailed
            { taskId       = taskId
            , htmxResponse = Nothing
            }
        throwIO e

      go mode selections = do
        currentDir' <- readTVarIO sdata.currentDir
        tasks       <- createPasteTasks mode sessionId currentDir' pasteTo selections
        doPaste tasks (countTasks tasks)

        view'    <- UI.view sessionId targetId
        sideBar' <- UI.sideBar sessionId targetId

        let root      = targetRoot pasteTo
            hashPaths = [ show (fromIntegral @_ @Word (hash (toClientPath root task.dst))) | task <- tasks ]
            idsJs     = txt_intercalate "," (map (\h -> [i|'tr-#{h}'|]) hashPaths)
            hlScript  = [i|requestAnimationFrame(function(){[#{idsJs}].forEach(function(id){var el=document.getElementById(id);if(el){el.classList.add('pasted-new');}});});|] :: Text
            hlTrigger = div_ [ id_ "paste-hl", hxSwapOOB True ] do
                          script_ hlScript

        pure $ Just do
          view'    `with` [ hxSwapOOB True ]
          sideBar' `with` [ hxSwapOOB True ]
          hlTrigger

  case state of
    Paste selections -> forkFilehub_ env do
      _ <- takeMVar lk

      response <- go Copying selections
        `catch` handleErr
        `finally`  cleanup

      currentDir' <- readTVarIO sdata.currentDir
      let fileNames = [ txt_pack (takeFileName (coerce f.path))
                      | (_, files) <- selections, f <- files ]
          dstCP = ClientPath.toClientPath (targetRoot pasteTo) currentDir'
      recordHistory sessionId (OpPaste (getTargetId pasteTo) dstCP fileNames) True

      atomically $
        Notifier.notify notifications $ TaskCompleted
          { taskId       = taskId
          , htmxResponse = response
          }

    Cut selections -> do
     -- Moving a folder into itself would delete the copy with the original.
     pasteDir <- readTVarIO sdata.currentDir
     for_ selections \(from, files) -> for_ files \file ->
       case file.content of
         Dir | from == pasteTo && isInside file.path pasteDir ->
           throwIO (FilehubError InvalidDir "Can't move a folder into itself")
         _ -> pure ()
     forkFilehub_ env do
      _ <- takeMVar lk

      response <- (do
        currentDir' <- readTVarIO sdata.currentDir
        result <- go Moving selections
        for_ selections \(from, files) -> do
          storage <- makeStorageForTarget sessionId from
          for_ files \file -> do
            let dstPath = AbsPath (coerce currentDir' </> takeFileName (coerce file.path))
            unless (from == pasteTo && dstPath == file.path) $
              storage.delete file.path
        pure result)
        `catch` handleErr
        `finally` cleanup

      currentDir' <- readTVarIO sdata.currentDir
      let fileNames = [ txt_pack (takeFileName (coerce f.path))
                      | (_, files) <- selections, f <- files ]
          dstCP = ClientPath.toClientPath (targetRoot pasteTo) currentDir'
      recordHistory sessionId (OpPaste (getTargetId pasteTo) dstCP fileNames) True

      atomically $
        Notifier.notify notifications $ TaskCompleted
          { taskId       = taskId
          , htmxResponse = response
          }

    _ -> do
      logAttention_ [i|[v8dsaz] #{sessionId}, not in pastable state.|]
      throwIO (FilehubError SelectError "Not in a pastable state")

  clearCopyState sessionId
  UI.clear sessionId

  AllSelected { count } <- withSession sessionId \s -> do
    getAllSelected =<< getTargetViews env s

  htmx <- mkHtmx sessionId targetId
  _    <- putMVar lk ()

  addHeader count <$> pure htmx


mkHtmx :: SessionId -> TargetId -> Filehub (Html ())
mkHtmx sessionId targetId = do
  controlPanel' <- UI.controlPanel sessionId targetId
  sideBar'      <- UI.sideBar sessionId targetId
  pure do
    controlPanel' `with` [ hxSwapOOB True ]
    sideBar' `with` [ hxSwapOOB True ]
