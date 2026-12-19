{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE MultiWayIf #-}
module NoodleOS.Server.File
  ( cd
  , delete
  , rename
  , newFile
  , updateFile
  , newFolder
  , copy
  , copy1
  , cut
  , cut1
  , paste
  , move
  , download
  , upload
  , serve
  , thumbnail
  ) where

import NoodleOS.Prelude
import NoodleOS.Notification.Notifier qualified as Notifier
import Data.Zip qualified as Zip
import Conduit (ConduitT, ResourceT, runResourceT, runConduit, (.|), sinkList)
import Conduit qualified
import Control.Monad (replicateM)
import Control.Monad.Reader (MonadReader(..))
import Data.Binary.Builder qualified as BB
import Data.ClientPath (ClientPath (..), AbsPath (..), (<./>), Root (..), validateAbsPath, ClientPathView(..), asClientPathView)
import Data.ClientPath qualified as ClientPath
import Data.File (FileType(..), File(..), FileContent (..), defaultFileWithContent, FileInfo, IsLink (..))
import Data.File qualified as File
import Data.Ratio ((%))
import NoodleOS.Error ( NoodleOSError(..), Error' (..), toServerError )
import NoodleOS.Server.Handler (ConfirmLogin, ConfirmReadOnly, ConfirmRateLimitUpload(..), ConfirmRateLimitDownload(..))
import NoodleOS.Monad
import NoodleOS.Notification.Types (Notification(..))
import NoodleOS.Server.File.Paste (paste)
import NoodleOS.Server.File.Delete (delete)
import NoodleOS.Server.UI qualified as UI
import NoodleOS.Server.Task (Task(..), withTask)
import NoodleOS.Server.Util (withQueryParam, contentDisposition)
import NoodleOS.History (Operation(..), withHistory, recordHistory)
import Network.URI.Encode qualified as URI.Encode
import NoodleOS.Session (SessionId(..), Session(..), Storage(..), getRoot, getTarget, TargetView (..), makeStorageForTargetId, makeStorageForTarget, targetRoot, fromClientPathChecked, CopyState(..), withSession, TargetSessionData(..), selectFiles, cutFiles, changeDir)
import NoodleOS.Storage qualified as Storage
import NoodleOS.Access (Right(Write), allows, denied)
import NoodleOS.Target.Types (AnyTarget, TargetId)
import NoodleOS.FileIndex (FileIndex(..))
import NoodleOS.FileIndex qualified as FileIndex
import NoodleOS.Location qualified as Location
import NoodleOS.Thumbnail (Thumbnail(..))
import NoodleOS.Thumbnail qualified as Thumbnail
import Control.Concurrent.QSem (signalQSem, waitQSem)
import UnliftIO.Exception (bracket_, evaluate, tryAny)
import NoodleOS.Sort qualified as Sort
import NoodleOS.Types ( NewFile(..) , NewFolder(..), UpdatedFile(..) , UpdatedFile(..) , NoodleOSEvent (..), RenameFile (..), MoveFile (..), Env(..))
import Lucid hiding (for_)
import Network.HTTP.Types (ByteRange(..), parseByteRanges, status304)
import Network.HTTP.Types.Status (status302, status206, status200, status416, mkStatus)
import Network.Wai (Request(..), Response, responseLBS, responseStream)
import Prelude hiding (init, readFile)
import Servant (Header , Headers  , addHeader, Tagged (..), Application, ServerError (..), FromHttpApiData (..), err404)
import Servant.Multipart (MultipartData(..), Mem, FileData(..))
import System.Directory (removeFile, getTemporaryDirectory, canonicalizePath)
import System.FilePath (takeFileName, (</>), makeRelative, takeDirectory, dropTrailingPathSeparator)
import System.IO (openTempFile, hClose)
import System.Random (randomRIO)
import Text.Printf (printf)
import NoodleOS.Server.UI.Render (runUIPartialUpdate, UIPartialUpdate (..))
import Log (logAttention_)


cd :: SessionId -> ConfirmLogin -> Maybe TargetId -> Maybe ClientPath -> NoodleOS (Headers '[ Header "HX-Trigger-After-Swap" NoodleOSEvent ] (Html ()))
cd sessionId _ mTargetId mClientPath = do
  env        <- ask
  targetId   <- withQueryParam mTargetId
  root       <- withSession sessionId \s -> getRoot env s targetId
  clientPath <- withQueryParam mClientPath
  path       <- fromClientPathChecked root clientPath
  targetView <- withSession sessionId \s -> getTarget env s targetId
  changeDir targetView path
  addHeader DirChanged <$> runUIPartialUpdate sessionId targetId
    [ UpdateToolBar
    , UpdateView
    ]


rename :: SessionId -> ConfirmLogin -> ConfirmReadOnly -> Maybe TargetId -> RenameFile
  -> NoodleOS (Headers '[ Header "HX-Trigger" NoodleOSEvent ] (Html ()))
rename sessionId _ _ mTargetId (RenameFile old new) = do
  env      <- ask
  targetId <- withQueryParam mTargetId
  storage  <- makeStorageForTargetId sessionId targetId
  root     <- withSession sessionId \s -> getRoot env s targetId
  let newPath = ClientPath . URI.Encode.encode $ new
  withHistory sessionId (OpRename targetId old newPath) do
    oldPath <- fromClientPathChecked root old
    storage.rename oldPath new
  addHeader FileRenamed <$> runUIPartialUpdate sessionId targetId [ UpdateView ]


updateFile :: SessionId -> ConfirmLogin -> ConfirmReadOnly -> Maybe TargetId -> UpdatedFile -> NoodleOS (Html ())
updateFile sessionId _ _ mTargetId (UpdatedFile clientPath content) = do
  env      <- ask
  targetId <- withQueryParam mTargetId
  storage  <- makeStorageForTargetId sessionId targetId
  root     <- withSession sessionId \s -> getRoot env s targetId
  path     <- fromClientPathChecked root clientPath
  withHistory sessionId (OpSave targetId clientPath) do
    storage.write $ defaultFileWithContent
      { path     = path
      , content  = FileContentRaw (txt_encode content)
      }
  UI.view sessionId targetId


newFile' :: SessionId -> TargetId -> Text -> (AbsPath -> NoodleOS FileInfo) -> NoodleOS (Html ())
newFile' sessionId targetId name create = do
  env     <- ask
  storage <- makeStorageForTargetId sessionId targetId

  (dir, order, root) <- withSession sessionId \s -> do
    TargetView _ td <- getTarget env s targetId
    root  <- getRoot env s targetId
    dir   <- readTVar td.currentDir
    order <- readTVar td.sortedFileBy

    pure ( dir, order, root)

  let nameStr = txt_unpack name
  when (null nameStr || '/' `elem` nameStr || '\0' `elem` nameStr || nameStr == "..") do
    throwIO (NoodleOSError InvalidPath "Invalid filename")
  path    <- validateAbsPath (coerce dir </> nameStr) (NoodleOSError InvalidPath ("<redacted>/" <> show name))
  already <- storage.doesExist path
  when already do
    throwIO (NoodleOSError FileExists ("Already exists: " <> show name))
  file    <- create path
  files   <- Sort.sortFiles order <$> storage.ls dir

  let updates = case getPrev file files of
        Just prevFile ->
          let ClientPathView { hashPath } = asClientPathView root prevFile.path
           in [ UpdateEntry [i|afterend:\#tr-#{hashPath}|] file ]
        Nothing -> [ UpdateView ]

  runUIPartialUpdate sessionId targetId updates

  where
    getPrev target list =
      case break (== target) list of
          (before, _) | not (null before) -> Just (last before)
          _                               -> Nothing


newFile :: SessionId -> ConfirmLogin -> ConfirmReadOnly -> Maybe TargetId -> NewFile -> NoodleOS (Html ())
newFile sessionId _ _ mTargetId (NewFile name) = do
  env      <- ask
  targetId <- withQueryParam mTargetId
  storage  <- makeStorageForTargetId sessionId targetId
  (root, dir) <- withSession sessionId \s -> do
    TargetView _ td <- getTarget env s targetId
    root            <- getRoot env s targetId
    dir             <- readTVar td.currentDir
    pure (root, dir)
  let clientPath = ClientPath.toClientPath root (AbsPath (coerce dir </> txt_unpack name))
  withHistory sessionId (OpNewFile targetId clientPath) do
    newFile' sessionId targetId name storage.new


newFolder :: SessionId -> ConfirmLogin -> ConfirmReadOnly -> Maybe TargetId -> NewFolder -> NoodleOS (Html ())
newFolder sessionId _ _ mTargetId (NewFolder name) = do
  env      <- ask
  targetId <- withQueryParam mTargetId
  storage  <- makeStorageForTargetId sessionId targetId
  (root, dir) <- withSession sessionId \s -> do
    TargetView _ td <- getTarget env s targetId
    root            <- getRoot env s targetId
    dir             <- readTVar td.currentDir
    pure (root, dir)
  let clientPath = ClientPath.toClientPath root (AbsPath (coerce dir </> txt_unpack name))
  withHistory sessionId (OpNewFolder targetId clientPath) do
    newFile' sessionId targetId name storage.newFolder


copy :: SessionId -> ConfirmLogin -> ConfirmReadOnly -> Maybe TargetId -> [ClientPath] -> NoodleOS (Html ())
copy sessionId _ _ mTargetId clientPaths = do
  targetId <- withQueryParam mTargetId
  selectFiles sessionId targetId clientPaths
  count <- withSession sessionId \s -> do
    pure $ case s.copyState of
      Paste sels -> sum (map (length . snd) sels)
      _          -> 0
  recordHistory sessionId (OpCopy targetId count) True
  UI.controlPanel sessionId targetId


copy1 :: SessionId -> ConfirmLogin -> ConfirmReadOnly -> Maybe TargetId -> Maybe ClientPath -> NoodleOS (Html ())
copy1 sessionId _ _ mTargetId mClientPath = do
  targetId   <- withQueryParam mTargetId
  clientPath <- withQueryParam mClientPath
  selectFiles sessionId targetId [clientPath]
  count <- withSession sessionId \s -> do
    pure $ case s.copyState of
      Paste sels -> sum (map (length . snd) sels)
      _          -> 0
  recordHistory sessionId (OpCopy targetId count) True
  UI.controlPanel sessionId targetId


cut :: SessionId -> ConfirmLogin -> ConfirmReadOnly -> Maybe TargetId -> [ClientPath] -> NoodleOS (Html ())
cut sessionId _ _ mTargetId clientPaths = do
  targetId <- withQueryParam mTargetId
  cutFiles sessionId targetId clientPaths
  count <- withSession sessionId \s -> do
    pure $ case s.copyState of
      Cut sels -> sum (map (length . snd) sels)
      _        -> 0
  recordHistory sessionId (OpCopy targetId count) True
  UI.controlPanel sessionId targetId


cut1 :: SessionId -> ConfirmLogin -> ConfirmReadOnly -> Maybe TargetId -> Maybe ClientPath -> NoodleOS (Html ())
cut1 sessionId _ _ mTargetId mClientPath = do
  targetId   <- withQueryParam mTargetId
  clientPath <- withQueryParam mClientPath
  cutFiles sessionId targetId [clientPath]
  count <- withSession sessionId \s -> do
    pure $ case s.copyState of
      Cut sels -> sum (map (length . snd) sels)
      _        -> 0
  recordHistory sessionId (OpCopy targetId count) True
  UI.controlPanel sessionId targetId


move :: SessionId -> ConfirmLogin -> ConfirmReadOnly -> Maybe TargetId -> MoveFile
     -> NoodleOS (Headers '[ Header "HX-Trigger" NoodleOSEvent ] (Html ()))
move sessionId _ _ mTargetId (MoveFile src tgt) = withTask sessionId \_ -> do
  env      <- ask
  targetId <- withQueryParam mTargetId
  storage  <- makeStorageForTargetId sessionId targetId
  root     <- withSession sessionId \s -> getRoot env s targetId

  srcPaths <- traverse (fromClientPathChecked root) src
  tgtPath  <- fromClientPathChecked root tgt

  -- check before take action
  checkedSrcPaths <- catMaybes <$> for srcPaths \srcPath -> do
    isTgtDir <- storage.isDirectory tgtPath
    when (not isTgtDir) do
      throwIO (NoodleOSError InvalidDir "Target is not a directory")

    when (srcPath == tgtPath)  do
      throwIO (NoodleOSError InvalidDir "Can't move to the same directory")

    let srcStr = coerce srcPath :: FilePath
        tgtStr = coerce tgtPath :: FilePath

    if | (srcStr ++ "/") `isPrefixOf` (tgtStr ++ "/") -> do
           logAttention_ [i|[k4zm9x] move: circular move detected, skipping #{show srcPath}|]
           pure Nothing
       | coerce takeDirectory srcPath == tgtPath -> do
           logAttention_ [i|[k4zm9x] move: skipping #{show srcPath}, already in target directory|]
           pure Nothing
       | otherwise -> do
           let
               fileName = coerce takeFileName srcPath
               dstPath = tgtPath <./> fileName

           exists <- storage.doesExist dstPath
           if exists
             then do
               logAttention_ [i|[k4zm9x] move: skipping #{show srcPath}, name conflict at #{show dstPath}|]
               pure Nothing
             else pure $ Just srcPath

  -- The move itself, after this request has answered; then the folder as it is.
  let work = do
        withHistory sessionId (OpMove targetId src tgt) do
          unless (null checkedSrcPaths) do
            storage.mv [ (srcPath, tgtPath <./> coerce takeFileName srcPath) | srcPath <- checkedSrcPaths ]
        Just <$> runUIPartialUpdate sessionId targetId [UpdateView]

  UI.clear sessionId
  htmx <- runUIPartialUpdate sessionId targetId
    [ UpdateSideBar
    , UpdateControlPanel
    ]
  pure (work, addHeader FileMoved htmx)


download :: SessionId -> ConfirmLogin -> ConfirmRateLimitDownload -> Maybe TargetId -> [ClientPath]
         -> NoodleOS (Headers '[ Header "Content-Disposition" String ] (ConduitT () ByteString (ResourceT IO) ()))
download sessionId _ _ mTargetId clientPaths = do
  env      <- ask
  targetId <- withQueryParam mTargetId
  storage  <- makeStorageForTargetId sessionId targetId
  root     <- withSession sessionId \s -> getRoot env s targetId

  case clientPaths of
    [clientPath] -> do
      absPath <- fromClientPathChecked root clientPath
      file    <- storage.get absPath

      case file.isLink of
        BrokenLink -> throwIO (NoodleOSError InvalidPath "Can't download a broken link")
        _          -> pure ()

      conduit <- storage.download absPath

      let name = takeFileName (dropTrailingPathSeparator (coerce absPath))
          disposition = case file.content of
            Dir -> contentDisposition "attachment" (name <> ".zip")
            _   -> contentDisposition "attachment" name

      pure $ addHeader disposition conduit

    _ -> do
      zipPath <- liftIO do
        tempDir <- getTemporaryDirectory >>= canonicalizePath
        (p, h)  <- openTempFile tempDir "DXXXXXX.zip"
        hClose h
        pure p

      absPaths <- traverse (fromClientPathChecked root) clientPaths
      selected <- traverse storage.get absPaths
      -- Folders contribute every file under them. Symlinks are skipped, like
      -- Zip.packDir: a zip can't hold links, and following them could loop.
      let filesUnder file = case (file.isLink, file.content) of
            (NotLink, Dir)     -> concat <$> (storage.ls file.path >>= traverse filesUnder)
            (NotLink, Regular) -> pure [file]
            _                  -> pure []
      files <- concat <$> traverse filesUnder selected

      entries <- for files \file -> do
        conduit <- storage.readStream file Nothing Nothing
        chunks  <- liftIO . runResourceT . runConduit $ conduit .| sinkList
        pure Zip.Entry { entryName = coerce makeRelative root file.path, entryBytes = mconcat chunks }
      liftIO $ Zip.writeZip zipPath entries

      tag <- txt_pack <$> replicateM 8 (randomRIO ('a', 'z'))

      let conduit =
            Conduit.bracketP
              (pure ())
              (\_ -> removeFile zipPath)
              (\_ -> Conduit.sourceFile zipPath)
      pure $ addHeader (contentDisposition "attachment" (txt_unpack tag <> ".zip")) conduit


upload :: SessionId -> ConfirmLogin -> ConfirmReadOnly -> ConfirmRateLimitUpload -> Maybe TargetId -> MultipartData Mem
       -> NoodleOS (Html ())
upload sessionId _ _ _ mTargetId multipart = withTask sessionId \task -> do
  env           <- ask
  targetId      <- withQueryParam mTargetId
  (root, dir, access) <- withSession sessionId \s -> do
    TargetView _ td <- getTarget env s targetId
    root            <- getRoot env s targetId
    dir             <- readTVar td.currentDir
    pure (root, dir, td.access)
  -- Said now: the upload itself runs after this request has answered.
  unless (allows access Write dir) (denied "upload here")
  uploadCounter <- newTVarIO @_ @Integer 0
  let taskCount = fromIntegral (length multipart.files)
      progressed n = Notifier.notify task.notifications UploadProgressed
        { taskId = task.taskId, progress = n, htmxResponse = Nothing }

      -- The files, after this request has answered; then the folder as it is.
      work = do
        atomically (progressed 0)
        storage <- makeStorageForTargetId sessionId targetId
        forConcurrently_ multipart.files \filedata -> do
          let clientPath = ClientPath.toClientPath root (AbsPath (coerce dir </> txt_unpack filedata.fdFileName))
          withHistory sessionId (OpUpload targetId clientPath) (Storage.upload storage dir filedata)
          atomically do
            modifyTVar' uploadCounter (+ 1)
            n <- readTVar uploadCounter
            progressed (n % max 1 taskCount)
        htmx <- runUIPartialUpdate sessionId targetId [UpdateView, UpdateSideBar]
        atomically (progressed 1)
        pure (Just htmx)

  htmx <- UI.index sessionId targetId
  pure (work, htmx)


-- | The file a request names (`file`), in the target it names, with that
-- target's storage as this session may use it.
--
-- The target: the query parameter (<img src> and window.open can't send
-- headers), else the X-NoodleOS-TargetId header (fetch). Never a default: a
-- request without either has no way of saying which target it means.
requested :: Env -> SessionId -> Request -> IO (Either NoodleOSError (AnyTarget, FileInfo, Storage NoodleOS))
requested env sessionId req = runNoodleOS env do
  let query   = queryString req
      mFile   = join (lookup "file" query)
      mTarget = join (lookup "target" query) <|> lookup "X-NoodleOS-TargetId" (requestHeaders req)
  target <- do
    tid <- case mTarget of
      Nothing  -> throwIO (NoodleOSError InvalidPath "no target: give ?target= or X-NoodleOS-TargetId")
      Just raw -> either (\_ -> throwIO (NoodleOSError InvalidPath "invalid storage")) pure
                    (parseUrlPiece @TargetId (txt_decode raw))
    targets <- readTVarIO env.targets
    maybe (throwIO (NoodleOSError InvalidPath "unknown storage")) pure (lookup tid targets)
  storage <- makeStorageForTarget sessionId target
  clientPath <- do
    text <- txt_decode <$> withQueryParam mFile
    case parseUrlPiece @ClientPath text of
      Right c  -> pure c
      Left err -> throwIO do HTTPError err404 { errBody = [i|#{err}|] }
  path <- fromClientPathChecked (targetRoot target) clientPath
  file <- storage.get path
  pure (target, file, storage)


-- | An error, as a raw handler answers it: with the error's own status (400
-- for a refused path, say), not a 500.
answerError :: NoodleOSError -> Response
answerError err =
  let e = toServerError err
  in responseLBS (mkStatus e.errHTTPCode (bs_packChars e.errReasonPhrase)) [] e.errBody


-- | A small picture of an image (NoodleOS.Thumbnail), for the grid: made the
-- first time it's asked for, kept beside the index of names, and made again
-- only when the file is another version. Where none can be made (a type
-- that isn't read, an image too large to), the browser is sent to the file
-- itself, as before there were thumbnails.
--
-- Takes what `serve` takes (`file`, `target`, and `v`, the file's version,
-- which lets the browser keep the picture until the file changes).
thumbnail :: Env -> SessionId -> ConfirmLogin -> ConfirmRateLimitDownload -> Tagged NoodleOS Application
thumbnail env sessionId _ _ = Tagged $ \req respond -> do
  let itself = respond (responseLBS status302 [ ("Location", "/serve" <> rawQueryString req) ] "")
      kept mime bytes
        | bs_null bytes = itself
        | otherwise     = respond $ responseLBS status200
            [ ("Content-Type", txt_encode mime)
            , ("Cache-Control", if isJust (lookup "v" (queryString req)) then "private, max-age=31536000, immutable" else "private, max-age=60")
            ] (lBS_fromStrict bytes)
  requested env sessionId req >>= \case
    Left err -> respond (answerError err)
    Right (target, file, storage) -> case Location.inside target file.path of
      Just at | Thumbnail.canMake file.mimetype, maybe False (<= Thumbnail.sourceAtMost) file.size -> do
        let version = txt_pack (File.version file)
        FileIndex.thumbnailOf env.fileIndex at version >>= \case
          Just (mime, bytes) -> kept mime bytes
          Nothing -> do
            -- A few at a time: each holds an image whole in memory. One that
            -- can't be made is kept as that (no bytes), not to be tried again.
            made <- bracket_ (waitQSem env.fileIndex.making) (signalQSem env.fileIndex.making) $ tryAny do
              source <- runNoodleOS env (storage.readStream file Nothing Nothing) >>= either throwIO pure
              bytes  <- lBS_toStrict <$> runResourceT (runConduit (source .| Conduit.sinkLazy))
              evaluate (force' (Thumbnail.make bytes))
            let (mime, bytes) = case made of
                  Right (Just t) -> (t.mime, t.bytes)
                  _              -> ("", "")
            _ <- tryAny (FileIndex.keepThumbnail env.fileIndex at version mime bytes)
            kept mime bytes
      _ -> itself
  where
    -- The bytes, made now: not when they're sent.
    force' = fmap (\t -> t.bytes `seq` t)


serve :: Env -> SessionId -> ConfirmLogin -> ConfirmRateLimitDownload -> Tagged NoodleOS Application
serve env sessionId _ _ = Tagged $ \req respond -> do
  let query = queryString req
  res <- requested env sessionId req

  let respondError = respond . answerError

  case res of
    Left err -> respondError err
    Right (_, fileInfo, _) | Just size <- fileInfo.size, Unsatisfiable <- requestedRange req size ->
      respond $ responseLBS status416
        [ ("Content-Range", bs_packChars (printf "bytes */%d" size))
        , ("Accept-Ranges", "bytes")
        ] ""
    Right (_, fileInfo, storage) -> do
      let fileSize = fromMaybe 0 fileInfo.size

          etag = bs_packChars ("\"" <> File.version fileInfo <> "\"")

          -- RFC 7232 Last-Modified header value.
          lastModified = bs_packChars . maybe "" (time_format "%a, %d %b %Y %H:%M:%S GMT") $ fileInfo.mtime

          -- 304 when If-None-Match matches our ETag (range requests always bypass).
          isNotModified =
            case lookup "If-None-Match" (requestHeaders req) of
              Just v  -> v == etag
              Nothing -> False

          -- A URL that names the version (`v`, as thumbnails do) is a different
          -- URL once the file changes: the browser keeps what it got, without
          -- asking again. Any other URL is checked again after a minute.
          cacheControl
            | isJust (lookup "v" query) = "private, max-age=86400, immutable"
            | otherwise                 = "private, max-age=60"

          cacheHeaders =
            [ ("ETag",          etag)
            , ("Cache-Control", cacheControl)
            ] ++ [("Last-Modified", lastModified) | not (bs_null lastModified)]

      -- Short-circuit with 304 for conditional GETs (thumbnails, repeat visits).
      if isNotModified
        then respond $ responseLBS status304 cacheHeaders ""
        else do
          -- We need handle the Range header to support video seek. A file of
          -- unknown size (a Google Doc, exported as it's read) is sent whole,
          -- without a length.
          let range = maybe FullContent (requestedRange req) fileInfo.size
              (status, mOff, mLen) = case range of
                                       Partial s e -> (status206, Just s, Just (e - s + 1))
                                       _           -> (status200, Nothing, Nothing)

              renderRangeHeader s e t = bs_packChars $ printf "bytes %d-%d/%d" s e t

              from = fromMaybe 0 mOff
              len  = fromMaybe 0 mLen
              to   = from + len - 1

              headers = [ ("Content-Type", fileInfo.mimetype) ]
                    ++ [ ("Accept-Ranges", "bytes") | isJust fileInfo.size ]
                    ++ cacheHeaders
                    ++ if status == status206
                          then [ ("Content-Range", renderRangeHeader from  to fileSize)
                               , ("Content-Length", bs_packChars (show len))
                               ]
                          else [ ("Content-Length", bs_packChars (show fileSize)) | isJust fileInfo.size ]

          -- Open the stream before responding: the storage checks the path here
          -- (e.g. refuses a symlink pointing outside the root), and once the
          -- status line is sent it's too late to report that.
          mStream <- runNoodleOS env do
            storage.readStream fileInfo mOff mLen

          case mStream of
            Left err     -> respondError err
            Right stream ->
              respond do
                responseStream status headers $ \send flush ->
                  runResourceT . runConduit
                    $ stream
                    .| Conduit.mapM_C \chunk -> liftIO do send (BB.fromByteString chunk); flush


-- | How to answer a request's Range header, given the file size.
data RangeRequest
  = FullContent             -- ^ no usable Range header: send the whole file (200)
  | Partial Integer Integer -- ^ inclusive byte range, already clamped to the file (206)
  | Unsatisfiable           -- ^ the range starts past the end of the file (416)


-- | Only the first range is honoured. Following RFC 9110 §14.1.2: a last-byte-pos
-- past EOF is clamped to the last byte, a first-byte-pos at or past EOF is
-- unsatisfiable, and a malformed range (last < first) is ignored.
requestedRange :: Request -> Integer -> RangeRequest
requestedRange req fileSize =
  case lookup "Range" (requestHeaders req) >>= parseByteRanges of
    Just (ByteRangeFromTo s e : _)
      | e < s         -> FullContent
      | s >= fileSize -> Unsatisfiable
      | otherwise     -> Partial s (min e (fileSize - 1))
    Just (ByteRangeFrom s : _)
      | s >= fileSize -> Unsatisfiable
      | otherwise     -> Partial s (fileSize - 1)
    _                 -> FullContent
