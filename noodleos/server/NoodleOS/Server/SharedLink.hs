{-# LANGUAGE NamedFieldPuns #-}
module NoodleOS.Server.SharedLink
  ( shared
  , sharedFile
  , sharedPreview
  , sharedAuth
  , sharedAuthPost
  , share
  , shareForFile
  , shareAuto
  , shareLinks
  , revokeLink
  , editLinkForm
  , shareLinkRow
  , updateLink
  , linkStorage
  ) where

import NoodleOS.Prelude
import Control.Monad.Reader (MonadReader(..))
import Data.ClientPath (ClientPath(..), AbsPath(..))
import Data.Text.Encoding qualified as T
import Data.Text.Encoding.Error (lenientDecode)
import Network.Mime.Extended (isMime)
import Data.UUID qualified as UUID
import NoodleOS.Server.Cookie qualified as Cookies
import Conduit (ConduitT, ResourceT)
import Data.File (File(..), FileType(..))
import System.FilePath (takeFileName)
import NoodleOS.Env (Env(..))
import NoodleOS.Error (NoodleOSError(..))
import NoodleOS.Server.Handler (ConfirmLogin, ConfirmRateLimitSharedLink(..))
import NoodleOS.History (Operation(..), recordHistory)
import NoodleOS.Monad
import NoodleOS.Session (SessionId(..), Session(..), TargetView(..), TargetSessionData(..), targetStorageOf, targetRoot, fromClientPathChecked, withSession, modifySession, getRoot, getTarget)
import Data.Set qualified as Set
import NoodleOS.Access (Access(..), Right(..), allows, denied, guardStorage)
import NoodleOS.Room qualified as Room
import Control.Monad (filterM)
import NoodleOS.Server.Util (withQueryParam, contentDisposition, inLanguageOf, inDefaultLanguage)
import NoodleOS.Target.Types (AnyTarget, TargetId)
import NoodleOS.SharedLink
import NoodleOS.Sort (sortFiles, SortFileBy(..))
import NoodleOS.Storage (Storage(..), readAll)
import NoodleOS.Template.SharedView qualified as Template.Shared
import NoodleOS.Types (ShareRequest(..), ShareLinkType(..), SharedLinkAuth(..), SharedLinkUpdate(..))
import Lucid hiding (for_)
import Network.HTTP.Types.Header (hLocation, hSetCookie)
import Prelude hiding (init, readFile)
import Servant (addHeader, Header, Headers, err303, err400, err404, err403, errBody, errHeaders)
import UnliftIO (tryAny)
import Web.Cookie (SetCookie(..), defaultSetCookie)


-- | Serve a shared link: show the folder browser or redirect to auth.
shared :: SessionId -> Maybe SharedLinkPermit -> ConfirmRateLimitSharedLink -> SharedLinkHash -> Maybe ClientPath -> NoodleOS (Html ())
shared sessionId mClientPermit _ hash mClientPath = do
  env  <- ask
  let pool = env.sharedLinkPool
  mLink <- lookupSharedLink hash pool
  case mLink of
    Nothing -> throwIO (HTTPError err404 { errBody = "Link not found or expired" })
    Just link
      | link.revoked -> throwIO (HTTPError err403 { errBody = "Link revoked" })
      | otherwise -> do
          authorized <- checkPermit sessionId mClientPermit hash
          if authorized
            then renderShared link mClientPath
            else if singleUseConsumed link
              then throwIO (HTTPError err403 { errBody = "Single-use link already used" })
              else goAuth hash


checkPermit :: SessionId -> Maybe SharedLinkPermit -> SharedLinkHash -> NoodleOS Bool
checkPermit sessionId mClientPermit hash = do
  mPermitSet <- withSession sessionId (pure . (.sharedLinkPermit))
  case (mClientPermit, mPermitSet) of
    (Just clientPermit, Just (SharedLinkPermitSet sessionPermit hashes))
      | clientPermit == sessionPermit && hash `set_member` hashes -> pure True
    _ -> pure False


renderShared :: SharedLink -> Maybe ClientPath -> NoodleOS (Html ())
renderShared link mClientPath = do
  env <- ask
  targets <- atomically (readTVar env.targets)
  case lookup link.targetId targets of
    Nothing -> throwIO (HTTPError err404 { errBody = "Storage not found" })
    Just target -> do
      let root       = targetRoot target
          sharedRoot = link.file.path
      -- Also for a single file's page: a link that no longer works shows nothing.
      storage <- linkStorage link target
      case link.file.content of
        Regular ->
          inDefaultLanguage (Template.Shared.sharedPage link target [link.file] mClientPath)
        Dir -> do
          dir <- case mClientPath of
                   Nothing -> pure sharedRoot
                   Just cp -> do
                     p <- fromClientPathChecked root cp
                     pure (if isWithin sharedRoot p then p else sharedRoot)
          files   <- sortFiles ByNameUp <$> storage.ls dir
          inDefaultLanguage (Template.Shared.sharedPage link target files mClientPath)


-- | Serve a single file from a shared link.
-- When `inline` is True, Content-Disposition is set to inline (useful for PDF iframes).
sharedFile :: SessionId -> Maybe SharedLinkPermit -> ConfirmRateLimitSharedLink -> SharedLinkHash -> Bool -> Maybe ClientPath
           -> NoodleOS (Headers '[Header "Content-Disposition" String] (ConduitT () ByteString (ResourceT IO) ()))
sharedFile sessionId mClientPermit _ hash inline mClientPath = do
  env <- ask
  let pool = env.sharedLinkPool
  mLink <- lookupSharedLink hash pool
  case mLink of
    Nothing -> throwIO (HTTPError err404 { errBody = "Link not found or expired" })
    Just link
      | link.revoked        -> throwIO (HTTPError err403 { errBody = "Link revoked" })
      | singleUseConsumed link -> throwIO (HTTPError err403 { errBody = "Single-use link already used" })
      | otherwise -> do
          authorized <- case link.passcode of
            Nothing -> pure True  -- no passcode = public link, skip permit check
            Just _  -> checkPermit sessionId mClientPermit hash
          unless authorized $ goAuth hash
          clientPath <- case mClientPath of
            Nothing -> throwIO (HTTPError err400 { errBody = "No file specified" })
            Just cp -> pure cp
          targets <- atomically (readTVar env.targets)
          case lookup link.targetId targets of
            Nothing -> throwIO (HTTPError err404 { errBody = "Storage not found" })
            Just target -> do
              let root       = targetRoot target
                  sharedRoot = link.file.path
              absPath <- fromClientPathChecked root clientPath
              unless (isWithin sharedRoot absPath) $
                throwIO (HTTPError err403 { errBody = "Path not within shared root" })
              storage <- linkStorage link target
              file    <- storage.get absPath
              case file.content of
                Dir     -> throwIO (HTTPError err400 { errBody = "Cannot download a directory" })
                Regular -> do
                  conduit <- storage.download absPath
                  let ClientPath cp = clientPath
                      filename      = takeFileName (coerce cp)
                      disposition   = contentDisposition (if inline then "inline" else "attachment") filename
                  pure $ addHeader disposition conduit


-- | Render a preview page for a single file in a shared link.
sharedPreview :: SessionId -> Maybe SharedLinkPermit -> ConfirmRateLimitSharedLink -> SharedLinkHash -> Maybe ClientPath -> NoodleOS (Html ())
sharedPreview sessionId mClientPermit _ hash mClientPath = do
  env <- ask
  let pool = env.sharedLinkPool
  mLink <- lookupSharedLink hash pool
  case mLink of
    Nothing -> throwIO (HTTPError err404 { errBody = "Link not found or expired" })
    Just link
      | link.revoked -> throwIO (HTTPError err403 { errBody = "Link revoked" })
      | otherwise -> do
          authorized <- checkPermit sessionId mClientPermit hash
          unless authorized $
            if singleUseConsumed link
              then throwIO (HTTPError err403 { errBody = "Single-use link already used" })
              else goAuth hash
          clientPath <- case mClientPath of
            Nothing -> throwIO (HTTPError err400 { errBody = "No file specified" })
            Just cp -> pure cp
          targets <- atomically (readTVar env.targets)
          case lookup link.targetId targets of
            Nothing -> throwIO (HTTPError err404 { errBody = "Storage not found" })
            Just target -> do
              let root       = targetRoot target
                  sharedRoot = link.file.path
              absPath <- fromClientPathChecked root clientPath
              unless (isWithin sharedRoot absPath) $
                throwIO (HTTPError err403 { errBody = "Path not within shared root" })
              storage <- linkStorage link target
              file    <- storage.get absPath
              case file.content of
                Dir -> throwIO (HTTPError err400 { errBody = "Cannot preview a directory" })
                Regular -> do
                  mText <- if file.mimetype `isMime` "text"
                    then do
                      bytes <- readAll storage file
                      pure (Just (T.decodeUtf8With lenientDecode bytes))
                    else pure Nothing
                  inDefaultLanguage (Template.Shared.sharedPreviewPage link file clientPath mText)


-- | What a visitor reaches through a link: its target's storage, narrowed
-- to the link's file or folder (to list and read), and to what its maker may
-- still do there. A link is its maker's right, handed on: when they may no
-- longer share the file (the right was taken, or they were removed), the
-- link stops working.
linkStorage :: SharedLink -> AnyTarget -> NoodleOS (Storage NoodleOS)
linkStorage link target = do
  env    <- ask
  makers <- case link.creator of
    Nothing  -> pure Everything
    Just aid -> atomically (Room.accessOf env (Just aid) link.targetId (targetRoot target))
  let scope = Only [(link.file.path, Set.fromList [List, Read])]
  unless (allows makers Share link.file.path) do
    throwIO (HTTPError err403 { errBody = "This link no longer works: whoever made it may not share this any more" })
  guardStorage scope . guardStorage makers <$> targetStorageOf target


singleUseConsumed :: SharedLink -> Bool
singleUseConsumed link = link.linkType == SingleUse && link.accessCount > 0


isWithin :: AbsPath -> AbsPath -> Bool
isWithin (AbsPath root) (AbsPath path) = (root ++ "/") `isPrefixOf` path || root == path


goAuth :: SharedLinkHash -> NoodleOS a
goAuth (SharedLinkHash hashText) =
  throwIO (HTTPError err303
    { errHeaders = [(hLocation, "/s/auth?hash=" <> txt_encode hashText)] })


-- | Show the auth page (passcode form) or auto-issue a permit if no passcode is required.
sharedAuth :: SessionId -> ConfirmRateLimitSharedLink -> Maybe SharedLinkHash -> NoodleOS (Html ())
sharedAuth sessionId _ mHash = do
  case mHash of
    Nothing -> pure noLinkPage
    Just hash -> do
      env <- ask
      let pool = env.sharedLinkPool
      mLink <- lookupSharedLink hash pool
      case mLink of
        Nothing   -> pure expiredPage
        Just link
          | singleUseConsumed link -> pure usedPage
          | otherwise ->
              case link.passcode of
                Nothing -> autoIssue sessionId hash link
                Just _  -> inDefaultLanguage (Template.Shared.sharedAuthPage hash False)
  where
    noLinkPage  = toHtml ("No link specified." :: Text)
    expiredPage = toHtml ("This link has expired or does not exist." :: Text)
    usedPage    = toHtml ("This single-use link has already been used." :: Text)


autoIssue :: SessionId -> SharedLinkHash -> SharedLink -> NoodleOS (Html ())
autoIssue sessionId hash link = do
  cookie <- performIssue sessionId hash
  when (link.linkType == SingleUse) do
    env <- ask
    consumeSharedLink hash env.sharedLinkPool
  let SharedLinkHash hashText = hash
  throwIO (HTTPError err303
    { errHeaders = [ (hLocation, "/s/" <> txt_encode hashText)
                   , (hSetCookie, Cookies.renderSetCookie cookie)
                   ] })


-- | Handle passcode submission for a shared link.
sharedAuthPost :: SessionId -> ConfirmRateLimitSharedLink -> SharedLinkAuth -> NoodleOS (Html ())
sharedAuthPost sessionId _ SharedLinkAuth { hash = hashText, passcode = submittedPasscode } = do
  let hash = SharedLinkHash hashText
  env <- ask
  let pool = env.sharedLinkPool
  mLink <- lookupSharedLink hash pool
  case mLink of
    Nothing   -> pure (toHtml ("This link has expired or does not exist." :: Text))
    Just link ->
      case link.passcode of
        Nothing ->
          autoIssue sessionId hash link
        Just expected ->
          if checkPasscode expected submittedPasscode
            then do
              cookie <- performIssue sessionId hash
              when (link.linkType == SingleUse) do
                consumeSharedLink hash pool
              throwIO (HTTPError err303
                { errHeaders = [ (hLocation, "/s/" <> txt_encode hashText)
                               , (hSetCookie, Cookies.renderSetCookie cookie)
                               ] })
            else
              inDefaultLanguage (Template.Shared.sharedAuthPage hash True)


performIssue :: SessionId -> SharedLinkHash -> NoodleOS SetCookie
performIssue sessionId hash = do
  mExisting <- withSession sessionId (pure . (.sharedLinkPermit))
  (SharedLinkPermit permitUuid, newSet) <- issuePermit mExisting hash
  modifySession sessionId \s ->
    pure $ s { sharedLinkPermit = Just newSet }
  pure defaultSetCookie
    { setCookieName     = "sharedlink_permit"
    , setCookieValue    = UUID.toASCIIBytes permitUuid
    , setCookieHttpOnly = True
    , setCookiePath     = Just "/"
    , setCookieSecure   = False
    }


-- | Create a new shared link for a file/directory.
share :: SessionId -> ConfirmLogin -> Maybe TargetId -> ShareRequest -> NoodleOS (Html ())
share sessionId _ mTargetId req = do
  env      <- ask
  targetId <- withQueryParam mTargetId
  let pool = env.sharedLinkPool
  targets <- atomically (readTVar env.targets)

  case lookup targetId targets of
    Nothing -> throwIO (HTTPError err404 { errBody = "Storage not found" })
    Just target -> do
      let root = targetRoot target
      absPath <- fromClientPathChecked root req.file
      needShare sessionId targetId absPath
      storage <- targetStorageOf target
      file    <- storage.get absPath
      linkType <- mkLinkType req
      let mPasscode = SharedLinkPasscode <$> req.passcode
      me   <- withSession sessionId (pure . (.authId))
      link <- (\l -> (l :: SharedLink) { creator = me }) <$> createSharedLink file targetId linkType req.readonly mPasscode
      addSharedLink link pool
      recordHistory sessionId (OpShare targetId req.file link.hash) True
      inLanguageOf sessionId (Template.Shared.shareCreatedModal link.hash)
  where
    mkLinkType ShareRequest { linkType, expiryHours } = case linkType of
      ShareSingleUse  -> pure SingleUse
      ShareIndefinite -> pure Indefinite
      ShareExpiry     -> do
        let hours = maybe 24 id expiryHours
        now <- liftIO time_now
        pure (Expiry (fromIntegral (hours * 3600) `time_add` now))


-- | Return the hash of an active no-passcode share link for the given file, or 404.
shareForFile :: SessionId -> ConfirmLogin -> Maybe TargetId -> Maybe ClientPath -> NoodleOS Text
shareForFile sessionId _ mTargetId mClientPath = do
  clientPath <- case mClientPath of
    Nothing -> throwIO (HTTPError err400 { errBody = "No file specified" })
    Just cp -> pure cp
  env      <- ask
  targetId <- withQueryParam mTargetId
  root <- withSession sessionId \s -> getRoot env s targetId
  absPath <- fromClientPathChecked root clientPath
  now <- liftIO time_now
  all_ <- getAllSharedLinks env.sharedLinkPool
  let active l = not l.revoked
              && l.targetId == targetId
              && l.file.path == absPath
              && isNothing l.passcode
              && case l.linkType of { Expiry t -> t > now; _ -> True }
  case filter active all_ of
    SharedLink { hash = SharedLinkHash h } : _ -> pure h
    []                                         -> throwIO (HTTPError err404 { errBody = "No share link found" })


-- | Return existing or create new indefinite readonly no-passcode share link; returns hash.
shareAuto :: SessionId -> ConfirmLogin -> Maybe TargetId -> Maybe ClientPath -> NoodleOS Text
shareAuto sessionId confirmLogin mTargetId mClientPath = do
  clientPath <- case mClientPath of
    Nothing -> throwIO (HTTPError err400 { errBody = "No file specified" })
    Just cp -> pure cp
  result <- tryAny (shareForFile sessionId confirmLogin mTargetId mClientPath)
  case result of
    Right h -> pure h
    Left _  -> do
      env      <- ask
      targetId <- withQueryParam mTargetId
      targets <- atomically (readTVar env.targets)
      case lookup targetId targets of
        Nothing -> throwIO (HTTPError err404 { errBody = "Storage not found" })
        Just target -> do
          let root = targetRoot target
          absPath <- fromClientPathChecked root clientPath
          needShare sessionId targetId absPath
          storage <- targetStorageOf target
          file    <- storage.get absPath
          me      <- withSession sessionId (pure . (.authId))
          link    <- (\l -> (l :: SharedLink) { creator = me }) <$> createSharedLink file targetId Indefinite True Nothing
          addSharedLink link env.sharedLinkPool
          recordHistory sessionId (OpShare targetId clientPath link.hash) True
          let SharedLinkHash h = link.hash
          pure h


-- | List all currently active shared links.
shareLinks :: SessionId -> ConfirmLogin -> NoodleOS (Html ())
shareLinks sessionId _ = activeLinks sessionId


-- | The links the session's user may manage: those of files they may share.
-- (A link is a way in: listing one to someone else would hand it over.)
activeLinks :: SessionId -> NoodleOS (Html ())
activeLinks sessionId = do
  env  <- ask
  now  <- liftIO time_now
  all_ <- getAllSharedLinks env.sharedLinkPool
  mine <- filterM (mayShare sessionId) all_
  let links = filter (\l -> not l.revoked && case l.linkType of { Expiry t -> t > now; _ -> True }) mine
  inLanguageOf sessionId (Template.Shared.shareLinksModal links)


-- | May the session's user share this file: have they the right to, there?
needShare :: SessionId -> TargetId -> AbsPath -> NoodleOS ()
needShare sessionId targetId path = do
  env <- ask
  TargetView _ td <- withSession sessionId \s -> getTarget env s targetId
  unless (allows td.access Share path) (denied "share this")


mayShare :: SessionId -> SharedLink -> NoodleOS Bool
mayShare sessionId link = do
  r <- try (needShare sessionId link.targetId link.file.path)
  pure (either (\(_ :: NoodleOSError) -> False) (const True) r)


-- | A link by its hash, if the session's user may manage it.
managedLink :: SessionId -> Maybe SharedLinkHash -> NoodleOS SharedLink
managedLink sessionId mHash = do
  env  <- ask
  hash <- maybe (throwIO (HTTPError err400 { errBody = "Missing hash" })) pure mHash
  link <- getSharedLink hash env.sharedLinkPool >>= maybe (throwIO (HTTPError err404 { errBody = "Link not found" })) pure
  needShare sessionId link.targetId link.file.path
  pure link


-- | Revoke a link; return the updated full modal.
revokeLink :: SessionId -> ConfirmLogin -> Maybe SharedLinkHash -> NoodleOS (Html ())
revokeLink sessionId _ mHash = do
  env  <- ask
  link <- managedLink sessionId mHash
  revokeSharedLink link.hash env.sharedLinkPool
  recordHistory sessionId (OpRevokeLink link.targetId link.hash) True
  activeLinks sessionId

-- | Return the edit form as a full modal replacement.
editLinkForm :: SessionId -> ConfirmLogin -> Maybe SharedLinkHash -> NoodleOS (Html ())
editLinkForm sessionId _ mHash = managedLink sessionId mHash >>= \link -> inLanguageOf sessionId (Template.Shared.linkEditModal link)


-- | Return the normal row for a link (used by shareLinkRow route).
shareLinkRow :: SessionId -> ConfirmLogin -> Maybe SharedLinkHash -> NoodleOS (Html ())
shareLinkRow sessionId _ mHash = managedLink sessionId mHash >>= \link -> inLanguageOf sessionId (Template.Shared.linkRow link)


-- | Update a link's attributes; return the updated full modal.
updateLink :: SessionId -> ConfirmLogin -> SharedLinkUpdate -> NoodleOS (Html ())
updateLink sessionId _ upd = do
  env <- ask
  _   <- managedLink sessionId (Just upd.hash)
  now <- liftIO time_now
  newLinkType <- case upd.linkType of
    ShareSingleUse  -> pure SingleUse
    ShareIndefinite -> pure Indefinite
    ShareExpiry     -> do
      let hours = maybe 24 id upd.expiryHours
      pure (Expiry (fromIntegral (hours * 3600) `time_add` now))
  newPasscode <- traverse (hashPasscode . SharedLinkPasscode) upd.passcode
  let modifier :: SharedLink -> SharedLink
      modifier link = link
        { linkType = newLinkType
        , passcode = newPasscode
        , readonly = upd.readonly
        }
  updateSharedLink upd.hash modifier env.sharedLinkPool
  activeLinks sessionId
