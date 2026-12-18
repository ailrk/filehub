{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE TypeFamilies #-}
-- | A WebDAV server (Nextcloud, ownCloud, a NAS, `rclone serve webdav`, …)
-- as a target. The password is never in the config: `password_env` names the
-- environment variable that holds it (NOODLEOS_WEBDAV_PASSWORD if not named).
-- The username can also be in the URL (`https://alice@host/dav`), which is
-- how the --webdav flag takes one.
module NoodleOS.Target.WebDAV where

import NoodleOS.Prelude
import Data.UUID (UUID)
import Data.UUID.V5 qualified as UUID
import Log (logInfo_, MonadLog)
import Network.HTTP.Client (Manager)
import Network.HTTP.Client.TLS (newTlsManager)
import System.Environment (lookupEnv)
import NoodleOS.Target.Types (TargetId(..), Target, IsTarget(..), HasTargetId(..))
import Text.Debug (Debug(..))


data WebDAV


instance IsTarget WebDAV where
  data instance Target WebDAV = WebDAVBackend
    { targetId    :: TargetId
    , url         :: Text                         -- ^ the folder on the server: noodleOS's "/", without a trailing slash
    , username    :: Maybe Text
    , passwordEnv :: Maybe Text                   -- ^ kept to save the target as configured
    , credentials :: Maybe (ByteString, ByteString)  -- ^ user and password, for basic auth
    , manager     :: Manager
    }

  data instance Config WebDAV = Config
    { url         :: String
    , username    :: Maybe String
    , passwordEnv :: Maybe String   -- ^ the name of the environment variable with the password
    }
    deriving (Show, Eq)


instance Debug (Target WebDAV) where
  debug WebDAVBackend { targetId, url } = mconcat [ "[<WebDAVBackend>, ", debug targetId, ", ", txt_unpack url, "]" ]


instance Debug (Config WebDAV) where debug = show


instance HasTargetId (Target WebDAV) where
  getTargetId WebDAVBackend { targetId } = targetId


targetNs :: UUID
targetNs = UUID.generateNamed UUID.namespaceDNS (bs_unpack $ txt_encode (txt_pack "noodleos.target.webdav"))


initialize :: (MonadLog m, MonadIO m) => Config WebDAV -> m (Target WebDAV)
initialize cfg = do
  let (url, urlUser) = splitUser (txt_dropWhileEnd' (== '/') (txt_pack cfg.url))
      username = (txt_pack <$> cfg.username) <|> urlUser
      -- The same server and folder, as the same user, is the same target.
      targetId = TargetId $ UUID.generateNamed targetNs
                   (bs_unpack (txt_encode (url <> maybe "" ("|" <>) username)))
  password <- liftIO $ lookupEnv (fromMaybe "NOODLEOS_WEBDAV_PASSWORD" cfg.passwordEnv)
  manager  <- newTlsManager
  logInfo_ [i|[wd4k1p] Initialized: #{targetId} - WebDAV #{url}|]
  pure WebDAVBackend
    { targetId    = targetId
    , url         = url
    , username    = username
    , passwordEnv = txt_pack <$> cfg.passwordEnv
    , credentials = (\u -> (txt_encode u, maybe "" (txt_encode . txt_pack) password)) <$> username
    , manager     = manager
    }
  where
    txt_dropWhileEnd' p = txt_reverse . txt_dropWhile p . txt_reverse
    -- "https://alice@host/dav" -> ("https://host/dav", Just "alice"). A
    -- password there ("alice:pw@") is dropped: it belongs in the environment.
    splitUser u = case txt_breakOn "://" u of
      (scheme, rest) | not (txt_null rest) ->
        let (authority, path) = txt_breakOn "/" (txt_drop 3 rest)
            -- The last "@" ends the user: a username may be an email address.
            (hostR, atUserR)  = txt_breakOn "@" (txt_reverse authority)
         in if txt_null atUserR
              then (u, Nothing)
              else ( scheme <> "://" <> txt_reverse hostR <> path
                   , Just (fst (txt_breakOn ":" (txt_reverse (txt_drop 1 atUserR)))) )
      _ -> (u, Nothing)
