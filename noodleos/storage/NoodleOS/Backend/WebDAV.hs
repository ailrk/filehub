{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE LambdaCase #-}
-- | WebDAV servers as targets:
--
-- > [[target]]
-- > type         = "webdav"
-- > url          = "https://cloud.example.com/remote.php/dav/files/me"
-- > username     = "me"                 # optional
-- > password_env = "NOODLEOS_DAV_PASS"   # optional: the variable with the password
module NoodleOS.Backend.WebDAV (backend) where

import NoodleOS.Prelude
import NoodleOS.Storage.Changes (ChangeSource(..))
import Data.ClientPath (AbsPath(..), Root(..))
import Data.Map.Strict qualified as Map
import NoodleOS.Backend.Types (Backend(..), TargetDisplay(..), Capabilities(..), Field(..))
import NoodleOS.Error (Error'(..), NoodleOSError(..))
import NoodleOS.Storage (MonadStorage, Storage(..), zipFolder)
import NoodleOS.Storage.WebDAV qualified as DAV
import NoodleOS.Target.WebDAV (WebDAV, Target(..), Config(..))
import NoodleOS.Target.WebDAV qualified as Target
import Text.Toml (TomlValue(..))
import Text.Toml qualified as Toml


backend :: Backend WebDAV
backend = Backend
  { name         = "webdav"
  , label        = "WebDAV"
  -- No password field: it isn't saved, only the name of the variable holding it.
  , fields       =
      [ Field { key = "url",          label = "URL",      placeholder = "https://host/dav/folder", required = True }
      , Field { key = "username",     label = "Username", placeholder = "username (optional)",     required = False }
      , Field { key = "password_env", label = "Password variable", placeholder = "NOODLEOS_DAV_PASS (optional)", required = False }
      ]
  , decode       = \tbl -> Config
      <$> Toml.getString "url" tbl
      <*> (fmap txt_unpack <$> Toml.getOptText "username" tbl)
      <*> (fmap txt_unpack <$> Toml.getOptText "password_env" tbl)
  -- Saved as configured: the password stays where it was (the environment).
  , encode       = \WebDAVBackend { url, username, passwordEnv } -> Map.fromList $
      [("url", TString url)]
      <> [ ("username", TString u)     | Just u <- [username] ]
      <> [ ("password_env", TString e) | Just e <- [passwordEnv] ]
  , initialize   = Target.initialize
  , root         = \_ -> Root (AbsPath "/")
  , display      = \WebDAVBackend { url } -> TargetDisplay
      { icon     = "bxs-server"
      , name     = lastSegment url
      , location = url
      }
  , storage      = storage
  , usage        = DAV.usage
  , reachable    = fmap Just . DAV.reachable
  -- Where a folder's ETag tells of everything under it, a walk skips what hasn't changed.
  , changes      = Probe . DAV.validator
  -- Real folders; no symlinks.
  , capabilities = Capabilities { symlinks = False, folders = True }
  }
  where
    -- "https://host/dav/files/me" -> "me"; a bare host stays the host.
    lastSegment u = case reverse (filter (not . txt_null) (txt_splitOn "/" (snd (txt_breakOn "://" u)))) of
      (s : _) -> s
      []      -> u


storage :: MonadStorage m => Target WebDAV -> Storage m
storage dav =
  Storage
    { get         = DAV.get dav
    , readStream  = DAV.readStream dav
    , write       = DAV.write dav
    , mv          = DAV.mv dav
    , copyLink    = \_ _ -> throwIO (NoodleOSError TargetError "WebDAV has no symlinks")
    , rename      = DAV.rename dav
    , delete      = DAV.delete dav
    , new         = DAV.new dav
    , newFolder   = DAV.newFolder dav
    , ls          = DAV.ls dav
    -- A folder is fetched and zipped here, as WebDAV servers don't zip.
    , download    = \path -> DAV.isDirectory dav path >>= \case
        True  -> zipFolder (storage dav) path
        False -> DAV.download dav path
    , isDirectory = DAV.isDirectory dav
    , resolve     = pure
    , doesExist   = DAV.doesExist dav
    }
