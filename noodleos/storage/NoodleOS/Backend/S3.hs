{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE LambdaCase #-}
-- | S3 buckets (and S3-compatible stores) as targets: `type = "s3"`, `bucket = "name"`.
-- Credentials and endpoint come from the environment (see NoodleOS.Target.S3).
module NoodleOS.Backend.S3 (backend) where

import NoodleOS.Prelude
import NoodleOS.Storage.Changes (ChangeSource(..))
import Data.ClientPath (AbsPath(..), Root(..))
import Data.DiskUsage (DiskUsage(..))
import Data.Map.Strict qualified as Map
import NoodleOS.Backend.Types (Backend(..), TargetDisplay(..), Capabilities(..), Field(..))
import NoodleOS.Error (Error'(..), NoodleOSError(..))
import NoodleOS.Storage (MonadStorage, Storage(..), zipFolder)
import NoodleOS.Storage.S3 qualified as S3
import NoodleOS.Target.S3 (S3, Target(..), Config(..))
import NoodleOS.Target.S3 qualified as Target
import Text.Toml (TomlValue(..))
import Text.Toml qualified as Toml
import UnliftIO (tryAny)


backend :: Backend S3
backend = Backend
  { name         = "s3"
  , label        = "S3 Bucket"
  , fields       =
      [ Field { key = "bucket",       label = "Bucket",       placeholder = "bucket-name", required = True }
      , Field { key = "events_queue", label = "Events queue", placeholder = "an SQS queue's URL the bucket's events go to (optional)", required = False }
      ]
  , decode       = \tbl -> Config <$> Toml.getString "bucket" tbl <*> Toml.getOptText "events_queue" tbl
  , encode       = \S3Backend { bucket, eventsQueue } -> Map.fromList $
      [("bucket", TString bucket)] <> [ ("events_queue", TString q) | Just q <- [eventsQueue] ]
  , initialize   = Target.initialize
  -- Keys are paths from "/" (see NoodleOS.Storage.S3), so the root is "/".
  , root         = \_ -> Root (AbsPath "/")
  , display      = \S3Backend { bucket } -> TargetDisplay { icon = "bxs-cloud", name = bucket, location = bucket }
  , storage      = storage
  -- A bucket has no size limit: only what's used, by listing it.
  , usage        = \s3 -> either (const Nothing) (\used -> Just DiskUsage { total = 0, used })
                            <$> tryAny (S3.getBucketSize s3)
  , reachable    = fmap Just . S3.reachable
  -- A bucket tells of what happens in it only to a queue its owner sets up:
  -- with one, noodleOS is told as it happens; without, the bucket is walked.
  , changes      = \s3 -> maybe NoSignal (Pushed . S3.watch s3) s3.eventsQueue
  -- Listings are flat with folders implied by keys: no empty folders, no links.
  , capabilities = Capabilities { symlinks = False, folders = False }
  }


storage :: MonadStorage m => Target S3 -> Storage m
storage s3 =
  Storage
    { get         = S3.get s3
    , readStream  = S3.readStream s3
    , write       = S3.write s3
    , mv          = S3.mv s3
    , copyLink    = \_ _ -> throwIO (NoodleOSError TargetError "S3 has no symlinks")
    , rename      = S3.rename s3
    , delete      = S3.delete s3
    , new         = S3.new s3
    , newFolder   = \_ -> throwIO (NoodleOSError InvalidDir "S3 has no folders")
    , ls          = S3.ls s3
    -- A folder (a key prefix) is fetched and zipped here: S3 doesn't zip.
    , download    = \path -> S3.isDirectory s3 path >>= \case
        True  -> zipFolder (storage s3) path
        False -> S3.download s3 path
    , isDirectory = S3.isDirectory s3
    , resolve     = pure
    , doesExist   = \path -> do
        isDir <- S3.isDirectory s3 path
        if isDir then pure True else S3.exists s3 path
    }
