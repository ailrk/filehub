{-# LANGUAGE TupleSections #-}
{-# LANGUAGE CPP #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE TypeFamilies #-}
module NoodleOS.Target.S3 where

import NoodleOS.Prelude
import NoodleOS.Target.Types (TargetId(..), Target, IsTarget(..), HasTargetId(..))
import Amazonka.Env qualified as Amazonka
import Amazonka.Types qualified as Amazonka
import Data.UUID.V5 qualified as UUID
import Data.UUID (UUID)
import Amazonka qualified
import Text.Read (readMaybe)
import Network.URI qualified as URI
import System.Environment qualified as Environment
import Amazonka.S3 qualified as Amazonka
import Text.Debug (Debug(..))
import Log (logInfo_, MonadLog)

#ifdef DEBUG
import UnliftIO (stdout)
import Amazonka.Env (Env'(..))
#endif


data S3


instance Debug (Target S3) where
  debug S3Backend { targetId, bucket } =
    mconcat
      [ "[<S3Backend>, "
      , debug targetId, ", "
      , txt_unpack bucket
      , "]"
      ]


instance HasTargetId (Target S3) where
  getTargetId S3Backend { targetId } = targetId


instance IsTarget S3 where
  data instance Target S3 = S3Backend
    { targetId    :: TargetId
    , bucket      :: Text
    , env         :: Amazonka.Env
    , eventsQueue :: Maybe Text   -- ^ an SQS queue the bucket's events are sent to (its URL): see NoodleOS.Storage.S3.watch
    }

  data instance Config S3 = Config
    { bucket      :: String
    , eventsQueue :: Maybe Text
    }
    deriving (Show, Eq, Generic)


instance Debug (Config S3) where debug = show


-- | The default `discover` method only discover `AWS_ACCESS_KEY_ID`, `AWS_SECRET_ACCESS_KEY`,
--   and `AWS_SESSION_TOKEN`. To set custom endpoint url, we also need to hand `AWS_ENDPOINT_URL`.
targetNs :: UUID
targetNs = UUID.generateNamed UUID.namespaceDNS (bs_unpack $ txt_encode (txt_pack "noodleos.target.s3"))

initialize :: (MonadLog m, MonadIO m) => Config S3 -> m (Target S3)
initialize opt = do
  let bucket   = txt_pack opt.bucket
      targetId = TargetId $ UUID.generateNamed targetNs (bs_unpack $ txt_encode bucket)
  service    <- liftIO makeS3Service
  env        <- liftIO do Amazonka.configureService service <$> Amazonka.newEnv Amazonka.discover
  logInfo_ [i|[ive9d4] Initialized: #{targetId} - S3 #{bucket}|]
#ifdef DEBUG
  logger <- Amazonka.newLogger Amazonka.Info stdout
  pure S3Backend { targetId, bucket, env = env { logger = logger }, eventsQueue = opt.eventsQueue }
#else
  pure S3Backend { targetId, bucket, env, eventsQueue = opt.eventsQueue }
#endif
  where
    makeS3Service :: IO Amazonka.Service
    makeS3Service = do
      mUrl <- lookupAWSEndpointURL
      -- A custom endpoint (MinIO, SeaweedFS, R2, ...): its scheme decides https,
      -- its port defaults by scheme (uriPort is ":9000", hence the drop), and
      -- buckets are addressed by path (host/bucket/key), which self-hosted
      -- stores need and the hosted ones accept.
      let setEndpointURL svc =
            case mUrl >>= \url -> (url,) <$> url.uriAuthority of
              Nothing -> svc
              Just (url, auth) ->
                let secure = URI.uriScheme url /= "http:"
                    host   = bs_packChars auth.uriRegName
                    port   = fromMaybe (if secure then 443 else 80) (readMaybe (drop 1 auth.uriPort))
                 in (Amazonka.setEndpoint secure host port svc)
                      { Amazonka.s3AddressingStyle = Amazonka.S3AddressingStylePath }
      pure $ setEndpointURL Amazonka.defaultService

      where
        lookupAWSEndpointURL = do
          Environment.lookupEnv "AWS_ENDPOINT_URL" <&> \case
            Nothing -> Nothing
            Just "" -> Nothing
            Just v  -> URI.parseURI $ v
