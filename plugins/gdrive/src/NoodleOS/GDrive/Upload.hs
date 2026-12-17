-- | Uploads, streamed: Drive's resumable upload, a chunk at a time, so a file
-- of any size passes through in constant memory. A chunk that fails is
-- resumed from what Drive says it has.
module NoodleOS.GDrive.Upload
  ( Destination(..)
  , upload
  , defaultChunkSize
  ) where

import Control.Exception (throwIO, try)
import Control.Monad (when)
import Data.Aeson (object, (.=))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.Text (Text)
import Data.Text.Encoding qualified as TE
import NoodleOS.GDrive.Files (Object, objectFields)
import NoodleOS.GDrive.Http
import NoodleOS.Sidecar.Plugin (PluginError(..), failWith)
import Network.HTTP.Client (Response, BodyReader, brConsume, responseBody, responseHeaders, responseStatus)
import Network.HTTP.Types (Status(..))
import Data.ByteString.Lazy qualified as LBS


data Destination
  = NewFile Text Text     -- ^ a name, in a folder (its id)
  | Replace Text          -- ^ new contents for a file (its id)


-- | Drive wants chunks in multiples of 256 KiB.
defaultChunkSize :: Int
defaultChunkSize = 32 * 256 * 1024   -- 8 MiB


data Progress = Incomplete Int | Done Object


-- | Upload the bytes `next` gives, up to its Nothing.
upload :: Api -> Int -> Destination -> Text -> IO (Maybe ByteString) -> IO Object
upload api chunkSize dest mime next = do
  session <- start
  let loop offset pending = do
        (buf, eof) <- fill pending
        if not eof
          then do
            let (chunk, rest) = BS.splitAt chunkSize buf
            put session offset chunk (Nothing :: Maybe Int) >>= \case
              Incomplete acked -> resend acked offset chunk rest loop
              Done _           -> failWith "internal" "Google Drive finished the upload before its end"
          else do
            let total = offset + BS.length buf
            put session offset buf (Just total) >>= \case
              Done o           -> pure o
              Incomplete acked -> resend acked offset buf "" loop
  loop 0 []
  where
    -- Carry on from what Drive acknowledged, within the chunk just sent.
    resend acked offset chunk rest loop = do
      when (acked < offset || acked > offset + BS.length chunk) $
        failWith "internal" "Google Drive lost track of the upload"
      loop acked [BS.drop (acked - offset) chunk <> rest]

    -- At least a chunk's worth, or all that's left.
    fill pending = go (sum (map BS.length pending)) (reverse pending)
      where
        go n acc
          | n >= chunkSize = pure (BS.concat (reverse acc), False)
          | otherwise = next >>= \case
              Nothing -> pure (BS.concat (reverse acc), True)
              Just b  -> go (n + BS.length b) (b : acc)

    start = callStream api method path
      [ ("uploadType", Just "resumable"), ("supportsAllDrives", Just "true"), ("fields", Just (TE.encodeUtf8 objectFields)) ]
      (JsonBody meta) [("X-Upload-Content-Type", TE.encodeUtf8 mime)] \resp ->
        case lookup "Location" (responseHeaders resp) of
          Just l  -> pure (BC.unpack l)
          Nothing -> failWith "internal" "Google Drive didn't start the upload"
      where
        (method, path, meta) = case dest of
          NewFile name folder -> ("POST", "/upload/drive/v3/files", object [ "name" .= name, "parents" .= [folder] ])
          Replace fid         -> ("PATCH", "/upload/drive/v3/files/" <> show' fid, object [])

    -- One chunk; on a failure Drive may recover from, ask it where it got to.
    put session offset bytes total = go (0 :: Int)
      where
        range
          | BS.null bytes = "bytes */" <> maybe "*" show total
          | otherwise     = "bytes " <> show offset <> "-" <> show (offset + BS.length bytes - 1) <> "/" <> maybe "*" show total
        go attempt = try (send range bytes) >>= \case
          Right p -> pure p
          Left (e :: PluginError)
            | e.kind == "unavailable" && attempt < 5 -> do
                backoff attempt
                try (send ("bytes */" <> maybe "*" show total) "") >>= \case
                  Right (Incomplete acked) | acked == offset -> go (attempt + 1)
                  Right p -> pure p
                  Left (_ :: PluginError) -> go (attempt + 1)
            | otherwise -> throwIO e
        send r b = callStreamN 1 api "PUT" session [] (RawBody "application/octet-stream" b) [("Content-Range", BC.pack r)] progress

    progress :: Response BodyReader -> IO Progress
    progress resp
      | statusCode (responseStatus resp) == 308 =
          -- "Range: bytes=0-N": Drive has N+1 bytes; no Range, none.
          pure $ Incomplete case lookup "Range" (responseHeaders resp) >>= BS.stripPrefix "bytes=0-" >>= BC.readInt of
            Just (n, _) -> n + 1
            Nothing     -> 0
      | otherwise = do
          body <- LBS.fromChunks <$> brConsume (responseBody resp)
          Done <$> decodeOr "Google Drive answered the upload oddly" body

    show' = BC.unpack . TE.encodeUtf8
