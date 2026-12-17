-- | `noodleos-gdrive login`: sign in to Google in a browser, and save the
-- refresh token as an `authorized_user` credentials file for a target to use.
-- It's the OAuth flow for installed apps: a one-off server on 127.0.0.1
-- receives Google's redirect; PKCE ties the code to this run.
module NoodleOS.GDrive.Login
  ( Client(..)
  , readClient
  , login
  ) where

import Control.Exception (bracket)
import Control.Monad (unless, when)
import Crypto.Hash (Digest, SHA256, hash)
import Crypto.Random (getRandomBytes)
import Data.Aeson (Value, object, (.:), (.:?), (.=), withObject)
import Data.Aeson qualified as Aeson
import Data.Aeson.Types (Parser, parseEither)
import Data.ByteArray (convert)
import Data.ByteString qualified as BS
import Data.ByteString.Base64.URL qualified as B64
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as LBS
import Data.Text (Text)
import Data.Text.Encoding qualified as TE
import NoodleOS.GDrive.Auth (driveScope)
import Network.HTTP.Client
import Network.HTTP.Types (Status(..), parseQuery, renderSimpleQuery)
import Network.Socket
import Network.Socket.ByteString (recv, sendAll)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import System.Posix.Files (ownerReadMode, ownerWriteMode, setFileMode, unionFileModes)


-- | An OAuth client of type "Desktop app", from the Cloud console.
data Client = Client { clientId :: Text, clientSecret :: Text }


-- | The client from the JSON the console downloads ({"installed": {...}}).
readClient :: FilePath -> IO Client
readClient path = do
  bytes <- LBS.readFile path
  case Aeson.decode bytes >>= either (const Nothing) Just . parseEither parser of
    Just c  -> pure c
    Nothing -> die' (path <> " isn't an OAuth client file (Cloud console → Credentials → OAuth client → Desktop app → Download JSON)")
  where
    parser :: Value -> Parser Client
    parser = withObject "client" \o -> do
      inner <- o .:? "installed" >>= maybe (o .: "web") pure
      withObject "installed" (\i -> Client <$> i .: "client_id" <*> i .: "client_secret") inner


login :: Manager -> Client -> FilePath -> IO ()
login manager client out = do
  verifier <- urlSafe <$> getRandomBytes 48
  state    <- urlSafe <$> getRandomBytes 16
  let challenge = urlSafe (convert (hash verifier :: Digest SHA256))
  bracket listener close \sock -> do
    port <- socketPort sock
    let redirect = "http://127.0.0.1:" <> BC.pack (show port)
        url = "https://accounts.google.com/o/oauth2/v2/auth" <> renderSimpleQuery True
          [ ("client_id", TE.encodeUtf8 client.clientId)
          , ("redirect_uri", redirect)
          , ("response_type", "code")
          , ("scope", TE.encodeUtf8 driveScope)
          , ("access_type", "offline")
          , ("prompt", "consent")
          , ("code_challenge", challenge)
          , ("code_challenge_method", "S256")
          , ("state", state)
          ]
    putStrLn "Open this in a browser on this machine, and allow access:\n"
    BC.putStrLn url
    putStrLn "\n(Signing in from another machine? Forward the port first: ssh -L <port>:127.0.0.1:<port> …)"
    query <- receiveRedirect sock
    when (lookup "state" query /= Just (Just state)) (die' "the answer from Google wasn't for this sign-in")
    code <- case (lookup "code" query, lookup "error" query) of
      (Just (Just c), _) -> pure c
      (_, Just (Just e)) -> die' ("Google said: " <> BC.unpack e)
      _                  -> die' "Google's answer had no code"
    req <- urlEncodedBody
      [ ("grant_type", "authorization_code"), ("code", code), ("redirect_uri", redirect), ("code_verifier", verifier)
      , ("client_id", TE.encodeUtf8 client.clientId), ("client_secret", TE.encodeUtf8 client.clientSecret) ]
      <$> parseRequest "https://oauth2.googleapis.com/token"
    resp <- httpLbs req manager
    unless (statusCode (responseStatus resp) == 200) $
      die' ("Google refused the sign-in: " <> take 500 (BC.unpack (LBS.toStrict (responseBody resp))))
    refresh <- case Aeson.decode (responseBody resp) >>= either (const Nothing) Just . parseEither (withObject "token" (.:? "refresh_token")) of
      Just (Just (r :: Text)) -> pure r
      _ -> die' "Google gave no refresh token (remove noodleos's access at myaccount.google.com/permissions and try again)"
    LBS.writeFile out (Aeson.encode (object
      [ "type" .= ("authorized_user" :: Text), "client_id" .= client.clientId
      , "client_secret" .= client.clientSecret, "refresh_token" .= refresh ]))
    setFileMode out (ownerReadMode `unionFileModes` ownerWriteMode)
    putStrLn ("\nSaved " <> out <> ". Use it in a target:\n\n[[target]]\ntype        = \"gdrive\"\ncredentials = \"" <> out <> "\"")
  where
    urlSafe = BC.takeWhile (/= '=') . B64.encode

    listener = do
      sock <- socket AF_INET Stream defaultProtocol
      bind sock (SockAddrInet 0 (tupleToHostAddress (127, 0, 0, 1)))
      listen sock 4
      pure sock

    -- The browser's request to the redirect: GET /?code=…&state=… HTTP/1.1
    receiveRedirect sock = do
      (conn, _) <- accept sock
      request <- readHead conn ""
      let target = case BC.words (BC.takeWhile (/= '\r') request) of
            (_ : t : _) -> t
            _           -> ""
          query = parseQuery (BC.drop 1 (BC.dropWhile (/= '?') target))
      if null query || BC.isPrefixOf "/favicon" target
        then close conn >> receiveRedirect sock
        else do
          sendAll conn (BC.unlines
            [ "HTTP/1.1 200 OK", "Content-Type: text/html; charset=utf-8", "Connection: close", ""
            , "<!doctype html><title>noodleOS</title><p style='font:16px system-ui;margin:3em'>Done: you can close this tab and go back to the terminal." ])
          close conn
          pure query

    readHead conn acc
      | "\r\n\r\n" `BS.isInfixOf` acc || BS.length acc > 16384 = pure acc
      | otherwise = do
          more <- recv conn 4096
          if BS.null more then pure acc else readHead conn (acc <> more)


die' :: String -> IO a
die' msg = hPutStrLn stderr ("noodleos-gdrive: " <> msg) >> exitFailure


