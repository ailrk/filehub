-- | Signing in to Google in a browser: the OAuth flow with PKCE, which ends
-- in an `authorized_user` credential (a refresh token) for a target to use.
--
-- Two ways to it. From noodleOS, an admin clicks the target: the plugin gives
-- the address to sign in at (`authorizeUrl`), Google sends the browser back
-- to noodleOS, and the plugin trades what came back for the credential
-- (`exchange`), which noodleOS keeps. Or `noodleos-gdrive login`, from a
-- terminal: a one-off server on 127.0.0.1 receives Google's redirect, and
-- the credential is saved to a file.
module NoodleOS.GDrive.Login
  ( Client(..)
  , readClient
  , clientFrom
  , SignIn(..)
  , newSignIn
  , googleSignIn
  , authorizeUrl
  , exchange
  , login
  ) where

import Control.Exception (bracket)
import Crypto.Hash (Digest, SHA256, hash)
import Crypto.Random (getRandomBytes)
import Data.Aeson (Value, object, (.:), (.:?), (.=), withObject)
import Data.Aeson qualified as Aeson
import Data.Aeson.Types (Parser, parseEither)
import Data.ByteArray (convert)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base64.URL qualified as B64
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as LBS
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import NoodleOS.GDrive.Auth (driveScope)
import Network.HTTP.Client
import Network.HTTP.Types (Status(..), parseQuery, renderSimpleQuery)
import Network.Socket
import Network.Socket.ByteString (recv, sendAll)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import System.Posix.Files (ownerReadMode, ownerWriteMode, setFileMode, unionFileModes)


-- | An OAuth client, from the Cloud console.
data Client = Client { clientId :: Text, clientSecret :: Text }


-- | The client from the JSON the console downloads ({"installed": {...}}, or "web").
clientFrom :: LBS.ByteString -> Maybe Client
clientFrom bytes = Aeson.decode bytes >>= either (const Nothing) Just . parseEither parser
  where
    parser :: Value -> Parser Client
    parser = withObject "client" \o -> do
      inner <- o .:? "installed" >>= maybe (o .: "web") pure
      withObject "installed" (\i -> Client <$> i .: "client_id" <*> i .: "client_secret") inner


readClient :: FilePath -> IO Client
readClient path = LBS.readFile path >>= maybe
  (die' (path <> " isn't an OAuth client file (Cloud console → Credentials → OAuth client → Desktop app → Download JSON)")) pure . clientFrom


-- | One sign-in under way: what ties Google's answer to it.
data SignIn = SignIn
  { verifier :: ByteString    -- ^ kept here; Google is shown only its hash, and asks for it at the end
  , state    :: ByteString    -- ^ comes back with the answer
  }

newSignIn :: IO SignIn
newSignIn = SignIn <$> (urlSafe <$> getRandomBytes 48) <*> (urlSafe <$> getRandomBytes 16)

urlSafe :: ByteString -> ByteString
urlSafe = BC.takeWhile (/= '=') . B64.encode


-- | Where Google signs people in, and where it trades a code for tokens.
googleSignIn :: (String, String)
googleSignIn = ("https://accounts.google.com/o/oauth2/v2/auth", "https://oauth2.googleapis.com/token")


-- | The address to sign in at; Google sends the browser to `redirect` after.
authorizeUrl :: String -> Client -> ByteString -> SignIn -> ByteString
authorizeUrl at client redirect signIn = BC.pack at <> renderSimpleQuery True
  [ ("client_id", TE.encodeUtf8 client.clientId)
  , ("redirect_uri", redirect)
  , ("response_type", "code")
  , ("scope", TE.encodeUtf8 driveScope)
  , ("access_type", "offline")
  , ("prompt", "consent")
  , ("code_challenge", urlSafe (convert (hash signIn.verifier :: Digest SHA256)))
  , ("code_challenge_method", "S256")
  , ("state", signIn.state)
  ]


-- | What Google sent back to the redirect (its query), traded for the
-- credential: an `authorized_user`, as NoodleOS.GDrive.Auth reads. Left why not.
exchange :: Manager -> String -> Client -> ByteString -> SignIn -> [(ByteString, Maybe ByteString)] -> IO (Either String Value)
exchange manager tokenUrl client redirect signIn query
  | lookup "state" query /= Just (Just signIn.state) = pure (Left "the answer from Google wasn't for this sign-in")
  | otherwise = case (lookup "code" query, lookup "error" query) of
      (Just (Just code), _) -> trade code
      (_, Just (Just e))    -> pure (Left ("Google said: " <> BC.unpack e))
      _                     -> pure (Left "Google's answer had no code")
  where
    trade code = do
      req <- urlEncodedBody
        [ ("grant_type", "authorization_code"), ("code", code), ("redirect_uri", redirect), ("code_verifier", signIn.verifier)
        , ("client_id", TE.encodeUtf8 client.clientId), ("client_secret", TE.encodeUtf8 client.clientSecret) ]
        <$> parseRequest tokenUrl
      resp <- httpLbs req manager
      pure if statusCode (responseStatus resp) /= 200
        then Left ("Google refused the sign-in: " <> take 500 (BC.unpack (LBS.toStrict (responseBody resp))))
        else case Aeson.decode (responseBody resp) >>= either (const Nothing) Just . parseEither (withObject "token" (.:? "refresh_token")) of
          Just (Just (refresh :: Text)) -> Right (object
            [ "type" .= ("authorized_user" :: Text), "client_id" .= client.clientId, "client_secret" .= client.clientSecret
            , "refresh_token" .= refresh, "token_uri" .= T.pack tokenUrl ])
          _ -> Left "Google gave no refresh token (remove noodleOS's access at myaccount.google.com/permissions and try again)"


-- | `noodleos-gdrive login`: sign in from a terminal, saving the credential to a file.
login :: Manager -> Client -> FilePath -> IO ()
login manager client out = do
  signIn <- newSignIn
  let (authUrl, tokenUrl) = googleSignIn
  bracket listener close \sock -> do
    port <- socketPort sock
    let redirect = "http://127.0.0.1:" <> BC.pack (show port)
    putStrLn "Open this in a browser on this machine, and allow access:\n"
    BC.putStrLn (authorizeUrl authUrl client redirect signIn)
    putStrLn "\n(Signing in from another machine? Forward the port first: ssh -L <port>:127.0.0.1:<port> …)"
    query <- receiveRedirect sock
    credential <- exchange manager tokenUrl client redirect signIn query >>= either die' pure
    LBS.writeFile out (Aeson.encode credential)
    setFileMode out (ownerReadMode `unionFileModes` ownerWriteMode)
    putStrLn ("\nSaved " <> out <> ". Use it in a target:\n\n[[target]]\ntype        = \"gdrive\"\ncredentials = \"" <> out <> "\"")
  where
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


