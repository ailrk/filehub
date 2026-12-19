{-# LANGUAGE NamedFieldPuns #-}
-- | Signing in to a target, for backends whose files are behind a sign-in
-- (Google Drive): an admin clicks the target, signs in where its files are,
-- and comes back with the target connected.
--
-- The plugin knows how its service signs people in; noodleOS only carries the
-- browser there and back. `auth/begin` gives the address to send it to (and
-- is told where the service should send it back: here); `auth/finish` is
-- given what came back, and answers with a credential. noodleOS keeps that
-- in the state file and hands it to the plugin whenever the target is opened
-- (NoodleOS.Targets.signedIn, NoodleOS.Target.Sidecar): plugins keep nothing
-- themselves.
--
-- One sign-in serves everyone the target is shared with, so it's an admin's
-- to do.
module NoodleOS.Server.TargetSignIn
  ( targetSignIn
  , targetSignedIn
  , signInPath
  , targetsHealth
  , targetWebhook
  ) where

import NoodleOS.Prelude
import Control.Monad.Reader (ask)
import Data.Aeson (Key, Object, Value, object, (.=), (.:), withObject)
import Data.Aeson.Key (fromText)
import Data.Aeson.Types (Parser, parseEither)
import NoodleOS.Error (NoodleOSError(..), Error'(..))
import NoodleOS.Server.Handler (ConfirmLogin, RequestScheme(..))
import NoodleOS.Monad (NoodleOS)
import NoodleOS.Session (requireAdmin)
import NoodleOS.Sidecar.Client (Manifest(..), Plugin(..), Supports(..), request, requestEither)
import NoodleOS.Sidecar.Shapes (tomlToJSON)
import NoodleOS.Targets qualified as Targets
import NoodleOS.Types (Env(..), SessionId)
import Servant (NoContent(..), err303, err403, err404, errBody, errHeaders)
import NoodleOS.Target.Sidecar (Sidecar, Target(..), ensureOpen)
import UnliftIO.Exception (tryAny)
import NoodleOS.Target.Types (TargetId, handleTarget, targetHandler, toText)


-- | Whether each remote target's files could be got at when last asked
-- (NoodleOS.Targets.checkHealth), by target id: the marks in the sidebar.
targetsHealth :: SessionId -> ConfirmLogin -> NoodleOS Value
targetsHealth _ _ = do
  env    <- ask
  health <- readTVarIO env.targetHealth
  pure (object [ fromText (toText tid) .= up | (tid, up) <- map_toList health ])


-- | What a target's service sent to the target's webhook: handed to its
-- plugin as it came (the JSON, and the Authorization it came with), for the
-- plugin to check and make what it will of. Whoever sent it is told only
-- whether it was taken: 404 where there's no such webhook, 403 where the
-- plugin won't have it.
targetWebhook :: TargetId -> Maybe Text -> Value -> NoodleOS NoContent
targetWebhook tid authorization body = do
  env     <- ask
  targets <- readTVarIO env.targets
  t <- case lookup tid targets >>= \t -> handleTarget t [ targetHandler @Sidecar id ] of
    Just t | t.plugin.manifest.supports.webhook -> pure t
    _ -> throwIO (HTTPError err404 { errBody = "No webhook here" })
  -- (Open, if it isn't yet: the plugin knows the target's token only then.)
  taken <- liftIO $ tryAny (ensureOpen t) >> (requestEither t.plugin "webhook" (object [ "target" .= toText tid, "authorization" .= authorization, "body" .= body ]))
  case taken of
    Right _ -> pure NoContent
    Left _  -> throwIO (HTTPError err403 { errBody = "Not taken" })


-- | Where signing in to a target starts.
signInPath :: TargetId -> Text
signInPath tid = "/targets/" <> toText tid <> "/sign-in"


-- | Send the browser to where the target's files are, to sign in.
targetSignIn :: TargetId -> SessionId -> ConfirmLogin -> RequestScheme -> Maybe Text -> NoodleOS NoContent
targetSignIn tid sessionId _ scheme host = do
  requireAdmin sessionId
  t <- signInTarget tid
  -- The service sends the browser back to noodleOS as this browser reaches it.
  let here = (case scheme of { Https -> "https://"; Http -> "http://" }) <> fromMaybe "localhost" host
  url <- ask' t "auth/begin" [ "redirect" .= (here <> "/targets/" <> toText tid <> "/signed-in") ] (.: "url")
  unless (any (`txt_isPrefixOf` url) ["https://", "http://"]) do
    throwIO (NoodleOSError TargetError "the plugin gave something that isn't an address to sign in at")
  redirectTo url


-- | Back from signing in: what the service sent along becomes the target's
-- credential, kept, and the target is opened with it.
targetSignedIn :: TargetId -> SessionId -> ConfirmLogin -> Maybe Text -> Maybe Text -> Maybe Text -> NoodleOS NoContent
targetSignedIn tid sessionId _ code state problem = do
  requireAdmin sessionId
  t <- signInTarget tid
  let query = object [ k .= v | (k, Just v) <- [ ("code" :: Key, code), ("state", state), ("error", problem) ] ]
  credential <- ask' t "auth/finish" [ "query" .= query ] (.: "credential") :: NoodleOS Value
  Targets.signedIn t credential
  redirectTo ("/?target=" <> toText tid)


-- | The target, if it's one that's signed in to from here.
signInTarget :: TargetId -> NoodleOS (Target Sidecar)
signInTarget tid = do
  env     <- ask
  targets <- readTVarIO env.targets
  case lookup tid targets >>= \t -> handleTarget t [ targetHandler @Sidecar id ] of
    Just t | t.plugin.manifest.supports.signIn -> pure t
    _ -> throwIO (HTTPError err404 { errBody = "That isn't a storage to sign in to" })


-- | Ask the target's plugin, about the target, and take one thing from its answer.
ask' :: Target Sidecar -> Text -> [(Key, Value)] -> (Object -> Parser a) -> NoodleOS a
ask' t method more wanted = do
  answer <- liftIO (request t.plugin method (object ([ "target" .= toText t.targetId, "config" .= tomlToJSON t.settings ] <> more)))
  either (\e -> throwIO (NoodleOSError TargetError ("the plugin answered " <> txt_unpack method <> " oddly: " <> e))) pure
    (parseEither (withObject "answer" wanted) answer)


redirectTo :: Text -> NoodleOS a
redirectTo url = throwIO (HTTPError err303 { errHeaders = [ ("Location", txt_encode url) ] })
