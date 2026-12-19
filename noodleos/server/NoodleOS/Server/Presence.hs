{-# LANGUAGE NamedFieldPuns #-}
-- | Who else is in the workspace, and where: which workspace each open tab
-- is showing, which window it has in front. Tabs say where they are (when it
-- changes, and every so often); everyone on the same workspace document
-- hears of it at once.
--
-- It's only for now: kept in memory, never in the state file, and a tab not
-- heard from for a minute is forgotten.
module NoodleOS.Server.Presence (putPresence, whoIsOn) where

import NoodleOS.Prelude
import Control.Monad.Reader (ask)
import Data.Aeson (Value, object, withObject, (.:), (.:?), (.=))
import Data.Aeson.Types (parseEither)
import NoodleOS.Auth.Types (AuthId, authIdKey)
import NoodleOS.Avatar qualified as Avatar
import NoodleOS.Workspace (documentFor, sessionsOn)
import NoodleOS.Env (Env(..))
import NoodleOS.Error (NoodleOSError(..))
import NoodleOS.Server.Handler (ConfirmLogin)
import NoodleOS.Monad (NoodleOS)
import NoodleOS.Notification.Notifier qualified as Notifier
import NoodleOS.Notification.Types (Notification(..))
import NoodleOS.Server.Profile (browserOf, displayNameOf)
import NoodleOS.Server.Util (inDefaultLanguage)
import NoodleOS.Template.Say (tr)
import NoodleOS.Session (SessionId, Session(..), withSession)
import Servant (err400, errBody)


-- | A tab not heard from for this long has gone (tabs speak every 25 s).
forgottenAfter :: NominalDiffTime
forgottenAfter = 60

-- | No more tabs than this in one document: more is someone making them up.
mostTabs :: Int
mostTabs = 64


-- | A tab saying where it is (or that it's leaving). Answers with everyone
-- there now, the asker included, and tells the others.
putPresence :: SessionId -> ConfirmLogin -> Value -> NoodleOS Value
putPresence sessionId _ body = do
  env <- ask
  s   <- withSession sessionId pure
  case s.authId of
    -- Without logins there's no shared document, and no one to tell apart.
    Nothing  -> pure (object [ "peers" .= ([] :: [Value]) ])
    Just aid -> do
      form <- either (const (throwIO (HTTPError err400 { errBody = "Bad presence" }))) pure (parseEither parser body)
      when (txt_null form.tab || txt_length form.tab > 64) (throwIO (HTTPError err400 { errBody = "Bad presence" }))
      now  <- liftIO time_now
      name <- displayNameOf aid
      -- Who sees whom goes by the document: a room's, for everyone in it.
      document <- documentFor aid
      avatars  <- readTVarIO env.avatars
      -- (Others read it: in the language sessions start in.)
      browser <- inDefaultLanguage (maybe (tr "A browser") browserOf s.userAgent)
      let here = object
            [ "tab" .= form.tab, "user" .= authIdKey aid, "name" .= name, "browser" .= (browser :: Text)
            , "avatar" .= Avatar.urlOf avatars aid
            , "workspace" .= form.workspace, "window" .= form.window ]
      peers <- atomically do
        rooms <- readTVar env.presence
        let present = stillThere now (map_findWithDefault mempty document rooms)
            room | form.leave                                              = map_delete form.tab present
                 | map_size present >= mostTabs && map_notMember form.tab present = present
                 | otherwise                                               = map_insert form.tab (now, aid, here) present
        writeTVar env.presence (if map_null room then map_delete document rooms else map_insert document room rooms)
        pure [ shown | (_, _, shown) <- map_elems room ]
      everyone <- sessionsOn document
      for_ everyone \o -> atomically (Notifier.notify o.notifications (PresenceChanged peers))
      pure (object [ "peers" .= peers ])
  where
    parser = withObject "presence" \o -> do
      tab       <- o .: "tab"
      workspace <- o .:? "workspace"
      window    <- o .:? "window"
      leave     <- fromMaybe False <$> o .:? "leave"
      pure Here { tab, workspace, window, leave }


-- | The tabs heard from lately.
stillThere :: UTCTime -> Map Text (UTCTime, AuthId, Value) -> Map Text (UTCTime, AuthId, Value)
stillThere now = map_filter \(seen, _, _) -> now `time_diff` seen < forgottenAfter


-- | Who has a workspace document open right now.
whoIsOn :: AuthId -> NoodleOS (Set AuthId)
whoIsOn document = do
  env  <- ask
  now  <- liftIO time_now
  tabs <- map_findWithDefault mempty document <$> readTVarIO env.presence
  pure (set_fromList [ aid | (_, aid, _) <- map_elems (stillThere now tabs) ])


data Here = Here
  { tab       :: Text          -- ^ the tab's own id (a browser's tabs share one session)
  , workspace :: Maybe Text    -- ^ the workspace it's showing
  , window    :: Maybe Text    -- ^ the window it has in front, if any
  , leave     :: Bool          -- ^ the tab is closing
  }
