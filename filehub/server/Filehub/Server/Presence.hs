{-# LANGUAGE NamedFieldPuns #-}
-- | Who else is in the workspace, and where: which workspace each open tab
-- is showing, which window it has in front. Tabs say where they are (when it
-- changes, and every so often); everyone on the same workspace document
-- hears of it at once.
--
-- It's only for now: kept in memory, never in the state file, and a tab not
-- heard from for a minute is forgotten.
module Filehub.Server.Presence (putPresence) where

import Filehub.Prelude
import Control.Monad.Reader (ask)
import Data.Aeson (Value, object, withObject, (.:), (.:?), (.=))
import Data.Aeson.Types (parseEither)
import Filehub.ActiveUser qualified as ActiveUser
import Filehub.ActiveUser (ActiveUser(..))
import Filehub.Auth.Types (AuthId)
import Filehub.Env (Env(..))
import Filehub.Error (FilehubError(..))
import Filehub.Handler (ConfirmLogin)
import Filehub.Monad (Filehub)
import Filehub.Notification.Notifier qualified as Notifier
import Filehub.Notification.Types (Notification(..))
import Filehub.Server.Profile (browserOf, displayNameOf)
import Filehub.Session (Pool(..), SessionId, Session(..), withSession)
import Servant (err400, errBody)


-- | A tab not heard from for this long has gone (tabs speak every 25 s).
forgottenAfter :: NominalDiffTime
forgottenAfter = 60

-- | No more tabs than this in one document: more is someone making them up.
mostTabs :: Int
mostTabs = 64


-- | A tab saying where it is (or that it's leaving). Answers with everyone
-- there now, the asker included, and tells the others.
putPresence :: SessionId -> ConfirmLogin -> Value -> Filehub Value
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
      let here = object
            [ "tab" .= form.tab, "name" .= name, "browser" .= maybe "A browser" browserOf s.userAgent
            , "workspace" .= form.workspace, "window" .= form.window ]
      peers <- atomically do
        rooms <- readTVar env.presence
        let present = map_filter (\(seen, _) -> now `time_diff` seen < forgottenAfter) (map_findWithDefault mempty aid rooms)
            room | form.leave                                              = map_delete form.tab present
                 | map_size present >= mostTabs && map_notMember form.tab present = present
                 | otherwise                                               = map_insert form.tab (now, here) present
        writeTVar env.presence (if map_null room then map_delete aid rooms else map_insert aid room rooms)
        pure (map snd (map_elems room))
      tellEveryone aid (PresenceChanged peers)
      pure (object [ "peers" .= peers ])
  where
    parser = withObject "presence" \o -> do
      tab       <- o .: "tab"
      workspace <- o .:? "workspace"
      window    <- o .:? "window"
      leave     <- fromMaybe False <$> o .:? "leave"
      pure Here { tab, workspace, window, leave }


-- | To every open tab on the document: the sender's session too (its other tabs).
tellEveryone :: AuthId -> Notification -> Filehub ()
tellEveryone aid notification = do
  env   <- ask
  mUser <- ActiveUser.lookupUser aid
  for_ mUser \user -> do
    sessions <- readTVarIO env.sessionPool.pool
    for_ user.sessions \sid ->
      for_ (map_lookup sid sessions) \s' -> atomically (Notifier.notify s'.notifications notification)


data Here = Here
  { tab       :: Text          -- ^ the tab's own id (a browser's tabs share one session)
  , workspace :: Maybe Text    -- ^ the workspace it's showing
  , window    :: Maybe Text    -- ^ the window it has in front, if any
  , leave     :: Bool          -- ^ the tab is closing
  }
