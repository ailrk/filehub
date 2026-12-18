-- | What the programs noodleOS runs (backend and auth plugins) said, and what
-- became of them: the last lines, kept in memory for Settings → Debug. The
-- server's own log has them too.
module NoodleOS.Sidecar.Log
  ( PluginLog
  , new
  , record
  , recent
  ) where

import NoodleOS.Prelude


-- | Newest first.
newtype PluginLog = PluginLog (TVar [(UTCTime, Text)])


new :: IO PluginLog
new = PluginLog <$> newTVarIO []


record :: PluginLog -> Text -> IO ()
record (PluginLog lines') line = do
  now <- time_now
  atomically (modifyTVar' lines' (take kept . ((now, line) :)))
  where kept = 300


-- | Oldest first.
recent :: PluginLog -> IO [(UTCTime, Text)]
recent (PluginLog lines') = reverse <$> readTVarIO lines'
