-- |
-- Maintainer  :  jimmy@ailrk.com
-- Copyright   :  (c) 2025-present Jinyang yao
--
-- Sending notifications to a session's open tabs.
--
-- Every notification sent to a session reaches each of its open @/listen@
-- connections, one per tab. (The tabs used to share one queue, so an event
-- reached only the tab that happened to read it first.)
--
-- Built on a broadcast 'TChan': each subscriber gets its own copy of
-- everything sent after it subscribed, and sending never blocks. With no tab
-- connected, notifications are dropped: tabs catch up when they open (the
-- workspace pulls its doc; task progress only matters to open tabs).
module NoodleOS.Notification.Notifier
  ( Notifier
  , Subscription
  , newNotifier
  , notify
  , subscribe
  , next
  , drain
  ) where

import NoodleOS.Prelude
import Control.Concurrent.STM.TChan (TChan, newBroadcastTChanIO, writeTChan, dupTChan, readTChan, tryReadTChan)
import NoodleOS.Notification.Types (Notification)


-- | Where a session's notifications are sent.
newtype Notifier = Notifier (TChan Notification)

-- | One @/listen@ connection's copy of the notifications.
newtype Subscription = Subscription (TChan Notification)


newNotifier :: MonadIO m => m Notifier
newNotifier = Notifier <$> liftIO newBroadcastTChanIO


-- | Send to every open connection of the session.
notify :: Notifier -> Notification -> STM ()
notify (Notifier chan) = writeTChan chan


-- | Start receiving: everything sent from now on.
subscribe :: Notifier -> STM Subscription
subscribe (Notifier chan) = Subscription <$> dupTChan chan


-- | The next notification; waits for one.
next :: Subscription -> STM Notification
next (Subscription chan) = readTChan chan


-- | Drop everything this subscription has received but not read.
drain :: Subscription -> STM ()
drain (Subscription chan) = fix \more -> tryReadTChan chan >>= maybe (pure ()) (const more)
