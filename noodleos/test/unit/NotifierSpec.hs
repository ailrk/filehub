module NotifierSpec (spec) where

import NoodleOS.Prelude
import NoodleOS.Notification.Notifier (newNotifier, notify, subscribe, next, drain)
import NoodleOS.Notification.Types (Notification (..))
import Test.Hspec


message :: Text -> Notification
message t = SimpleMessage { content = t }

contentOf :: Notification -> Maybe Text
contentOf = \n -> case n of
  SimpleMessage { content = t } -> Just t
  _                             -> Nothing


spec :: Spec
spec = describe "Notifier" do
  it "gives every connection its own copy of every notification" do
    notifier <- newNotifier
    tab1 <- atomically (subscribe notifier)
    tab2 <- atomically (subscribe notifier)
    atomically (notify notifier (message "a") >> notify notifier (message "b"))
    for_ [tab1, tab2] \tab -> do
      first  <- atomically (next tab)
      second <- atomically (next tab)
      map contentOf [first, second] `shouldBe` [Just "a", Just "b"]

  it "only delivers what was sent after subscribing" do
    notifier <- newNotifier
    atomically (notify notifier (message "before"))
    tab <- atomically (subscribe notifier)
    atomically (notify notifier (message "after"))
    received <- atomically (next tab)
    contentOf received `shouldBe` Just "after"

  it "never blocks the sender, even with no connection" do
    notifier <- newNotifier
    for_ [1 :: Int .. 10000] \_ -> atomically (notify notifier Pong)
    True `shouldBe` True

  it "drain drops only this connection's unread notifications" do
    notifier <- newNotifier
    tab1 <- atomically (subscribe notifier)
    tab2 <- atomically (subscribe notifier)
    atomically (notify notifier (message "stale"))
    atomically (drain tab1)
    atomically (notify notifier (message "fresh"))
    r1 <- atomically (next tab1)
    r2 <- atomically (next tab2)
    (contentOf r1, contentOf r2) `shouldBe` (Just "fresh", Just "stale")
