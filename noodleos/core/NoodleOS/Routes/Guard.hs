-- | What a route's guards hand its handler. A route says which guards it has
-- with `AuthProtect` (NoodleOS.Routes); each lets the request through or
-- refuses it (NoodleOS.Server.Handler), and gives the handler one of these as
-- proof that it did: a handler taking a `ConfirmLogin` can't be reached by
-- someone not logged in.
module NoodleOS.Routes.Guard
  ( ConfirmReadOnly(..)
  , ConfirmDesktopOnly(..)
  , ConfirmMobilOnly(..)
  , ConfirmLogin(..)
  , ConfirmRateLimitLogin(..)
  , ConfirmRateLimitUpload(..)
  , ConfirmRateLimitDownload(..)
  , ConfirmRateLimitSearch(..)
  , ConfirmRateLimitSharedLink(..)
  , RequestScheme(..)
  ) where

import NoodleOS.Prelude


data ConfirmReadOnly    = ConfirmReadOnly
data ConfirmDesktopOnly = ConfirmDesktopOnly
data ConfirmMobilOnly   = ConfirmMobilOnly
data ConfirmLogin       = ConfirmLogin

data ConfirmRateLimitLogin      = ConfirmRateLimitLogin
data ConfirmRateLimitUpload     = ConfirmRateLimitUpload
data ConfirmRateLimitDownload   = ConfirmRateLimitDownload
data ConfirmRateLimitSearch     = ConfirmRateLimitSearch
data ConfirmRateLimitSharedLink = ConfirmRateLimitSharedLink


-- | Whether the client reached us over HTTPS. Decides if cookies can carry
-- `Secure`: browsers drop a Secure cookie set over plain http (localhost is the
-- one exception), which made login loop forever on http://<lan-ip>.
data RequestScheme = Http | Https
  deriving (Show, Eq)
