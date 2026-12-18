module NoodleOS.Avatar.Types (Avatar(..)) where

import NoodleOS.Prelude


-- | A user's picture (NoodleOS.Avatar).
data Avatar = Avatar
  { version :: Int          -- ^ when it was set: a new picture is a new URL, so browsers can keep the old one
  , jpeg    :: ByteString
  }
