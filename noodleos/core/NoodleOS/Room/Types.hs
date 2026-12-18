module NoodleOS.Room.Types (Room(..)) where

import NoodleOS.Prelude
import NoodleOS.Access.Types (Grant)
import NoodleOS.Auth.Types (AuthId)


-- | A room people share (NoodleOS.Room).
data Room = Room
  { grants  :: [Grant]      -- ^ what whoever is in it may do there, besides what they may do anyway
  , members :: Set AuthId   -- ^ who may go in: those an admin added
  }
