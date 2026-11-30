module Filehub.Auth.Types.AuthId (AuthId(..), authIdFromText) where

import Filehub.Prelude
import Crypto.Hash.SHA256 qualified as SHA256
import Data.Hashable (Hashable)
import Data.UUID (UUID)
import Data.UUID qualified as UUID
import Prelude hiding (readFile)


newtype AuthId = AuthId UUID
  deriving (Show, Eq, Ord)
  deriving newtype (Hashable)


-- | Derive a stable AuthId from an identity string (username or OIDC sub).
-- Uses the first 16 bytes of SHA256 to produce a deterministic UUID.
authIdFromText :: Text -> AuthId
authIdFromText t =
  let digest = SHA256.hash (txt_encode t)
  in AuthId $ fromMaybe (error "unreachable") $ UUID.fromByteString (lBS_fromStrict (bs_take 16 digest))
