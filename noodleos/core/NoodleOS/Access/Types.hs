{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
-- | Who may do what. A user holds grants: each names a target, a folder of
-- it, and what the user may do there and below. Nothing is allowed that no
-- grant allows; an admin may do everything.
--
-- Users and their grants are kept in the state file (NoodleOS.Store), made
-- and changed by admins. The [[login]]s of the config file are admins, and
-- aren't stored: the config can always get you back in.
module NoodleOS.Access.Types
  ( Right(..)
  , rightName
  , rightFromName
  , Grant(..)
  , User(..)
  , Users
  , Access(..)
  , allows
  , visible
  , within
  ) where

import NoodleOS.Prelude
import Data.Aeson (FromJSON(..), ToJSON(..), object, withObject, (.:), (.:?), (.=))
import Data.ClientPath (AbsPath(..))
import Data.Set qualified as Set
import NoodleOS.Auth.Types (AuthId, PasswordHash(..))
import Servant (parseUrlPiece)
import NoodleOS.Target.Types (TargetId, toText)


data Right
  = List      -- ^ see what's in a folder
  | Read      -- ^ open and download files
  | Write     -- ^ upload, create, rename, move in: adding, never replacing
  | Delete    -- ^ delete, move out, replace a file's contents: what destroys
  | Share     -- ^ make share links
  deriving (Show, Eq, Ord, Enum, Bounded)


rightName :: Right -> Text
rightName = \case
  List -> "list"; Read -> "read"; Write -> "write"; Delete -> "delete"; Share -> "share"

rightFromName :: Text -> Maybe Right
rightFromName t = find ((== t) . rightName) [minBound .. maxBound]


-- | In this target, in this folder and below, these rights.
data Grant = Grant
  { target :: TargetId
  , path   :: FilePath        -- ^ from the target's root, "" for all of it
  , rights :: Set Right
  } deriving (Show, Eq)


data User = User
  { name     :: Text
  , email    :: Maybe Text            -- ^ an OIDC user's, lower case: who may sign in as them
  , provider :: Maybe Text            -- ^ who vouches for them. With an email: the OIDC provider (Nothing: any).
                                      --   Without: the auth plugin that checks their password (Nothing: noodleOS does)
  , password :: Maybe PasswordHash    -- ^ a password user's
  , admin    :: Bool
  , isRoot    :: Bool                  -- ^ root: an admin made with the setup secret, so the first one (NoodleOS.Users.mayChange)
  , grants   :: [Grant]
  } deriving (Show, Eq)


type Users = Map AuthId User


-- | What a session may do in one target: everything, or what its user's
-- grants there say (folders as absolute paths, each with its rights).
data Access = Everything | Only [(AbsPath, Set Right)]
  deriving (Show, Eq)


-- | Is `path` the folder `root`, or in it?
within :: AbsPath -> AbsPath -> Bool
within (AbsPath root) (AbsPath path) =
  let r = dropTrailing root
  in null r || r == dropTrailing path || (r <> "/") `isPrefixOf` path
  where dropTrailing = reverse . dropWhile (== '/') . reverse


allows :: Access -> Right -> AbsPath -> Bool
allows Everything _ _ = True
allows (Only gs) right path = any (\(root, rs) -> Set.member right rs && within root path) gs


-- | May it be seen at all: it's listable, or on the way down to something
-- granted (the folders above a grant can be walked through, showing only
-- the way).
visible :: Access -> AbsPath -> Bool
visible Everything _ = True
visible a@(Only gs) path = allows a List path || allows a Read path || any (\(root, _) -> within path root) gs


instance ToJSON Grant where
  toJSON g = object [ "target" .= toText g.target, "path" .= g.path, "rights" .= map rightName (Set.toList g.rights) ]

instance FromJSON Grant where
  parseJSON = withObject "grant" \o -> do
    target <- o .: "target" >>= either (fail . txt_unpack) pure . parseUrlPiece
    path   <- fromMaybe "" <$> o .:? "path"
    names  <- o .: "rights"
    rights <- maybe (fail "unknown right") (pure . Set.fromList) (traverse rightFromName names)
    pure Grant { target, path = dropWhile (== '/') path, rights }

instance ToJSON User where
  toJSON u = object
    [ "name" .= u.name, "email" .= u.email, "provider" .= u.provider, "admin" .= u.admin, "root" .= u.isRoot, "grants" .= u.grants
    , "password" .= fmap (\(PasswordHash h) -> txt_decode h) u.password ]

instance FromJSON User where
  parseJSON = withObject "user" \o -> do
    name     <- o .: "name"
    email    <- o .:? "email"
    provider <- o .:? "provider"
    password <- fmap (PasswordHash . txt_encode) <$> o .:? "password"
    admin    <- fromMaybe False <$> o .:? "admin"
    isRoot    <- fromMaybe False <$> o .:? "root"
    grants   <- fromMaybe [] <$> o .:? "grants"
    pure User { name, email, provider, password, admin, isRoot, grants }
