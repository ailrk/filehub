-- |
-- Maintainer  :  jimmy@ailrk.com
-- Copyright   :  (c) 2025-present Jinyang yao
--
-- Conceal the full absolute path by splitting a absolute path into
-- prefix part and the client part, the client part can be rendered safely in the frontend.
-- ClientPath is percent encoded, the frontend code can safely display it in the UI.
-- When the server receives a ClientPath, it will restore it to normal path by first decode
-- the percent encoding, then append the prefix prefix.
--
-- ClientPath is unique within a directory.
--
-- Note: S3 path is already absolute and fully qualified. Because prefix of S3 bucket is always "",
-- client path acts like a noop.
module Data.ClientPath
  ( ClientPath(..)
  , RawClientPath(..)
  , AbsPath(..)
  , Root(..)
  , (<./>)
  , newAbsPath
  , toClientPath
  , fromClientPath
  , toRawClientPath
  , fromRawClientPath
  , withinRoot
  , resolveDots
  , validateAbsPath
  , ClientPathView(..)
  , AsClientPathView(..)
  )
  where

import Control.Monad.IO.Class (MonadIO)
import Data.Aeson (ToJSON(..))
import Data.Coerce (coerce)
import Data.Hashable (Hashable(..))
import Data.List (stripPrefix, isPrefixOf)
import Network.URI.Encode qualified as URI.Encode
import Servant (FromHttpApiData (..), ToHttpApiData (..))
import System.FilePath ((</>), normalise, isAbsolute, dropTrailingPathSeparator, splitDirectories, joinPath, hasDrive)
import Text.Debug (Debug(..))


newtype Root = Root AbsPath
  deriving (Show, Ord, Eq)
  deriving newtype (Debug, Hashable, ToJSON)


newtype AbsPath = AbsPath { unAbsPath :: FilePath }
  deriving (Show, Ord, Eq)
  deriving newtype (Debug, Hashable, ToJSON)


(<./>) :: AbsPath -> AbsPath -> AbsPath
AbsPath a1 <./> AbsPath a2 = AbsPath (a1 </> a2)


newAbsPath :: FilePath -> Maybe AbsPath
newAbsPath path
  | isAbsolute path = Just (AbsPath path)
  | otherwise       = Nothing


-- | Filepath without the prefix part. The path is percent encoded safe to show in the frontend.
newtype ClientPath = ClientPath { unClientPath :: FilePath }
  deriving (Show, Ord, Eq)
  deriving newtype (Semigroup, Monoid, Hashable, Debug)


-- | ClientPath but not percent encoded
newtype RawClientPath = RawClientPath { unRawClientPath :: FilePath }
  deriving (Show, Ord, Eq)
  deriving newtype (Semigroup, Monoid, Hashable, Debug)


instance ToHttpApiData ClientPath where
  toUrlPiece (ClientPath p) = toUrlPiece p


instance FromHttpApiData ClientPath where
  parseUrlPiece p = ClientPath <$> parseUrlPiece p


instance ToJSON ClientPath where
  toJSON = toJSON . toUrlPiece


-- | Convert a file path into a ClientPath.
toClientPath :: Root -> AbsPath -> ClientPath
toClientPath (Root (AbsPath prefix)) (AbsPath path) =
  let RawClientPath rcp = toRawClientPath prefix path
   in ClientPath (URI.Encode.encode rcp)
{-# INLINE toClientPath #-}


fromClientPath :: Root -> ClientPath -> AbsPath
fromClientPath prefix (ClientPath cp) =
  let decoded = URI.Encode.decode cp
   in AbsPath (fromRawClientPath (coerce prefix) (RawClientPath decoded))
{-# INLINE fromClientPath #-}


-- | Remove the prefix part from the path, don't encode any characters.
--   prefix should starts with '/'. If not toRawClientPath will append one before stripping.
--   The path returned is guaranteed not start with '/'
toRawClientPath :: FilePath -> FilePath -> RawClientPath
toRawClientPath prefix path = do
  RawClientPath (normalise (ensureUnslash (removePrefix (ensureSlash prefix) path)))
{-# INLINE toRawClientPath #-}


-- | Prefix the client path. "." and ".." are resolved here, so a client path
-- like "../etc" ends up outside the prefix, where 'withinRoot' catches it.
fromRawClientPath :: FilePath -> RawClientPath -> FilePath
fromRawClientPath prefix (RawClientPath cp) = resolveDots (normalise (prefix </> ensureUnslash cp))
{-# INLINE fromRawClientPath #-}


-- | Resolve "." and ".." segments without touching the filesystem:
-- "/a/b/../c" is "/a/c". A ".." can't climb above the top ("/.." is "/",
-- "C:\\.." is "C:\\"). Uses the platform's separators, so it works on Windows.
resolveDots :: FilePath -> FilePath
resolveDots path =
  let (top, rest) = case splitDirectories path of
        d : ds | isAbsolute path || hasDrive d -> (Just d, ds)
        ds                                     -> (Nothing, ds)
      kept = reverse (foldl step [] rest)
      step acc seg
        | seg == "."  = acc
        | seg == ".." = drop 1 acc
        | otherwise   = seg : acc
   in joinPath (maybe kept (: kept) top)


removePrefix :: FilePath -> FilePath -> FilePath
removePrefix prefix path =
  case stripPrefix (normalise prefix) (normalise path) of
    Just removed -> removed
    Nothing -> path
{-# INLINE removePrefix #-}


ensureSlash :: FilePath -> FilePath
ensureSlash path =
  case path of
    '/':_ -> path
    _     -> '/':path


ensureUnslash :: FilePath -> FilePath
ensureUnslash path =
  case path of
    '/':rest -> rest
    _        -> path


-- | Check whether an AbsPath is within (or equal to) a Root.
-- S3 targets use an empty root string; for those we always return True because
-- S3 object keys cannot traverse the local filesystem.
withinRoot :: Root -> AbsPath -> Bool
withinRoot (Root (AbsPath root)) (AbsPath path)
  | null root = True
  | otherwise =
      let r = dropTrailingPathSeparator (normalise root)
      in (r ++ "/") `isPrefixOf` path || r == path


-- TODO: doesn't work with S3 paths — currently a noop that just wraps the path.
validateAbsPath :: MonadIO m => FilePath -> e -> m AbsPath
validateAbsPath path _ = pure (AbsPath path)


data ClientPathView = ClientPathView
  { clientPath :: ClientPath
  , hashPath   :: Word
  , path       :: AbsPath
  }


class AsClientPathView a where
  asClientPathView :: Root -> a -> ClientPathView


instance AsClientPathView AbsPath where
  asClientPathView root p =
    let cp = toClientPath root p
     in ClientPathView { clientPath = cp, hashPath = fromIntegral @_ @Word (hash cp), path = p }
  {-# INLINE asClientPathView #-}


instance AsClientPathView ClientPath where
  asClientPathView root cp =
    let p = fromClientPath root cp
     in ClientPathView { clientPath = cp, hashPath = fromIntegral @_ @Word (hash cp), path = p }
  {-# INLINE asClientPathView #-}
