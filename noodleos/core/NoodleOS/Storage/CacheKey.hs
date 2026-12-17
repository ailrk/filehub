{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE KindSignatures #-}
-- | The cache keys of storage backends, one style for all of them:
--
-- > st:<backend>:<scope…>:<kind>:<identifier>     e.g. st:s3:<target id>:d:/photos
--
-- The kind names what's cached and fixes its type ("file" is a FileInfo,
-- "dir" a listing), so a key can't be read back as something else. The scope
-- is the target's id for remote backends; local files are keyed by their
-- absolute path alone, which is the same file whichever target shows it.
module NoodleOS.Storage.CacheKey
  ( CacheKind(..)
  , storageKey
  ) where

import NoodleOS.Prelude
import Cache.Key (CacheKey, mkCacheKey)
import Data.ByteString.Builder (Builder)
import Data.File (FileInfo)
import GHC.TypeLits (Symbol)


class CacheKind (s :: Symbol) a | s -> a where
  kindTag :: Builder

instance CacheKind "file"         FileInfo   where kindTag = "f"
instance CacheKind "dir"          [FileInfo] where kindTag = "d"
instance CacheKind "file-content" ByteString where kindTag = "fc"
instance CacheKind "is-directory" Bool       where kindTag = "id"
instance CacheKind "bucket-size"  Integer    where kindTag = "bs"


storageKey :: forall s a. CacheKind s a => Builder -> [Builder] -> Builder -> CacheKey a
storageKey backend scope identifier = mkCacheKey (["st", backend] <> scope <> [kindTag @s, identifier])
