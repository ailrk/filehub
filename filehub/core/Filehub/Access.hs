{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE TupleSections #-}
-- | Access, enforced: what a session may do in a target (from its user's
-- grants), and a target's storage wrapped so that nothing else gets through.
-- Every request reaches files through such a storage, whatever the backend.
module Filehub.Access
  ( module Filehub.Access.Types
  , accessFor
  , isAdmin
  , guardStorage
  , denied
  ) where

import Filehub.Prelude
import Data.ClientPath (AbsPath(..), ClientPath(..), Root(..), fromClientPath)
import Data.File (File(..))
import Filehub.Access.Types
import Filehub.Auth.Types (AuthId)
import Filehub.Error (Error'(..), FilehubError(..))
import Filehub.Monad (Filehub)
import Filehub.Storage (Storage(..))
import System.FilePath (takeDirectory, takeFileName, (</>))
import Target.Types (TargetId)


-- | Is this who's logged in an admin? `open` is Filehub without logins:
-- everyone is. `configAdmins` are the config file's logins.
isAdmin :: Bool -> Set AuthId -> Users -> Maybe AuthId -> Bool
isAdmin open configAdmins users = \case
  _ | open -> True
  Nothing  -> False
  Just aid -> set_member aid configAdmins || maybe False (.admin) (map_lookup aid users)


-- | What a session may do in a target.
accessFor :: Bool -> Set AuthId -> Users -> Maybe AuthId -> TargetId -> Root -> Access
accessFor open configAdmins users mAuth tid root
  | isAdmin open configAdmins users mAuth = Everything
  | otherwise = Only
      [ (fromClientPath root (ClientPath g.path), g.rights)
      | Just aid <- [mAuth], Just u <- [map_lookup aid users], g <- u.grants, g.target == tid ]


denied :: String -> Filehub a
denied what = throwIO (FilehubError PermissionDenied ("You don't have permission to " <> what))


-- | The storage, letting through only what the access allows.
--
-- What follows a path (reading, listing, entering, writing) needs the right
-- where the path really is too (`Storage.resolve`), not only as it's named:
-- a symlink in a granted folder doesn't lead out of the grant. What acts on
-- an entry itself (deleting, renaming, moving it) doesn't follow it, so only
-- the folder it's in is resolved: a link can be deleted wherever it points.
guardStorage :: Access -> Storage Filehub -> Storage Filehub
guardStorage Everything s = s
guardStorage a@(Only grants) s = Storage
  { get         = \p -> see p >> s.get p
  , isDirectory = \p -> if visible a p then (lands p >>= \ok -> if ok then s.isDirectory p else pure False) else pure False
  , resolve     = s.resolve
  , doesExist   = \p -> if visible a p then s.doesExist p else pure False
  , ls          = \dir ->
      if | allows a List dir -> need List "see this folder" dir >> s.ls dir
         -- Above something granted: only the way down to it.
         | visible a dir     -> filter (\f -> visible a f.path) <$> s.ls dir
         | otherwise         -> denied "see this folder"
  , readStream  = \f off len -> need Read "open this file" f.path >> s.readStream f off len
  , download    = \p -> need Read "download this" p >> s.download p
  -- Writing over a file destroys what it held: that takes the delete right
  -- too. With write alone, files can be added, not replaced.
  , write       = \f -> do
      need Write "write here" f.path
      replaces <- s.doesExist f.path
      when replaces (need Delete "replace this file: that needs the delete right" f.path)
      s.write f
  , new         = \p -> need Write "create files here" p >> s.new p
  , newFolder   = \p -> need Write "create folders here" p >> s.newFolder p
  , rename      = \p name -> do
      needEntry Write "rename this" p
      needEntry Write "rename this" (AbsPath (takeDirectory p.unAbsPath </> name))
      s.rename p name
  , delete      = \p -> needEntry Delete "delete this" p >> s.delete p
  , mv          = \moves -> do
      for_ moves \(from, to) -> needEntry Delete "move this" from >> needEntry Write "move files here" to
      s.mv moves
  , copyLink    = \from to -> need Read "copy this" from >> need Write "write here" to >> s.copyLink from to
  }
  where
    see p = unless (visible a p) (denied "see this")
    need right what p = do
      unless (allows a right p) (denied what)
      ok <- real right p =<< s.resolve p
      unless ok (denied what)
    -- The entry itself, not what it may point to: its folder resolved, its name kept.
    needEntry right what p = do
      unless (allows a right p) (denied what)
      folder <- s.resolve (AbsPath (takeDirectory p.unAbsPath))
      ok <- real right p (AbsPath (folder.unAbsPath </> takeFileName p.unAbsPath))
      unless ok (denied what)
    -- Is `there` (where `p` really is) covered by the right? By a grant as
    -- named, or by one that is itself reached through a link (so resolved
    -- the same way).
    real right p there = do
      if there == p || allows a right there then pure True else do
        realGrants <- traverse (\(root, rs) -> (, rs) <$> s.resolve root) grants
        pure (allows (Only realGrants) right there)
    -- Entering a folder: wherever it leads must be somewhere that may be seen.
    lands p = do
      there <- s.resolve p
      pure (there == p || visible a there)
