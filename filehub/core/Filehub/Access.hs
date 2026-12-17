{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE NamedFieldPuns #-}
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
import System.FilePath (takeDirectory, (</>))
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
guardStorage :: Access -> Storage Filehub -> Storage Filehub
guardStorage Everything s = s
guardStorage a s = Storage
  { get         = \p -> see p >> s.get p
  , isDirectory = \p -> if visible a p then s.isDirectory p else pure False
  , doesExist   = \p -> if visible a p then s.doesExist p else pure False
  , ls          = \dir ->
      if | allows a List dir -> s.ls dir
         -- Above something granted: only the way down to it.
         | visible a dir     -> filter (\f -> visible a f.path) <$> s.ls dir
         | otherwise         -> denied "see this folder"
  , readStream  = \f off len -> need Read "open this file" f.path >> s.readStream f off len
  , download    = \p -> need Read "download this" p >> s.download p
  , write       = \f -> need Write "write here" f.path >> s.write f
  , new         = \p -> need Write "create files here" p >> s.new p
  , newFolder   = \p -> need Write "create folders here" p >> s.newFolder p
  , rename      = \p name -> do
      need Write "rename this" p
      need Write "rename this" (AbsPath (takeDirectory p.unAbsPath </> name))
      s.rename p name
  , delete      = \p -> need Delete "delete this" p >> s.delete p
  , mv          = \moves -> do
      for_ moves \(from, to) -> need Delete "move this" from >> need Write "move files here" to
      s.mv moves
  , copyLink    = \from to -> need Read "copy this" from >> need Write "write here" to >> s.copyLink from to
  }
  where
    see p = unless (visible a p) (denied "see this")
    need right what p = unless (allows a right p) (denied what)
