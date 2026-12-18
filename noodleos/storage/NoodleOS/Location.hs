{-# LANGUAGE NamedFieldPuns #-}
-- | Where a file or folder is: a target, and a path in it. The one way to
-- say "this file" across noodleOS: what a search finds, what a notice is
-- about, what a page is showing.
--
-- A location can't point outside its target: it's only made by functions
-- that check the path is under the target's root. (Under it as written:
-- what a symlink on the way leads to is the storage's to check, when it
-- follows one.)
--
-- Inside the server it holds the path as the storage knows it. Outside (a
-- URL, a page, the state file) it's text, "<target's id>/<path from the
-- target's root>", which says nothing of where on the server the target is.
module NoodleOS.Location
  ( Location
  , inside
  , fromText
  , toText
  , targetOf
  , pathOf
  , clientPath
  , parent
  ) where

import NoodleOS.Prelude
import Data.Aeson (ToJSON(..))
import Data.ClientPath (AbsPath(..), ClientPath(..), RawClientPath(..), Root(..), fromRawClientPath, toClientPath, toRawClientPath, withinRoot)
import NoodleOS.Backend (targetRoot)
import NoodleOS.Target.Types (AnyTarget, TargetId, getTargetId)
import NoodleOS.Target.Types qualified as Target
import System.FilePath (takeDirectory)
import Web.HttpApiData (parseUrlPiece)


data Location = Location
  { target :: TargetId
  , root   :: Root
  , path   :: AbsPath
  }

instance Eq Location where
  a == b = (a.target, a.path) == (b.target, b.path)

instance Ord Location where
  compare a b = compare (a.target, a.path) (b.target, b.path)

instance Show Location where
  show = txt_unpack . toText

instance ToJSON Location where
  toJSON = toJSON . toText


-- | A path the storage gave, in this target: Nothing if it isn't under the target's root.
inside :: AnyTarget -> AbsPath -> Maybe Location
inside t path
  | withinRoot root path = Just Location { target = getTargetId t, root, path = plain path }
  | otherwise            = Nothing
  where
    root = targetRoot t
    -- No slash at its end (but the top of everything, "/").
    plain (AbsPath p) = AbsPath case reverse (dropWhile (== '/') (reverse p)) of
      "" | not (null p) -> "/"
      trimmed           -> trimmed


-- | A location from its text, among these targets: Nothing if the target
-- isn't one of them, or the path would leave it ("..").
fromText :: (TargetId -> Maybe AnyTarget) -> Text -> Maybe Location
fromText targetOfId text = do
  let (tid, rest) = txt_breakOn "/" text
  t <- either (const Nothing) targetOfId (parseUrlPiece tid)
  let Root (AbsPath prefix) = targetRoot t
  inside t (AbsPath (fromRawClientPath prefix (RawClientPath (txt_unpack (txt_drop 1 rest)))))


-- | "<target's id>/<path from the target's root>"; the target's top is "<id>/".
toText :: Location -> Text
toText l = Target.toText l.target <> "/" <> txt_pack relative
  where
    Root (AbsPath prefix) = l.root
    relative
      | atTop l   = ""
      | otherwise = (toRawClientPath prefix l.path.unAbsPath).unRawClientPath


-- | Is it the target's own top? (However the root was written: with a slash at its end or not.)
atTop :: Location -> Bool
atTop l = trim top == trim l.path.unAbsPath
  where
    Root (AbsPath top) = l.root
    trim = reverse . dropWhile (== '/') . reverse


targetOf :: Location -> TargetId
targetOf l = l.target


-- | The path as the target's storage knows it.
pathOf :: Location -> AbsPath
pathOf l = l.path


-- | The path as pages have it (from the root, percent-encoded): what the
-- routes that take a target and a path apart still want.
clientPath :: Location -> ClientPath
clientPath l
  | atTop l   = ClientPath "."
  | otherwise = toClientPath l.root l.path


-- | The folder it's in; the target's top has none.
parent :: Location -> Maybe Location
parent l
  | atTop l || up == l.path || not (withinRoot l.root up) = Nothing
  | otherwise                                  = Just l { path = up }
  where
    up = AbsPath (takeDirectory l.path.unAbsPath)
