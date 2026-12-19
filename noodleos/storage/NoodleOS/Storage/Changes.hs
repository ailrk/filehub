-- | How a target tells what changed in it behind noodleOS's back.
--
-- noodleOS isn't the only one writing to a bucket or a drive, so what it
-- knows of a target (the index of names, a folder someone has open) goes
-- stale. Each backend says here how it can learn of changes; one driver
-- (NoodleOS.Storage.Follow) turns any of these into the same thing: the
-- folders whose listing is to be read again.
--
-- The unit is the folder: a file that changed makes its folder `Dirty`.
module NoodleOS.Storage.Changes
  ( ChangeSource(..)
  , Change(..)
  , Cursor
  , Validator
  ) where

import NoodleOS.Prelude
import Data.ClientPath (AbsPath)


data ChangeSource m
  -- | Nothing to ask (SFTP, a plain WebDAV server): it's walked now and then.
  = NoSignal
  -- | A folder's validator: something that's different whenever anything in
  -- the folder or under it is (the ETag of a folder on a Nextcloud). It's
  -- still walked, but a folder whose validator hasn't moved is passed over
  -- whole, so a walk of a target where nothing changed is one request.
  -- Nothing: this folder can't say; it's listed.
  | Probe (AbsPath -> m (Maybe Validator))
  -- | What changed since a cursor, and the cursor for next time (a drive's
  -- change feed). Asked with Nothing: the cursor for now, and no changes.
  -- A feed that can't go on from the cursor it's given (too old) says
  -- everything changed: `Below` the target's root.
  --
  -- It's asked every minute or so; and at once when the second action
  -- returns, which a source that knows there's something to ask about uses
  -- to say so (one that doesn't never returns).
  | Since (Maybe Cursor -> m (Cursor, [Change])) (m ())
  -- | Told as it happens (a watched folder, a queue of a bucket's events):
  -- runs for as long as the target is followed, calling back with each change.
  | Pushed ((Change -> m ()) -> m ())


-- | The source's own: where in its feed noodleOS has read to.
type Cursor = Text

-- | The source's own: only ever compared with the one it gave before.
type Validator = Text


-- | Before saying a folder changed, a source forgets whatever it had cached
-- about it: the listing that follows must be the folder as it is.
data Change
  = Dirty AbsPath   -- ^ what this folder holds is no longer what it was
  | Below AbsPath   -- ^ nor anything under it (a folder that appeared whole, a feed that lost its place)
  deriving (Show, Eq, Ord)
