-- | Reading and setting the fields of Amazonka's requests and answers (its
-- lenses), without a lens library.
module NoodleOS.S3.Optics
  ( view
  , set
  ) where

import Data.Functor.Const (Const(..))
import Data.Functor.Identity (Identity(..))


view :: ((a -> Const a a) -> s -> Const a s) -> s -> a
view l = getConst . l Const

set :: ((a -> Identity b) -> s -> Identity t) -> b -> s -> t
set l b = runIdentity . l (const (Identity b))
