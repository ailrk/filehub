{-# LANGUAGE LambdaCase #-}
-- |
-- Maintainer  :  jimmy@ailrk.com
-- Copyright   :  (c) 2025-present Jinyang yao
--
-- Merging workspace docs on the server.
--
-- The workspace doc is the CRDT the desktop syncs (js/workspace/doc.ts). The
-- server keeps one per user and merges every push into it, so its copy only
-- ever grows: a push that lacks another device's recent change can't replace
-- that change any more.
--
-- This must pick exactly the same winner as the TypeScript `mergeDocs` for
-- every pair of registers. Otherwise a tab and the server could each keep
-- their own winner and push back and forth forever. test_unit checks it
-- against fixtures generated from the TypeScript code
-- (js/test/fixtures/workspace-merge.json).
--
-- The server doesn't need to know the doc's tables. A doc is an object with
-- @"version": 2@ whose other fields are tables; a table maps ids to entries;
-- an entry maps fields to registers @{ value, stamp }@. Everything merges key
-- by key, and two registers merge by keeping the larger stamp.
module NoodleOS.Server.WorkspaceDoc
  ( mergeStored
  , mergeDocs
  , isDoc
  , compareJson
  ) where

import NoodleOS.Prelude
import Data.Aeson (Value (..))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Scientific (Scientific)
import Data.Text.Encoding qualified as Text
import Data.Vector qualified as Vector


-- | Merge a push into what the server has.
--
-- Only docs can be merged. Anything else (nothing stored yet, or a v1 doc
-- from a tab still running the old code) follows the old rule: a doc is kept
-- over a non-doc, otherwise the push replaces what was stored.
mergeStored :: Maybe Value -> Value -> Value
mergeStored Nothing incoming = incoming
mergeStored (Just stored) incoming
  | isDoc stored && isDoc incoming = mergeDocs stored incoming
  | isDoc stored                   = stored
  | otherwise                      = incoming


-- | A version 2 doc: @"version": 2@, every other field an object (a table).
isDoc :: Value -> Bool
isDoc (Object o) =
  KeyMap.lookup "version" o == Just (Number 2)
    && all isObject (KeyMap.elems (KeyMap.delete "version" o))
  where
    isObject (Object _) = True
    isObject _          = False
isDoc _ = False


-- | Merge two docs (see 'isDoc'): tables key by key.
mergeDocs :: Value -> Value -> Value
mergeDocs (Object a) (Object b) =
  Object
    . KeyMap.insert "version" (Number 2)
    $ KeyMap.unionWith (byKey mergeEntry) (KeyMap.delete "version" a) (KeyMap.delete "version" b)
  where
    mergeEntry = byKey mergeRegisters
mergeDocs a b = pickLarger a b


-- | Merge two objects key by key; keys on one side only are kept. Tables and
-- entries are always objects; anything else is merged like a malformed register.
byKey :: (Value -> Value -> Value) -> Value -> Value -> Value
byKey f (Object a) (Object b) = Object (KeyMap.unionWith f a b)
byKey _ a b                   = pickLarger a b


-- | Keep the register with the larger stamp; equal stamps (a broken clock)
-- fall back to comparing the values. Malformed registers are compared whole,
-- so even bad data merges deterministically.
mergeRegisters :: Value -> Value -> Value
mergeRegisters a b =
  case (stampOf a, stampOf b) of
    (Just sa, Just sb) ->
      case compareStamps sa sb of
        GT -> a
        LT -> b
        EQ -> if compareJson (valueOf a) (valueOf b) /= LT then a else b
    _ -> pickLarger a b
  where
    valueOf (Object o) = fromMaybe Null (KeyMap.lookup "value" o)
    valueOf _          = Null


pickLarger :: Value -> Value -> Value
pickLarger a b = if compareJson a b /= LT then a else b


-- | A stamp: wall time, counter, replica id.
data Stamp = Stamp Scientific Scientific Text


stampOf :: Value -> Maybe Stamp
stampOf (Object o) = do
  Object s       <- KeyMap.lookup "stamp" o
  Number wall    <- KeyMap.lookup "wall" s
  Number counter <- KeyMap.lookup "counter" s
  String replica <- KeyMap.lookup "replica" s
  pure (Stamp wall counter replica)
stampOf _ = Nothing


-- | By wall time, then counter, then replica id.
compareStamps :: Stamp -> Stamp -> Ordering
compareStamps (Stamp w1 c1 r1) (Stamp w2 c2 r2) =
  compare w1 w2 <> compare c1 c2 <> compareUtf16 r1 r2


-- | The total order on JSON values used to break ties, identical to
-- @compareJson@ in js/workspace/doc.ts:
--
--   * null < false < true < numbers < strings < arrays < objects
--   * numbers by value; strings by UTF-16 code units (JavaScript's @<@)
--   * arrays element by element, then by length
--   * objects by their sorted keys, then by the values in key order
compareJson :: Value -> Value -> Ordering
compareJson a b = case (a, b) of
  (Number x, Number y) -> compare x y
  (String x, String y) -> compareUtf16 x y
  (Array x,  Array y)  -> compareLists compareJson (Vector.toList x) (Vector.toList y)
  (Object x, Object y) ->
    let keysOf = sortBy compareUtf16 . map Key.toText . KeyMap.keys
        kx = keysOf x
        ky = keysOf y
        valuesOf o = [ fromMaybe Null (KeyMap.lookup (Key.fromText k) o) | k <- kx ]
     in compareLists compareUtf16 kx ky <> compareLists compareJson (valuesOf x) (valuesOf y)
  _ -> compare (rank a) (rank b)
  where
    rank :: Value -> Int
    rank = \case
      Null       -> 0
      Bool False -> 1
      Bool True  -> 2
      Number _   -> 3
      String _   -> 4
      Array _    -> 5
      Object _   -> 6


-- | Element by element, then the shorter list first.
compareLists :: (x -> x -> Ordering) -> [x] -> [x] -> Ordering
compareLists f (x:xs) (y:ys) = f x y <> compareLists f xs ys
compareLists _ []     []     = EQ
compareLists _ []     _      = LT
compareLists _ _      []     = GT


-- | JavaScript's string order: by UTF-16 code units, not by code points
-- (they differ for characters outside the BMP, e.g. emoji vs U+FFFF).
-- Comparing big-endian UTF-16 bytes compares the code units in order.
compareUtf16 :: Text -> Text -> Ordering
compareUtf16 x y = compare (Text.encodeUtf16BE x) (Text.encodeUtf16BE y)
