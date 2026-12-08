-- | Code-point range-set algebra.
--
-- A 'Ranges' value is a sorted list of disjoint, non-adjacent,
-- inclusive code-point ranges over the Unicode scalar values.
-- The constructor is not exported: values are built through
-- 'mkRanges' and the operations here, each of which
-- preserves the invariant, so membership tests and set
-- operations can assume it.
--
-- Laws (property-tested in the test suite):
--
-- * Union is associative, commutative, and idempotent,
--   with 'emptyRanges' as identity: 'Ranges' is a
--   commutative idempotent monoid under 'unionRanges',
--   and the 'Semigroup' and 'Monoid' instances are that
--   structure.
-- * 'complementRanges' is an involution on range sets
--   that do not contain surrogates:
--   @complementRanges (complementRanges r) = r@.
-- * Intersection distributes over union, and
--   @diffRanges a b = intersectRanges a (complementRanges b)@
--   by definition.
-- * 'mkRanges' is idempotent on its output:
--   @mkRanges (rangesPairs r) = r@.
module Text.Regex.Pike.Unicode.Ranges
  ( Ranges
  , mkRanges
  , emptyRanges
  , nullRanges
  , rangesPairs
  , unionRanges
  , intersectRanges
  , diffRanges
  , symDiffRanges
  , complementRanges
  , memberRanges
  , rangesToList
  , maxCp
  ) where

import Data.List (sort)
import Data.Word (Word32)

-- | Sorted, disjoint, merged code-point ranges.
newtype Ranges = Ranges [(Word32, Word32)]
  deriving (Eq, Ord, Show)

instance Semigroup Ranges where
  (<>) = unionRanges

instance Monoid Ranges where
  mempty = emptyRanges

-- | The largest Unicode code point.
maxCp :: Word32
maxCp = 0x10FFFF

-- | Build a range set from arbitrary inclusive ranges:
-- sorts and merges overlapping or adjacent ranges.
mkRanges :: [(Word32, Word32)] -> Ranges
mkRanges rs = Ranges (go (sort rs))
  where
    go [] = []
    go ((lo, hi) : rest) = extend lo hi rest
    extend lo hi ((lo2, hi2) : rest)
      | lo2 <= hi + 1 = extend lo (max hi hi2) rest
      | otherwise = (lo, hi) : extend lo2 hi2 rest
    extend lo hi [] = [(lo, hi)]

-- | The empty range set.
emptyRanges :: Ranges
emptyRanges = Ranges []

-- | Whether a range set is empty.
nullRanges :: Ranges -> Bool
nullRanges (Ranges rs) = null rs

-- | The ranges of a set, in ascending order.
rangesPairs :: Ranges -> [(Word32, Word32)]
rangesPairs (Ranges rs) = rs

-- | Union of two range sets.
unionRanges :: Ranges -> Ranges -> Ranges
unionRanges (Ranges a) (Ranges b) = mkRanges (a ++ b)

-- | Intersection of two range sets.
intersectRanges :: Ranges -> Ranges -> Ranges
intersectRanges (Ranges a) (Ranges b) = Ranges (go a b)
  where
    go [] _ = []
    go _ [] = []
    go ((alo, ahi) : as) ((blo, bhi) : bs)
      | ahi < blo = go as ((blo, bhi) : bs)
      | bhi < alo = go ((alo, ahi) : as) bs
      | otherwise =
          (max alo blo, min ahi bhi)
            : if ahi < bhi
                then go as ((blo, bhi) : bs)
                else go ((alo, ahi) : as) bs

-- | Difference of two range sets: members of the first that are
-- not members of the second.
diffRanges :: Ranges -> Ranges -> Ranges
diffRanges a b = intersectRanges a (complementRanges b)

-- | Symmetric difference of two range sets.
symDiffRanges :: Ranges -> Ranges -> Ranges
symDiffRanges a b = unionRanges (diffRanges a b) (diffRanges b a)

-- | Complement over the Unicode scalar values.
complementRanges :: Ranges -> Ranges
complementRanges (Ranges rs) = Ranges (excludeSurrogates (go 0 rs))
  where
    go nxt [] =
      [ (nxt, maxCp) | nxt <= maxCp ]
    go nxt ((lo, hi) : rest)
      | lo > nxt = (nxt, lo - 1) : go (hi + 1) rest
      | otherwise = go (max nxt (hi + 1)) rest
    excludeSurrogates =
      concatMap
        ( \(lo, hi) ->
            if hi < 0xD800 || lo > 0xDFFF
              then [(lo, hi)]
              else
                [(lo, 0xD7FF) | lo < 0xD800]
                  ++ [(0xE000, hi) | hi > 0xDFFF]
        )

-- | Membership test. Linear in the number of ranges; used at
-- compile time, not in the matching loop.
memberRanges :: Ranges -> Word32 -> Bool
memberRanges (Ranges rs) cp = any (\(lo, hi) -> cp >= lo && cp <= hi) rs

-- | Enumerate every code point in a range set. Callers must
-- bound the set size first; a complement set has over a million
-- members.
rangesToList :: Ranges -> [Word32]
rangesToList (Ranges rs) = concatMap (\(lo, hi) -> [lo .. hi]) rs
