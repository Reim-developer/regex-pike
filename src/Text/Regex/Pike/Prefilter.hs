-- | Literal prefilter candidate scanning over the stream.
--
-- When a pattern has exact literal prefixes or a small
-- first-code-point set, candidate start positions are
-- located by scanning for code points in the set and
-- verifying original boundaries and prefixes. When the
-- pattern has a required literal at a bounded distance
-- from the match start, candidates are derived from
-- literal occurrences instead. The prefilter is sound by
-- construction: every match begins at an original boundary
-- whose first stream code point is in the set and matches
-- a prefix when prefixes are given, and contains the
-- required literal within the stated distance bounds, so
-- no match start is skipped.
module Text.Regex.Pike.Prefilter
  ( FirstSet
  , mkFirstSet
  , firstSetMember
  , firstSetNull
  , LiteralInfo (..)
  , isCandidateAt
  , findCandidate
  , findCandidateCounted
  ) where

import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import qualified Data.IntSet as IntSet
import qualified Data.Vector.Unboxed as VU
import Data.Word (Word32, Word64)

import Text.Regex.Pike.Stream
  ( Stream
  , isOrigBoundary
  , stCps
  , stLen
  , streamCpAt
  )

-- | A set of stream code points with an ASCII bitmap fast
-- path: membership for code points below 128 is two bit
-- tests; larger code points fall back to a Patricia trie.
data FirstSet = FirstSet
  { fsAsciiLo :: !Word64
  , fsAsciiHi :: !Word64
  , fsRest :: !IntSet.IntSet
  }
  deriving (Eq, Show)

-- | Build a 'FirstSet' from code points.
mkFirstSet :: [Word32] -> FirstSet
mkFirstSet cps =
  FirstSet
    { fsAsciiLo =
        foldr
          (\c acc -> if c < 64 then acc .|. bit c else acc)
          0
          cps
    , fsAsciiHi =
        foldr
          (\c acc -> if c >= 64 && c < 128 then acc .|. bit (c - 64) else acc)
          0
          cps
    , fsRest =
        IntSet.fromList
          [fromIntegral c | c <- cps, c >= 128]
    }
  where
    bit c = (1 :: Word64) `shiftL` fromIntegral c

-- | Membership test.
firstSetMember :: FirstSet -> Word32 -> Bool
firstSetMember fs cp
  | cp < 64 = (fsAsciiLo fs `shiftR` fromIntegral cp) .&. 1 == 1
  | cp < 128 = (fsAsciiHi fs `shiftR` fromIntegral (cp - 64)) .&. 1 == 1
  | otherwise = IntSet.member (fromIntegral cp) (fsRest fs)
{-# INLINE firstSetMember #-}

-- | Whether the set is empty.
firstSetNull :: FirstSet -> Bool
firstSetNull fs =
  fsAsciiLo fs == 0 && fsAsciiHi fs == 0 && IntSet.null (fsRest fs)
{-# INLINE firstSetNull #-}

-- | A literal (or literal alternation) that occurs in
-- every match, with bounds on the stream distance from
-- the match start to the literal start.
data LiteralInfo = LiteralInfo
  { -- | The literals, as stream code-point sequences.
    liLiterals :: ![[Word32]]
  , -- | Minimum distance from match start to literal start.
    liMinDist :: !Int
  , -- | Maximum distance from match start to literal start.
    liMaxDist :: !Int
  }
  deriving (Eq, Show)

-- | Whether a stream position is a candidate start: an
-- original boundary whose first stream code point is in
-- the set and matches an exact prefix when prefixes are
-- given.
isCandidateAt ::
  Stream -> FirstSet -> [[Word32]] -> Int -> Bool
isCandidateAt st firstSet prefixes pos =
  pos < stLen st
    && isOrigBoundary st pos
    && firstOk
    && prefixOk
  where
    -- An empty first set means no first-code-point
    -- restriction (candidates come from literal
    -- occurrences alone).
    firstOk =
      firstSetNull firstSet
        || case streamCpAt st pos of
          Just cp -> firstSetMember firstSet cp
          Nothing -> False
    prefixOk =
      null prefixes
        || any (\p -> prefixMatches p pos) prefixes
    prefixMatches [] _ = True
    prefixMatches (c : cs) p =
      streamCpAt st p == Just c && prefixMatches cs (p + 1)

-- | Find the next candidate start at or after a position,
-- before the limit. Arguments: stream, first-code-point
-- set, exact prefixes (possibly empty), required-literal
-- information, an extra boundary predicate (grapheme mode
-- restricts starts to grapheme boundaries), start, limit.
--
-- Without literal information the scan finds the next
-- position whose code point is in the set (an unboxed
-- vector search) and verifies it. With literal
-- information the scan finds literal occurrences and
-- verifies the candidate window each occurrence implies.
findCandidate ::
  Stream ->
  FirstSet ->
  [[Word32]] ->
  Maybe LiteralInfo ->
  (Int -> Bool) ->
  Int ->
  Int ->
  Maybe Int
findCandidate st firstSet prefixes mLit extraOk start limit =
  fst (findCandidateCounted st firstSet prefixes mLit extraOk start limit)

-- | 'findCandidate' with the number of stream code
-- points examined: positions inspected by the set scans,
-- code points compared while verifying literals and
-- prefixes, and candidate positions checked in occurrence
-- windows.
findCandidateCounted ::
  Stream ->
  FirstSet ->
  [[Word32]] ->
  Maybe LiteralInfo ->
  (Int -> Bool) ->
  Int ->
  Int ->
  (Maybe Int, Int)
findCandidateCounted st firstSet prefixes mLit extraOk start limit =
  case mLit of
    Just lit -> goLit lit (start + liMinDist lit) 0
    Nothing -> goPlain start 0
  where
    cps = stCps st
    candidate pos =
      isCandidateAt st firstSet prefixes pos && extraOk pos
    goPlain pos examined
      | pos >= limit = (Nothing, examined)
      | otherwise =
          case VU.findIndex
            (firstSetMember firstSet)
            (VU.slice pos (limit - pos) cps) of
            Nothing -> (Nothing, examined + (limit - pos))
            Just off ->
              let pos' = pos + off
                  examined' = examined + off + 1
               in if candidate pos'
                    then (Just pos', examined')
                    else goPlain (pos' + 1) examined'
    -- Occurrence scan: literal occurrences at or after
    -- @occFrom@ imply candidate starts in
    -- @[occ - liMaxDist, occ - liMinDist]@.
    goLit lit occFrom examined =
      case nextOccurrence lit occFrom of
        (Nothing, occExamined) -> (Nothing, examined + occExamined)
        (Just occ, occExamined) ->
          let lo = max start (occ - liMaxDist lit)
              hi = min (limit - 1) (occ - liMinDist lit)
           in case scanWindow lo hi of
                (Just c, winExamined) ->
                  (Just c, examined + occExamined + winExamined)
                (Nothing, winExamined) ->
                  goLit lit (occ + 1) (examined + occExamined + winExamined)
    scanWindow lo hi
      | lo > hi = (Nothing, 0)
      | candidate lo = (Just lo, 1)
      | otherwise =
          let (res, rest) = scanWindow (lo + 1) hi
           in (res, rest + 1)
    -- One scan for the next position whose code point
    -- starts any required literal, then verify the
    -- literals there. Searching each literal separately
    -- rescans the remaining text for every absent
    -- literal on every search, which is quadratic on
    -- corpora containing only some of the literals.
    nextOccurrence lit from
      | any null (liLiterals lit) = (Just from, 0)
      | otherwise = go from 0
      where
        heads = mkFirstSet [h | (h : _) <- liLiterals lit]
        go p examined
          | p >= limit = (Nothing, examined)
          | otherwise =
              case VU.findIndex
                (firstSetMember heads)
                (VU.slice p (limit - p) cps) of
                Nothing -> (Nothing, examined + (limit - p))
                Just off ->
                  let occ = p + off
                      (matched, litExamined) = anyLiteralAt (liLiterals lit) occ
                      examined' = examined + off + 1 + litExamined
                   in if matched
                        then (Just occ, examined')
                        else go (occ + 1) examined'
    anyLiteralAt [] _ = (False, 0)
    anyLiteralAt (l : ls) p =
      let (matched, examined) = literalAt l p
       in if matched
            then (True, examined)
            else
              let (matched', examined') = anyLiteralAt ls p
               in (matched', examined + examined')
    literalAt [] _ = (True, 0)
    literalAt (c : cs) p
      | p >= stLen st = (False, 0)
      | VU.unsafeIndex cps p == c =
          let (matched, examined) = literalAt cs (p + 1)
           in (matched, examined + 1)
      | otherwise = (False, 1)
