-- | Canonical decomposition, normalization forms, and the
-- caseless pipeline.
--
-- The matching pipeline transforms each input code point
-- independently: decompose, optionally fold, decompose again.
-- It deliberately does not reorder combining marks; mark order
-- is handled by the segment automata in the compiler, which
-- match a pattern segment's marks against a text segment's
-- marks in any order. The 'normalizeNFD' family below performs
-- full UAX #15 normalization (with reordering) and serves the
-- string-valued properties and the test reference.
module Text.Regex.Pike.Unicode.Normalization
  ( cccOf
  , decomposeCp
  , decomposeCompatCp
  , normalizeNFD
  , normalizeNFC
  , normalizeNFKD
  , normalizeNFKC
  , Segment (..)
  , segmentsOf
  , Pipeline (..)
  , pipelineCp
  , pipelineCps
  , pipelineNonidentity
  , decomposeNonidentity
  , feedSeqOf
  , feedGroupList
  , feedNonidentityRanges
  ) where

import Data.List (sortBy)
import Data.Ord (comparing)
import qualified Data.Map.Strict as Map
import qualified Data.Vector.Unboxed as VU
import Data.Word (Word32)

import Text.Regex.Pike.Unicode.Folding (fullFold)
import Text.Regex.Pike.Unicode.Ranges (Ranges, mkRanges)
import Text.Regex.Pike.Unicode.Tables.Decomposition
  ( cccList
  , compatDecompList
  , compositionList
  , decompList
  )
import Text.Regex.Pike.Unicode.Tables.Folding (fullFoldList)

-- The CCC table as parallel unboxed vectors (code
-- points ascending, as generated), binary-searched by
-- 'cccOf': the lookup runs per input code point in
-- canonical mode and per code point in CCC class
-- resolution, where a tree lookup's pointer chasing
-- dominated.
cccCps :: VU.Vector Word32
cccCps = VU.fromList (map fst cccList)

cccVals :: VU.Vector Word32
cccVals = VU.fromList (map snd cccList)

-- | Canonical combining class of a code point (0 for starters).
cccOf :: Word32 -> Word32
cccOf cp
  | cp < 0x300 = 0
  | otherwise = search 0 (VU.length cccCps)
  where
    search lo hi
      | lo >= hi = 0
      | otherwise =
          let mid = (lo + hi) `div` 2
              m = VU.unsafeIndex cccCps mid
           in case compare cp m of
                EQ -> VU.unsafeIndex cccVals mid
                LT -> search lo mid
                GT -> search (mid + 1) hi

decompTable :: Map.Map Word32 [Word32]
decompTable = Map.fromList decompList

compatTable :: Map.Map Word32 [Word32]
compatTable = Map.fromList (decompList ++ compatDecompList)

-- Hangul decomposition constants (UAX #15).
sBase, lBase, vBase, tBase, lCount, vCount, tCount, nCount :: Word32
sBase = 0xAC00
lBase = 0x1100
vBase = 0x1161
tBase = 0x11A7
lCount = 19
vCount = 21
tCount = 28
nCount = vCount * tCount

hangulDecompose :: Word32 -> Maybe [Word32]
hangulDecompose cp
  | cp >= sBase && cp < sBase + lCount * nCount =
      let sIndex = cp - sBase
          l = lBase + sIndex `div` nCount
          v = vBase + (sIndex `mod` nCount) `div` tCount
          t = tBase + sIndex `mod` tCount
       in Just (if t == tBase then [l, v] else [l, v, t])
  | otherwise = Nothing

-- | Full canonical decomposition of one code point (recursive,
-- including the algorithmic Hangul decomposition). The result
-- has length 1 to 4 and is not reordered.
decomposeCp :: Word32 -> [Word32]
decomposeCp cp
  | cp < 0xC0 = [cp]
  | otherwise = case hangulDecompose cp of
      Just parts -> parts
      Nothing -> case Map.lookup cp decompTable of
        Just parts -> concatMap decomposeCp parts
        Nothing -> [cp]

-- | Full compatibility decomposition of one code point.
decomposeCompatCp :: Word32 -> [Word32]
decomposeCompatCp cp = case hangulDecompose cp of
  Just parts -> parts
  Nothing -> case Map.lookup cp compatTable of
    Just parts -> concatMap decomposeCompatCp parts
    Nothing -> [cp]

-- | Canonical reordering: stable sort of each maximal run of
-- non-starters by combining class.
reorder :: [Word32] -> [Word32]
reorder [] = []
reorder (c : cs)
  | cccOf c == 0 = c : reorder cs
  | otherwise =
      let (marks, rest) = span (\x -> cccOf x /= 0) (c : cs)
       in sortBy (comparing cccOf) marks ++ reorder rest

-- | NFD normalization of a code-point sequence.
--
-- Laws: NFD is idempotent, and two sequences are
-- canonically equivalent iff their NFD forms are equal
-- (UAX #15). Verified against NormalizationTest.
normalizeNFD :: [Word32] -> [Word32]
normalizeNFD = reorder . concatMap decomposeCp

-- | NFKD normalization of a code-point sequence.
normalizeNFKD :: [Word32] -> [Word32]
normalizeNFKD = reorder . concatMap decomposeCompatCp

compositionTable :: Map.Map (Word32, Word32) Word32
compositionTable =
  Map.fromList [((a, b), c) | (a, b, c) <- compositionList]

hangulCompose :: Word32 -> Word32 -> Maybe Word32
hangulCompose a b
  | a >= lBase && a < lBase + lCount && b >= vBase && b < vBase + vCount =
      Just (sBase + ((a - lBase) * vCount + (b - vBase)) * tCount)
  | a >= sBase
      && a < sBase + lCount * nCount
      && (a - sBase) `mod` tCount == 0
      && b > tBase
      && b < tBase + tCount =
      Just (a + (b - tBase))
  | otherwise = Nothing

composePair :: Word32 -> Word32 -> Maybe Word32
composePair a b = case hangulCompose a b of
  Just c -> Just c
  Nothing -> Map.lookup (a, b) compositionTable

-- Canonical composition over an NFD sequence. A mark composes
-- with the last starter when it is not blocked: no intervening
-- mark has combining class greater than or equal to its own.
-- The input is reordered, so the last emitted mark carries the
-- largest intervening class and one comparison decides.
compose :: [Word32] -> [Word32]
compose [] = []
compose (c : cs)
  | cccOf c == 0 = go c [] 0 cs
  | otherwise = c : compose cs
  where
    go starter marksRev _ [] = starter : reverse marksRev
    go starter marksRev lastCcc (x : xs)
      | cccOf x == 0 =
          -- Hangul composition pairs two starters (L+V,
          -- LV+T) and applies only when they are adjacent.
          case composePair starter x of
            Just composite
              | null marksRev -> go composite [] 0 xs
            _ -> starter : reverse marksRev ++ go x [] 0 xs
      | lastCcc < cccOf x
      , Just composite <- composePair starter x =
          go composite marksRev lastCcc xs
      | otherwise = go starter (x : marksRev) (cccOf x) xs

-- | NFC normalization of a code-point sequence.
--
-- Laws: NFC is idempotent and canonically equivalent to
-- its input; @normalizeNFD (normalizeNFC s) ==
-- normalizeNFD s@. Verified against NormalizationTest.
normalizeNFC :: [Word32] -> [Word32]
normalizeNFC = compose . normalizeNFD

-- | NFKC normalization of a code-point sequence.
normalizeNFKC :: [Word32] -> [Word32]
normalizeNFKC = compose . normalizeNFKD

-- | One normalization segment: an optional starter code point
-- followed by combining marks. Marks are kept in canonical
-- order (by combining class, then code point) so that segment
-- equality is multiset equality of marks.
data Segment = Segment
  { segmentStarter :: !(Maybe Word32)
  , segmentMarks :: ![Word32]
  }
  deriving (Eq, Ord, Show)

-- | Split a decomposed code-point sequence into segments. The
-- input must already be decomposed (each code point's
-- decomposition concatenated); marks within a segment are
-- sorted into canonical order.
segmentsOf :: [Word32] -> [Segment]
segmentsOf [] = []
segmentsOf (c : cs)
  | cccOf c == 0 =
      let (marks, rest) = span (\x -> cccOf x /= 0) cs
       in Segment (Just c) (sortMarks marks) : segmentsOf rest
  | otherwise =
      let (marks, rest) = span (\x -> cccOf x /= 0) (c : cs)
       in Segment Nothing (sortMarks marks) : segmentsOf rest
  where
    sortMarks = sortBy (comparing (\x -> (cccOf x, x)))

-- | Per-code-point transformation pipelines used by matching.
data Pipeline
  = -- | Identity: Level 1 matching on original code points.
    PipeIdentity
  | -- | Canonical decomposition only.
    PipeCanonical
  | -- | Full case folding only.
    PipeFold
  | -- | UAX #21 caseless: decompose, fold, decompose.
    PipeCaseless
  deriving (Eq, Show)

-- | Apply a pipeline to one code point. Output length is at
-- most 4 (PipeCaseless bound in Unicode 16.0.0; asserted by
-- the test suite over every code point).
pipelineCp :: Pipeline -> Word32 -> [Word32]
pipelineCp PipeIdentity cp = [cp]
pipelineCp PipeCanonical cp = decomposeCp cp
pipelineCp PipeFold cp = fullFold cp
pipelineCp PipeCaseless cp =
  concatMap decomposeCp (concatMap fullFold (decomposeCp cp))

-- | Apply a pipeline to a code-point sequence.
pipelineCps :: Pipeline -> [Word32] -> [Word32]
pipelineCps pipe = concatMap (pipelineCp pipe)

-- Code points whose decomposition is not the identity: the
-- keys of the decomposition table plus Hangul syllables.
decomposeCandidates :: [Word32]
decomposeCandidates =
  map fst decompList ++ [sBase .. sBase + lCount * nCount - 1]

-- Code points whose full fold is not the identity.
foldCandidates :: [Word32]
foldCandidates = map fst fullFoldList

-- | Code points whose pipeline output differs from the code
-- point itself. Every other code point maps to itself under
-- the pipeline, which lets the compiler classify class
-- members without enumerating whole range sets.
pipelineNonidentity :: Pipeline -> [Word32]
pipelineNonidentity PipeIdentity = []
pipelineNonidentity PipeCanonical = decomposeNonidentity
pipelineNonidentity PipeFold = foldNonidentity
pipelineNonidentity PipeCaseless = caselessNonidentity

-- The non-identity sets are shared top-level values:
-- recomputing them per class compilation dominated
-- canonical-mode compile time.
foldNonidentity :: [Word32]
foldNonidentity =
  [cp | cp <- foldCandidates, pipelineCp PipeFold cp /= [cp]]

caselessNonidentity :: [Word32]
caselessNonidentity =
  [ cp
  | cp <- decomposeCandidates ++ foldCandidates
  , pipelineCp PipeCaseless cp /= [cp]
  ]

-- | Code points with a non-trivial canonical decomposition.
decomposeNonidentity :: [Word32]
decomposeNonidentity =
  [cp | cp <- decomposeCandidates, pipelineCp PipeCanonical cp /= [cp]]

-- | The sequence a stream code point feeds into a full-fold
-- segment automaton: its caseless pipeline output on the
-- canonical stream, its full fold on the identity stream.
-- The output has length 1 to 4.
feedSeqOf :: Bool -> Word32 -> [Word32]
feedSeqOf canonical cp =
  pipelineCp (if canonical then PipeCaseless else PipeFold) cp

-- | Non-identity feed sequences grouped by sequence: each
-- entry pairs a feed sequence with the ranges of stream code
-- points producing it. Code points absent from every group
-- feed themselves.
feedGroupList :: Bool -> [([Word32], Ranges)]
feedGroupList True = feedGroupsCanonical
feedGroupList False = feedGroupsIdentity

feedGroupsCanonical :: [([Word32], Ranges)]
feedGroupsCanonical = groupFeeds True

feedGroupsIdentity :: [([Word32], Ranges)]
feedGroupsIdentity = groupFeeds False

groupFeeds :: Bool -> [([Word32], Ranges)]
groupFeeds canonical =
  [ (seq', mkRanges [(cp, cp) | cp <- cps])
  | (seq', cps) <- Map.toList grouped
  ]
  where
    grouped =
      Map.fromListWith
        (++)
        [ (feedSeqOf canonical cp, [cp])
        | cp <- pipelineNonidentity pipe
        ]
    pipe = if canonical then PipeCaseless else PipeFold

-- | Ranges of stream code points whose feed sequence is not
-- the code point itself.
feedNonidentityRanges :: Bool -> Ranges
feedNonidentityRanges canonical =
  mconcat (map snd (feedGroupList canonical))
