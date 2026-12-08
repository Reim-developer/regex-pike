-- | Literal prefilter candidate scanning over the stream.
--
-- When a pattern has exact literal prefixes or a small
-- first-code-point set, candidate start positions are
-- located by scanning original boundaries and verified
-- against the prefixes. The prefilter is sound by
-- construction: every match begins at an original boundary
-- with one of the prefixes, respectively with a code point
-- in the set, so no match start is skipped.
module Text.Regex.Pike.Prefilter
  ( findCandidate
  , isCandidateAt
  ) where

import qualified Data.IntSet as IntSet
import Data.Word (Word32)

import Text.Regex.Pike.Stream
  ( Stream
  , isOrigBoundary
  , nextOrigBoundary
  , stLen
  , streamCpAt
  )

-- | Whether a stream position is a candidate start: an
-- original boundary whose first stream code point is in the
-- set and matches an exact prefix when prefixes are given.
isCandidateAt ::
  Stream -> IntSet.IntSet -> [[Word32]] -> Int -> Bool
isCandidateAt st firstCps prefixes pos =
  pos < stLen st
    && isOrigBoundary st pos
    && firstOk
    && prefixOk
  where
    firstOk = case streamCpAt st pos of
      Just cp -> IntSet.member (fromIntegral cp) firstCps
      Nothing -> False
    prefixOk =
      null prefixes
        || any (\p -> prefixMatches p pos) prefixes
    prefixMatches [] _ = True
    prefixMatches (c : cs) p =
      streamCpAt st p == Just c && prefixMatches cs (p + 1)

-- | Find the next candidate start at or after a position,
-- before the limit. Arguments: stream, first-code-point
-- set, exact prefixes (possibly empty), start, limit.
findCandidate ::
  Stream -> IntSet.IntSet -> [[Word32]] -> Int -> Int -> Maybe Int
findCandidate st firstCps prefixes start limit = go start
  where
    go pos
      | pos >= limit = Nothing
      | isCandidateAt st firstCps prefixes pos = Just pos
      | isOrigBoundary st pos = go (nextOrigBoundary st pos)
      | otherwise = go (nextOrigBoundary st pos)
