-- | Literal prefilter candidate scanning.
--
-- When a pattern has exact literal prefixes or a small first-byte
-- set, candidate start positions are located by byte scanning
-- (single-byte search delegates to the C @memchr@ behind
-- 'Data.ByteString.elemIndex') and verified with anchored VM runs.
-- The prefilter is sound by construction: every match begins with
-- one of the prefixes, respectively with a byte in the set, so no
-- match start is skipped.
module Text.Regex.Pike.Prefilter
  ( findCandidate
  , isCandidateAt
  ) where

import qualified Data.ByteString as BS
import Data.Word (Word8)

import Text.Regex.Pike.Utf8 (isBoundary)

-- | Whether a position is a candidate start: its first byte is
-- in the set and an exact prefix matches there (when prefixes
-- are given).
isCandidateAt ::
  [Word8] -> [BS.ByteString] -> BS.ByteString -> Int -> Bool
isCandidateAt firstBytes prefixes input pos =
  pos < BS.length input
    && BS.index input pos `elem` firstBytes
    && ( null prefixes
           || any (\p -> p `BS.isPrefixOf` BS.drop pos input) prefixes
       )

-- | Find the next candidate start at or after the given offset.
-- Arguments: first-byte set, exact prefixes (possibly empty),
-- input, start offset.
findCandidate ::
  [Word8] -> [BS.ByteString] -> BS.ByteString -> Int -> Maybe Int
findCandidate firstBytes prefixes input start = go start
  where
    go pos =
      case nextBytePos pos of
        Nothing -> Nothing
        Just i
          | isBoundary input i && prefixOk i -> Just i
          | otherwise -> go (i + 1)
    prefixOk i =
      null prefixes
        || any (\p -> p `BS.isPrefixOf` BS.drop i input) prefixes
    nextBytePos pos
      | length firstBytes <= 4 =
          foldl
            ( \best b ->
                case BS.elemIndex b (BS.drop pos input) of
                  Nothing -> best
                  Just off ->
                    let i = pos + off
                     in Just (maybe i (min i) best)
            )
            Nothing
            firstBytes
      | otherwise = scan pos
      where
        scan i
          | i >= BS.length input = Nothing
          | BS.index input i `elem` firstBytes = Just i
          | otherwise = scan (i + 1)
