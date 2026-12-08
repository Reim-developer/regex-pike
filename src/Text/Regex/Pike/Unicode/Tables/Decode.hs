-- | Decoders for packed numeric tables.
--
-- Generated table modules store large numeric lists as
-- space-separated decimal text instead of list literals:
-- a list literal of tens of thousands of elements compiles
-- to a constructor chain that dominates build time and
-- binary size, while a text literal is static data. The
-- decoders here reconstruct the lists once, at first use.
--
-- Every decoder is total: on malformed input (which the
-- generator never produces) incomplete trailing groups are
-- dropped rather than raising an error. For well-formed
-- input @decodeWords . encodeWords = id@, and likewise for
-- the grouped forms; the property tests in the test suite
-- pin these round trips.
module Text.Regex.Pike.Unicode.Tables.Decode
  ( decodeWords
  , decodeInts
  , decodePairs
  , decodeTriples
  , decodeIntTriples
  , decodeWordLists
  ) where

import Data.List (foldl')
import qualified Data.Text as T
import Data.Word (Word32)

-- | Decode space-separated unsigned decimal words.
decodeWords :: T.Text -> [Word32]
decodeWords = map parseWord . T.words

-- | Decode space-separated non-negative decimal integers.
decodeInts :: T.Text -> [Int]
decodeInts = map (fromIntegral . parseWord) . T.words

-- | Decode a flat word sequence as consecutive pairs.
decodePairs :: T.Text -> [(Word32, Word32)]
decodePairs = pairs . decodeWords
  where
    pairs (a : b : rest) = (a, b) : pairs rest
    pairs _ = []

-- | Decode a flat word sequence as consecutive triples.
decodeTriples :: T.Text -> [(Word32, Word32, Word32)]
decodeTriples = triples . decodeWords
  where
    triples (a : b : c : rest) = (a, b, c) : triples rest
    triples _ = []

-- | Decode triples of a word and two signed integers, as
-- used by the numeric-value table.
decodeIntTriples :: T.Text -> [(Word32, Integer, Integer)]
decodeIntTriples = triples . T.words
  where
    triples (a : b : c : rest) =
      (parseWord a, parseSigned b, parseSigned c) : triples rest
    triples _ = []

-- | Decode word lists encoded as @cp count w1 .. wk@
-- groups.
decodeWordLists :: T.Text -> [(Word32, [Word32])]
decodeWordLists = groups . decodeWords
  where
    groups (cp : count : rest) =
      let (ws, rest') = splitAt (fromIntegral count) rest
       in (cp, ws) : groups rest'
    groups _ = []

-- Decimal parsers over generated tokens. Characters
-- outside @0-9@ contribute zero; generated tokens contain
-- digits and an optional leading minus only.
parseWord :: T.Text -> Word32
parseWord = T.foldl' step 0
  where
    step acc c = acc * 10 + digit c

parseSigned :: T.Text -> Integer
parseSigned token = case T.uncons token of
  Just ('-', rest) -> negate (fromIntegral (parseWord rest))
  _ -> fromIntegral (parseWord token)

digit :: Char -> Word32
digit c
  | c >= '0' && c <= '9' = fromIntegral (fromEnum c - fromEnum '0')
  | otherwise = 0
