-- | The input stream: text prepared for matching.
--
-- Matching runs over a stream of code points derived from
-- the input text. In canonical mode each original code point
-- is replaced by its canonical decomposition (at most four
-- code points, in original order, without reordering); in
-- identity mode the stream is the text itself. Every stream
-- position records the byte and code-point offsets of the
-- original text it belongs to, so match spans are always
-- reported in original offsets. Positions at original
-- code-point boundaries are flagged, as are UAX #29
-- grapheme, word, and sentence boundaries when the program
-- needs them.
--
-- Invariants: capture saves happen only at original
-- boundaries (the compiler asserts an original boundary
-- before every save), so the offsets recorded at internal
-- positions are never reported as span endpoints. Match
-- boundaries in canonical mode additionally align to
-- canonical boundaries, so a match never splits a starter
-- from its combining marks.
module Text.Regex.Pike.Stream
  ( Needs (..)
  , noNeeds
  , Stream (..)
  , buildStream
  , streamCpAt
  , streamCpInt
  , bytePosAt
  , charPosAt
  , isOrigBoundary
  , isGraphemeBoundary
  , isWordBoundaryUax
  , isSentenceBoundary
  , isCanonicalBoundary
  , isUnitBoundary
  , streamPosOfChar
  , nextOrigBoundary
  ) where

import Data.Bits ((.&.), (.|.))
import qualified Data.ByteString as BS
import qualified Data.IntSet as IntSet
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as VU
import Data.Word (Word32, Word8)

import Text.Regex.Pike.Unicode.Normalization (cccOf, decomposeCp)
import Text.Regex.Pike.Unicode.Segmentation
  ( graphemeBoundaries
  , sentenceBoundaries
  , wordBoundaries
  )
import Text.Regex.Pike.Utf8 (decodeAt)

-- | Which UAX #29 boundary arrays a program needs.
data Needs = Needs
  { needGrapheme :: !Bool
  , needWord :: !Bool
  , needSentence :: !Bool
  }
  deriving (Eq, Show)

-- | No boundary arrays.
noNeeds :: Needs
noNeeds = Needs False False False

-- | Prepared input. Position arrays have length
-- @stLen + 1@: entry @p@ describes the boundary before
-- stream code point @p@.
data Stream = Stream
  { -- | Stream code points.
    stCps :: !(VU.Vector Word32)
  , -- | Byte offset of the original code point containing
    -- each position (the text byte length at the end).
    stBytePos :: !(VU.Vector Int)
  , -- | Index of the original code point containing each
    -- position (the original length at the end).
    stCharPos :: !(VU.Vector Int)
  , -- | Boundary flags per position: bit 0 original boundary,
    -- bit 1 grapheme, bit 2 word (UAX #29), bit 3 sentence,
    -- bit 4 canonical boundary.
    stFlags :: !(VU.Vector Word8)
  , -- | Stream position of each original code-point boundary;
    -- length @stOrigLen + 1@.
    stOrigPos :: !(VU.Vector Int)
  , -- | Number of stream code points.
    stLen :: !Int
  , -- | Number of original code points.
    stOrigLen :: !Int
  , -- | Byte length of the input.
    stByteLen :: !Int
  }
  deriving (Show)

flagOrig, flagGrapheme, flagWord, flagSentence, flagCanonical, flagUnit :: Word8
flagOrig = 1
flagGrapheme = 2
flagWord = 4
flagSentence = 8
flagCanonical = 16
flagUnit = 32

-- | Build the stream for a UTF-8 input. The boolean selects
-- the canonical (decomposed) stream. The input must be
-- valid UTF-8.
buildStream :: Bool -> Needs -> BS.ByteString -> Stream
buildStream canonical needs bytes =
  let (origCps, byteStarts) = decodeAll bytes
      origLen = length origCps
      byteLen = BS.length bytes
      pieces =
        [ (if canonical then decomposeCp cp else [cp], byteStart, charIdx)
        | (cp, byteStart, charIdx) <-
            zip3 origCps byteStarts [0 ..]
        ]
      cps = concatMap (\(seq', _, _) -> seq') pieces
      streamLen = length cps
      origPos =
        scanl (+) 0 [length seq' | (seq', _, _) <- pieces]
      bytePos =
        concatMap
          (\(seq', byteStart, _) -> replicate (length seq') byteStart)
          pieces
          ++ [byteLen]
      charPos =
        concatMap
          (\(seq', _, charIdx) -> replicate (length seq') charIdx)
          pieces
          ++ [origLen]
      graphemeFlags =
        V.fromList
          ( if needGrapheme needs
              then graphemeBoundaries origCps
              else replicate (origLen + 1) False
          )
      wordFlags =
        V.fromList
          ( if needWord needs
              then wordBoundaries origCps
              else replicate (origLen + 1) False
          )
      sentenceFlags =
        V.fromList
          ( if needSentence needs
              then sentenceBoundaries origCps
              else replicate (origLen + 1) False
          )
      cpsVec = VU.fromList cps
      charPosVec = VU.fromList charPos
      flagsAt charIdx =
        flagOrig
          .|. (if V.unsafeIndex graphemeFlags charIdx then flagGrapheme else 0)
          .|. (if V.unsafeIndex wordFlags charIdx then flagWord else 0)
          .|. (if V.unsafeIndex sentenceFlags charIdx then flagSentence else 0)
      origSet = IntSet.fromList origPos
      flags =
        VU.generate (streamLen + 1) $ \pos ->
          ( if IntSet.member pos origSet
              then flagsAt (VU.unsafeIndex charPosVec pos)
              else 0
          )
            .|. ( if pos == 0
                    || pos == streamLen
                    || cccOf (VU.unsafeIndex cpsVec pos) == 0
                    then flagCanonical
                    else 0
                )
            .|. ( if pos == 0
                    || pos == streamLen
                    || ( cccOf (VU.unsafeIndex cpsVec pos) == 0
                           && not
                             ( hangulContinuation
                                 (VU.unsafeIndex cpsVec (pos - 1))
                                 (VU.unsafeIndex cpsVec pos)
                             )
                       )
                    then flagUnit
                    else 0
                )
   in Stream
        { stCps = cpsVec
        , stBytePos = VU.fromList bytePos
        , stCharPos = charPosVec
        , stFlags = flags
        , stOrigPos = VU.fromList origPos
        , stLen = streamLen
        , stOrigLen = origLen
        , stByteLen = byteLen
        }

decodeAll :: BS.ByteString -> ([Word32], [Int])
decodeAll bytes = go 0
  where
    go pos = case decodeAt bytes pos of
      Nothing -> ([], [])
      Just (cp, len) ->
        let (cps, starts) = go (pos + len)
         in (cp : cps, pos : starts)

-- | Stream code point at a position, when in range.
streamCpAt :: Stream -> Int -> Maybe Word32
streamCpAt st pos
  | pos >= 0 && pos < stLen st = Just (VU.unsafeIndex (stCps st) pos)
  | otherwise = Nothing
{-# INLINE streamCpAt #-}

-- | Stream code point at a position as an 'Int', or @-1@
-- when out of range.
streamCpInt :: Stream -> Int -> Int
streamCpInt st pos = case streamCpAt st pos of
  Just cp -> fromIntegral cp
  Nothing -> -1
{-# INLINE streamCpInt #-}

-- | Byte offset recorded at a stream position.
bytePosAt :: Stream -> Int -> Int
bytePosAt st pos = VU.unsafeIndex (stBytePos st) pos
{-# INLINE bytePosAt #-}

-- | Original code-point index recorded at a stream position.
charPosAt :: Stream -> Int -> Int
charPosAt st pos = VU.unsafeIndex (stCharPos st) pos
{-# INLINE charPosAt #-}

hasFlag :: Word8 -> Stream -> Int -> Bool
hasFlag flag st pos =
  pos >= 0
    && pos <= stLen st
    && VU.unsafeIndex (stFlags st) pos .&. flag /= 0
{-# INLINE hasFlag #-}

-- | Whether a stream position is an original code-point
-- boundary.
isOrigBoundary :: Stream -> Int -> Bool
isOrigBoundary = hasFlag flagOrig
{-# INLINE isOrigBoundary #-}

-- | Whether a stream position is an extended grapheme
-- cluster boundary. Always 'False' when the stream was built
-- without grapheme flags.
isGraphemeBoundary :: Stream -> Int -> Bool
isGraphemeBoundary = hasFlag flagGrapheme
{-# INLINE isGraphemeBoundary #-}

-- | Whether a stream position is a UAX #29 default word
-- boundary.
isWordBoundaryUax :: Stream -> Int -> Bool
isWordBoundaryUax = hasFlag flagWord
{-# INLINE isWordBoundaryUax #-}

-- | Whether a stream position is a UAX #29 default sentence
-- boundary.
isSentenceBoundary :: Stream -> Int -> Bool
isSentenceBoundary = hasFlag flagSentence
{-# INLINE isSentenceBoundary #-}

-- | Whether a stream position is a canonical boundary: it
-- does not split a starter from its combining marks.
isCanonicalBoundary :: Stream -> Int -> Bool
isCanonicalBoundary = hasFlag flagCanonical
{-# INLINE isCanonicalBoundary #-}

-- | Whether a stream position is a canonical unit boundary:
-- a canonical boundary that does not split a Hangul jamo
-- sequence. A canonical unit is a starter with its marks,
-- with Hangul L+V+T jamo grouped as one unit, so the dot
-- in canonical mode matches the same unit in composed and
-- decomposed text.
isUnitBoundary :: Stream -> Int -> Bool
isUnitBoundary = hasFlag flagUnit
{-# INLINE isUnitBoundary #-}

-- Whether code point b continues a Hangul jamo sequence
-- after code point a (L+V or LV+T composition pairs).
hangulContinuation :: Word32 -> Word32 -> Bool
hangulContinuation a b =
  (isL a && isV b) || ((isLV a || isV a) && isT b)
  where
    isL x = x >= 0x1100 && x < 0x1160
    isV x = x >= 0x1160 && x < 0x11A8
    isT x = x >= 0x11A8 && x < 0x1200
    isLV x = x >= 0xAC00 && x < 0xD7A4 && (x - 0xAC00) `mod` 28 == 0

-- | Stream position of an original code-point boundary.
streamPosOfChar :: Stream -> Int -> Int
streamPosOfChar st charIdx =
  VU.unsafeIndex (stOrigPos st) (max 0 (min (stOrigLen st) charIdx))
{-# INLINE streamPosOfChar #-}

-- | The next original boundary strictly after a position, or
-- the stream length when none follows.
nextOrigBoundary :: Stream -> Int -> Int
nextOrigBoundary st pos =
  streamPosOfChar st (charPosAt st pos + 1)
{-# INLINE nextOrigBoundary #-}
