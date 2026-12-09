-- | The input stream: text prepared for matching.
--
-- Matching runs over a stream of code points derived from
-- the input text. In canonical mode each original code point
-- is replaced by its canonical decomposition, and the
-- combining marks of each normalization segment are placed
-- in canonical order (stable sort by canonical combining
-- class), so canonically equivalent texts yield the same
-- stream code points. In identity mode the stream is the
-- text itself. UAX #29 grapheme, word, and sentence
-- boundaries are flagged when the program needs them.
--
-- Boundary model. A stream position is an /original
-- boundary/ when no original code point has stream entries
-- on both sides of it; match and capture boundaries are
-- original boundaries, so every reported span covers whole
-- original code points. A position is a /character
-- boundary/ when the original code points before it form a
-- prefix of the text; character boundaries carry the
-- grapheme, word, and sentence flags. A /canonical
-- boundary/ does not split a starter from its combining
-- marks; match boundaries in canonical mode are canonical
-- boundaries. The span of a stream interval @[s,e)@ between
-- original boundaries is the range of original code points
-- owning its entries: @[minOwner, maxOwner+1)@.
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
  , atCharBoundary
  , isGraphemeBoundary
  , isWordBoundaryUax
  , isSentenceBoundary
  , isCanonicalBoundary
  , isUnitBoundary
  , streamPosOfChar
  , nextOrigBoundary
  , charSpanOf
  , byteSpanOf
  ) where

import Control.Monad.ST (runST)
import Data.Bits ((.&.), (.|.))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Unsafe as BSU
import Data.List (sortBy)
import Data.Ord (comparing)
import Data.STRef (modifySTRef', newSTRef, readSTRef)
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
  , -- | Original code-point index owning each stream entry;
    -- length @stLen@.
    stOwner :: !(VU.Vector Int)
  , -- | Byte offset of the first original code point not
    -- fully before each position (the text byte length at
    -- the end).
    stBytePos :: !(VU.Vector Int)
  , -- | Number of original code points touched before each
    -- position: one plus the greatest owner before it (the
    -- original length at the end). At a character boundary
    -- this is the index of the next original code point.
    stCharPos :: !(VU.Vector Int)
  , -- | Byte offset of each original code point boundary;
    -- length @stOrigLen + 1@.
    stByteOffs :: !(VU.Vector Int)
  , -- | Boundary flags per position: bit 0 original boundary,
    -- bit 1 grapheme, bit 2 word (UAX #29), bit 3 sentence,
    -- bit 4 canonical boundary, bit 5 canonical unit
    -- boundary, bit 6 character boundary.
    stFlags :: !(VU.Vector Word8)
  , -- | Stream position of each original code-point boundary
    -- by entry count; length @stOrigLen + 1@.
    stOrigPos :: !(VU.Vector Int)
  , -- | Number of stream code points.
    stLen :: !Int
  , -- | Number of original code points.
    stOrigLen :: !Int
  , -- | Byte length of the input.
    stByteLen :: !Int
  , -- | Indexing operations performed while constructing
    -- the boundary flags: one per vector read, or per list
    -- cell traversed by a list index.
    stBuildWork :: !Int
  }
  deriving (Show)

flagOrig, flagGrapheme, flagWord, flagSentence, flagCanonical, flagUnit, flagChar :: Word8
flagOrig = 1
flagGrapheme = 2
flagWord = 4
flagSentence = 8
flagCanonical = 16
flagUnit = 32
flagChar = 64

-- | Build the stream for a UTF-8 input. The boolean selects
-- the canonical (decomposed) stream. The input must be
-- valid UTF-8.
buildStream :: Bool -> Needs -> BS.ByteString -> Stream
buildStream canonical needs bytes
  | BS.all (< 128) bytes = buildStreamAscii needs bytes
  | otherwise = buildStreamGeneral canonical needs bytes

-- ASCII input decomposes to itself with every boundary
-- flag set, so the stream vectors are identities and only
-- the UAX #29 boundary flags need computation.
buildStreamAscii :: Needs -> BS.ByteString -> Stream
buildStreamAscii needs bytes =
  let n = BS.length bytes
      cpsVec =
        VU.generate n (\i -> fromIntegral (BSU.unsafeIndex bytes i))
      origCps = VU.toList cpsVec
      boolVec bs = VU.fromList bs
      graphemeVec =
        if needGrapheme needs
          then boolVec (graphemeBoundaries origCps)
          else VU.replicate (n + 1) False
      wordVec =
        if needWord needs
          then boolVec (wordBoundaries origCps)
          else VU.replicate (n + 1) False
      sentenceVec =
        if needSentence needs
          then boolVec (sentenceBoundaries origCps)
          else VU.replicate (n + 1) False
      base = flagOrig .|. flagChar .|. flagCanonical .|. flagUnit
      (flags, buildWork)
        | needs == noNeeds = (VU.replicate (n + 1) base, n + 1)
        | otherwise = runST $ do
            workRef <- newSTRef 0
            let rd v i = do
                  modifySTRef' workRef (+ 1)
                  pure (VU.unsafeIndex v i)
            fs <- VU.generateM (n + 1) $ \pos -> do
              g <- rd graphemeVec pos
              w <- rd wordVec pos
              s <- rd sentenceVec pos
              pure
                ( base
                    .|. (if g then flagGrapheme else 0)
                    .|. (if w then flagWord else 0)
                    .|. (if s then flagSentence else 0)
                )
            work <- readSTRef workRef
            pure (fs, work)
      identity = VU.enumFromN 0 (n + 1)
   in Stream
        { stCps = cpsVec
        , stOwner = VU.slice 0 n identity
        , stBytePos = identity
        , stCharPos = identity
        , stByteOffs = identity
        , stFlags = flags
        , stOrigPos = identity
        , stLen = n
        , stOrigLen = n
        , stByteLen = n
        , stBuildWork = buildWork
        }

buildStreamGeneral :: Bool -> Needs -> BS.ByteString -> Stream
buildStreamGeneral canonical needs bytes =
  let (origCps, byteStarts) = decodeAll bytes
      origLen = length origCps
      byteLen = BS.length bytes
      pieces =
        [ if canonical then decomposeCp cp else [cp]
        | cp <- origCps
        ]
      rawEntries =
        [ (cp, charIdx)
        | (seq', charIdx) <- zip pieces [0 ..]
        , cp <- seq'
        ]
      entries =
        if canonical
          then canonicalOrder rawEntries
          else rawEntries
      cps = map fst entries
      streamLen = length cps
      origPos = scanl (+) 0 (map length pieces)
      origPosVec = VU.fromList origPos
      byteOffsVec = VU.fromList (byteStarts ++ [byteLen])
      ownerVec = VU.fromList (map snd entries)
      -- charPos p = 1 + greatest owner before p (0 at p = 0).
      charPosVec =
        VU.fromList
          (scanl (\acc o -> max acc (o + 1)) 0 (map snd entries))
      -- A position is an original boundary when no original
      -- code point has entries on both sides of it: the
      -- greatest last-entry index among code points starting
      -- before it must precede it.
      firstIdxVec =
        VU.accumulate
          min
          (VU.replicate origLen (streamLen + 1))
          (VU.fromList (zip (map snd entries) [0 ..]))
      lastIdxVec =
        VU.accumulate
          max
          (VU.replicate origLen (-1))
          (VU.fromList (zip (map snd entries) [0 ..]))
      lastAtFirstVec =
        VU.accumulate
          max
          (VU.replicate (streamLen + 1) (-1))
          ( VU.fromList
              [ (VU.unsafeIndex firstIdxVec c, VU.unsafeIndex lastIdxVec c)
              | c <- [0 .. origLen - 1]
              ]
          )
      prefixMaxVec = VU.scanl max (-1) lastAtFirstVec
      bytePosVec =
        VU.generate (streamLen + 1) $ \pos ->
          VU.unsafeIndex byteOffsVec (VU.unsafeIndex charPosVec pos)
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
      (flags, buildWork) = runST $ do
        workRef <- newSTRef 0
        let rd v i = do
              modifySTRef' workRef (+ 1)
              pure (VU.unsafeIndex v i)
            rdV v i = do
              modifySTRef' workRef (+ 1)
              pure (V.unsafeIndex v i)
            -- Whether a canonical unit continues across
            -- the position because of a Hangul jamo
            -- sequence: a V jamo after an L jamo, or a T
            -- jamo after an L+V pair. A bare V does not
            -- chain to T: V+T without a preceding L
            -- composes to nothing, so the boundary between
            -- them exists in every canonically equivalent
            -- form and a unit boundary must fall there.
            hangulChain pos
              | pos <= 0 || pos >= streamLen = pure False
              | otherwise = do
                  cur <- rd cpsVec pos
                  prev <- rd cpsVec (pos - 1)
                  if isV cur && isL prev
                    then pure True
                    else
                      if isT cur && isV prev && pos >= 2
                        then do
                          prev2 <- rd cpsVec (pos - 2)
                          pure (isL prev2)
                        else pure False
              where
                isL x = x >= 0x1100 && x < 0x1160
                isV x = x >= 0x1160 && x < 0x11A8
                isT x = x >= 0x11A8 && x < 0x1200
        fs <- VU.generateM (streamLen + 1) $ \pos -> do
          prefixMaxVal <- rd prefixMaxVec pos
          charPosVal <- rd charPosVec pos
          origPosVal <- rd origPosVec charPosVal
          let atCharBoundary = origPosVal == pos
          uax <-
            if atCharBoundary
              then do
                g <- rdV graphemeFlags charPosVal
                w <- rdV wordFlags charPosVal
                s <- rdV sentenceFlags charPosVal
                pure
                  ( (if g then flagGrapheme else 0)
                      .|. (if w then flagWord else 0)
                      .|. (if s then flagSentence else 0)
                  )
              else pure 0
          canonicalFlag <-
            if pos == 0 || pos == streamLen
              then pure flagCanonical
              else do
                cp <- rd cpsVec pos
                pure (if cccOf cp == 0 then flagCanonical else 0)
          unitFlag <-
            if pos == 0 || pos == streamLen
              then pure flagUnit
              else do
                cp <- rd cpsVec pos
                if cccOf cp /= 0
                  then pure 0
                  else do
                    chained <- hangulChain pos
                    pure (if chained then 0 else flagUnit)
          pure
            ( (if prefixMaxVal < pos then flagOrig else 0)
                .|. (if atCharBoundary then flagChar else 0)
                .|. uax
                .|. canonicalFlag
                .|. unitFlag
            )
        work <- readSTRef workRef
        pure (fs, work)
   in Stream
        { stCps = cpsVec
        , stOwner = ownerVec
        , stBytePos = bytePosVec
        , stCharPos = charPosVec
        , stByteOffs = byteOffsVec
        , stFlags = flags
        , stOrigPos = origPosVec
        , stLen = streamLen
        , stOrigLen = origLen
        , stByteLen = byteLen
        , stBuildWork = buildWork
        }

-- Place the combining marks of each normalization segment
-- in canonical order: a stable sort by canonical combining
-- class within the run of non-starters following each
-- starter (leading non-starters form their own segment).
-- Canonically equivalent texts then yield identical stream
-- code points.
canonicalOrder :: [(Word32, Int)] -> [(Word32, Int)]
canonicalOrder entries =
  map (\(cp, o, _) -> (cp, o)) (concatMap orderSegment (segments decorated))
  where
    decorated = [(cp, o, cccOf cp) | (cp, o) <- entries]
    segments [] = []
    segments (e : es)
      | ccc e == 0 =
          let (marks, rest) = span (\x -> ccc x /= 0) es
           in (e : marks) : segments rest
      | otherwise =
          let (marks, rest) = span (\x -> ccc x /= 0) (e : es)
           in marks : segments rest
    orderSegment [] = []
    orderSegment (e : es)
      | ccc e == 0 = e : sortBy (comparing ccc) es
      | otherwise = sortBy (comparing ccc) (e : es)
    ccc (_, _, c) = c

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

-- | Whether a stream position is an original boundary: no
-- original code point has stream entries on both sides of
-- it, so spans may begin and end there.
isOrigBoundary :: Stream -> Int -> Bool
isOrigBoundary = hasFlag flagOrig
{-# INLINE isOrigBoundary #-}

-- | Whether a stream position is a character boundary: the
-- original code points before it form a prefix of the text.
atCharBoundary :: Stream -> Int -> Bool
atCharBoundary = hasFlag flagChar
{-# INLINE atCharBoundary #-}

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

-- | Stream position of an original code-point boundary.
streamPosOfChar :: Stream -> Int -> Int
streamPosOfChar st charIdx =
  VU.unsafeIndex (stOrigPos st) (max 0 (min (stOrigLen st) charIdx))
{-# INLINE streamPosOfChar #-}

-- | The next character boundary strictly after a position,
-- or the stream length when none follows: the least
-- entry-count position @C[k]@ greater than the position.
-- (Under canonical reordering the entry-count position of
-- the next untouched code point can lie ahead of the
-- position, so it is not always @C[charPos+1]@.)
nextOrigBoundary :: Stream -> Int -> Int
nextOrigBoundary st pos =
  let k = charPosAt st pos
   in if streamPosOfChar st k > pos
        then streamPosOfChar st k
        else streamPosOfChar st (k + 1)
{-# INLINE nextOrigBoundary #-}

-- | The original code-point span of a stream interval
-- between original boundaries: the range of original code
-- points owning its entries. An empty interval maps to the
-- character position at its endpoint.
charSpanOf :: Stream -> Int -> Int -> (Int, Int)
charSpanOf st s e
  | s >= e =
      let k = VU.unsafeIndex (stCharPos st) s in (k, k)
  | otherwise =
      let owners = VU.slice s (e - s) (stOwner st)
       in (VU.minimum owners, VU.maximum owners + 1)
{-# INLINE charSpanOf #-}

-- | The byte span of a stream interval between original
-- boundaries.
byteSpanOf :: Stream -> Int -> Int -> (Int, Int)
byteSpanOf st s e =
  let (lo, hi) = charSpanOf st s e
   in ( VU.unsafeIndex (stByteOffs st) lo
      , VU.unsafeIndex (stByteOffs st) hi
      )
{-# INLINE byteSpanOf #-}
