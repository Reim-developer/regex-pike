-- | UTF-8 decoding primitives.
--
-- The engine operates on the UTF-8 encoding of the input text.
-- 'decodeAt' assumes valid UTF-8; inputs derived from 'Data.Text.Text'
-- always satisfy this, and 'Data.ByteString.ByteString' entry points
-- validate with 'validateUtf8' before matching.
module Text.Regex.Pike.Utf8
  ( decodeAt
  , decodePrev
  , validateUtf8
  , encodeCp
  , isBoundary
  , countCps
  ) where

import Data.Bits ((.&.), (.|.), shiftL)
import qualified Data.ByteString as BS
import Data.Word (Word32, Word8)

-- | Decode the code point at a byte offset. Returns the code point
-- and its encoded length in bytes, or 'Nothing' at end of input.
decodeAt :: BS.ByteString -> Int -> Maybe (Word32, Int)
decodeAt bs i
  | i >= BS.length bs = Nothing
  | b0 < 0x80 = Just (fromIntegral b0, 1)
  | b0 < 0xE0 =
      Just
        ( (fromIntegral (b0 .&. 0x1F) `shiftL` 6)
            .|. fromIntegral (at (i + 1) .&. 0x3F)
        , 2
        )
  | b0 < 0xF0 =
      Just
        ( (fromIntegral (b0 .&. 0x0F) `shiftL` 12)
            .|. (fromIntegral (at (i + 1) .&. 0x3F) `shiftL` 6)
            .|. fromIntegral (at (i + 2) .&. 0x3F)
        , 3
        )
  | otherwise =
      Just
        ( (fromIntegral (b0 .&. 0x07) `shiftL` 18)
            .|. (fromIntegral (at (i + 1) .&. 0x3F) `shiftL` 12)
            .|. (fromIntegral (at (i + 2) .&. 0x3F) `shiftL` 6)
            .|. fromIntegral (at (i + 3) .&. 0x3F)
        , 4
        )
  where
    b0 = at i
    at j = BS.index bs j
{-# INLINE decodeAt #-}

-- | Decode the code point ending at a byte offset (the code point
-- immediately before the offset), or 'Nothing' at offset 0.
decodePrev :: BS.ByteString -> Int -> Maybe Word32
decodePrev bs i
  | i <= 0 = Nothing
  | otherwise =
      let start = scanBack (i - 1)
       in fst <$> decodeAt bs start
  where
    scanBack j
      | j <= 0 = 0
      | isContinuation (BS.index bs j) = scanBack (j - 1)
      | otherwise = j
{-# INLINE decodePrev #-}

isContinuation :: Word8 -> Bool
isContinuation b = b >= 0x80 && b < 0xC0

-- | Whether a byte offset lies on a code-point boundary.
isBoundary :: BS.ByteString -> Int -> Bool
isBoundary bs i =
  i <= 0 || i >= BS.length bs || not (isContinuation (BS.index bs i))
{-# INLINE isBoundary #-}

-- | Validate UTF-8. Returns the byte offset of the first invalid
-- sequence, or 'Nothing' when the input is valid UTF-8.
validateUtf8 :: BS.ByteString -> Maybe Int
validateUtf8 bs = go 0
  where
    n = BS.length bs
    go i
      | i >= n = Nothing
      | b0 < 0x80 = go (i + 1)
      | b0 < 0xC2 = Just i
      | b0 < 0xE0 = cont i 1 (\cp -> cp >= 0x80)
      | b0 < 0xF0 = cont i 2 (\cp -> cp >= 0x800 && not (isSurrogate cp))
      | b0 < 0xF5 = cont i 3 (\cp -> cp >= 0x10000 && cp <= 0x10FFFF)
      | otherwise = Just i
      where
        b0 = BS.index bs i
    cont i k ok
      | i + k >= n = Just i
      | not (all isContinuation [BS.index bs (i + j) | j <- [1 .. k]]) =
          Just i
      | otherwise =
          case decodeAt bs i of
            Just (cp, len)
              | ok cp -> go (i + len)
              | otherwise -> Just i
            Nothing -> Just i
    isSurrogate cp = cp >= 0xD800 && cp <= 0xDFFF

-- | Encode one code point as UTF-8 bytes.
encodeCp :: Word32 -> BS.ByteString
encodeCp cp
  | cp < 0x80 = BS.singleton (fromIntegral cp)
  | cp < 0x800 =
      BS.pack
        [ 0xC0 .|. fromIntegral (cp `div` 64)
        , 0x80 .|. fromIntegral (cp `mod` 64)
        ]
  | cp < 0x10000 =
      BS.pack
        [ 0xE0 .|. fromIntegral (cp `div` 4096)
        , 0x80 .|. fromIntegral ((cp `div` 64) `mod` 64)
        , 0x80 .|. fromIntegral (cp `mod` 64)
        ]
  | otherwise =
      BS.pack
        [ 0xF0 .|. fromIntegral (cp `div` 262144)
        , 0x80 .|. fromIntegral ((cp `div` 4096) `mod` 64)
        , 0x80 .|. fromIntegral ((cp `div` 64) `mod` 64)
        , 0x80 .|. fromIntegral (cp `mod` 64)
        ]

-- | Number of code points in the byte range @[lo, hi)@, assuming
-- valid UTF-8 and boundary-aligned offsets.
countCps :: BS.ByteString -> Int -> Int -> Int
countCps bs lo hi = go lo 0
  where
    go i !acc
      | i >= hi = acc
      | isContinuation (BS.index bs i) = go (i + 1) acc
      | otherwise = go (i + 1) (acc + 1)
{-# INLINE countCps #-}
