-- | Compiled program representation.
--
-- Instructions are packed into one 'Word64' each: the opcode in
-- bits 63..56, operand A in bits 27..0, operand B in bits 55..28.
-- Consuming instructions, 'ISave', and 'IAssert' fall through to
-- the next instruction.
module Text.Regex.Pike.Program
  ( Inst (..)
  , encodeInst
  , decodeInst
  , assertKindCode
  , assertKindFromCode
  , Class (..)
  , makeClass
  , classMember
  , Program (..)
  , programSize
  ) where

import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import qualified Data.ByteString as BS
import qualified Data.Text as T
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as VU
import Data.Word (Word32, Word64, Word8)

import Text.Regex.Pike.AST (AssertKind (..))
import Text.Regex.Pike.Unicode (Ranges, mergeRanges)

-- | A VM instruction. Instructions are stored packed into
-- 64-bit words in @Program@; see 'decodeInst'.
data Inst
  = IChar !Word32
  | -- | Dot: dot-all flag, CRLF flag.
    IAny !Bool !Bool
  | IClass !Int
  | ISplit !Int !Int
  | IJmp !Int
  | ISave !Int
  | IAssert !AssertKind
  | IMatch
  deriving (Eq, Show)

opChar, opAny, opClass, opSplit, opJmp, opSave, opAssert, opMatch :: Word64
opChar = 0
opAny = 1
opClass = 2
opSplit = 3
opJmp = 4
opSave = 5
opAssert = 6
opMatch = 7

encodeInst :: Inst -> Word64
encodeInst inst = case inst of
  IChar c -> pack opChar (fromIntegral c) 0
  IAny d crlf -> pack opAny (boolBit d .|. (boolBit crlf `shiftL` 1)) 0
  IClass i -> pack opClass (fromIntegral i) 0
  ISplit x y -> pack opSplit (fromIntegral x) (fromIntegral y)
  IJmp x -> pack opJmp (fromIntegral x) 0
  ISave s -> pack opSave (fromIntegral s) 0
  IAssert k -> pack opAssert (fromIntegral (assertKindCode k)) 0
  IMatch -> pack opMatch 0 0
  where
    pack op a b = (op `shiftL` 56) .|. (b `shiftL` 28) .|. a
    boolBit True = 1
    boolBit False = 0

-- | Decode a packed instruction word.
decodeInst :: Word64 -> Inst
decodeInst w =
  let op = w `shiftR` 56
      a = fromIntegral (w .&. 0x0FFFFFFF) :: Int
      b = fromIntegral ((w `shiftR` 28) .&. 0x0FFFFFFF) :: Int
   in case op of
        0 -> IChar (fromIntegral a)
        1 -> IAny (a .&. 1 == 1) (a .&. 2 == 2)
        2 -> IClass a
        3 -> ISplit a b
        4 -> IJmp a
        5 -> ISave a
        6 -> IAssert (assertKindFromCode a)
        _ -> IMatch
{-# INLINE decodeInst #-}

assertKindCode :: AssertKind -> Int
assertKindCode AStartText = 0
assertKindCode AEndText = 1
assertKindCode (AStartLine crlf) = if crlf then 3 else 2
assertKindCode (AEndLine crlf) = if crlf then 5 else 4
assertKindCode (AWordBoundary uni) = if uni then 6 else 7
assertKindCode (ANotWordBoundary uni) = if uni then 8 else 9
assertKindCode (AWordStart uni) = if uni then 10 else 11
assertKindCode (AWordEnd uni) = if uni then 12 else 13
assertKindCode (AWordStartHalf uni) = if uni then 14 else 15
assertKindCode (AWordEndHalf uni) = if uni then 16 else 17

assertKindFromCode :: Int -> AssertKind
assertKindFromCode 0 = AStartText
assertKindFromCode 1 = AEndText
assertKindFromCode 2 = AStartLine False
assertKindFromCode 3 = AStartLine True
assertKindFromCode 4 = AEndLine False
assertKindFromCode 5 = AEndLine True
assertKindFromCode 6 = AWordBoundary True
assertKindFromCode 7 = AWordBoundary False
assertKindFromCode 8 = ANotWordBoundary True
assertKindFromCode 9 = ANotWordBoundary False
assertKindFromCode 10 = AWordStart True
assertKindFromCode 11 = AWordStart False
assertKindFromCode 12 = AWordEnd True
assertKindFromCode 13 = AWordEnd False
assertKindFromCode 14 = AWordStartHalf True
assertKindFromCode 15 = AWordStartHalf False
assertKindFromCode 16 = AWordEndHalf True
assertKindFromCode _ = AWordEndHalf False

-- | A compiled character class: sorted ranges plus a 128-bit ASCII
-- membership bitmap.
data Class = Class
  { clStarts :: !(VU.Vector Word32)
  , clEnds :: !(VU.Vector Word32)
  , clAsciiLo :: !Word64
  , clAsciiHi :: !Word64
  }
  deriving (Eq, Show)

makeClass :: Ranges -> Class
makeClass rs0 =
  let rs = mergeRanges rs0
      bit c
        | any (\(lo, hi) -> c >= lo && c <= hi) rs = 1
        | otherwise = 0
      loBits =
        foldl
          (\acc c -> acc .|. (bit c `shiftL` fromIntegral c))
          (0 :: Word64)
          [0 .. 63]
      hiBits =
        foldl
          (\acc c -> acc .|. (bit c `shiftL` fromIntegral (c - 64)))
          (0 :: Word64)
          [64 .. 127]
   in Class
        { clStarts = VU.fromList (map fst rs)
        , clEnds = VU.fromList (map snd rs)
        , clAsciiLo = loBits
        , clAsciiHi = hiBits
        }

-- | Class membership test.
classMember :: Class -> Word32 -> Bool
classMember cl cp
  | cp < 64 = (clAsciiLo cl `shiftR` fromIntegral cp) .&. 1 == 1
  | cp < 128 = (clAsciiHi cl `shiftR` fromIntegral (cp - 64)) .&. 1 == 1
  | VU.length (clStarts cl) <= 4 = linear 0
  | otherwise = search 0 (VU.length (clStarts cl) - 1)
  where
    linear i
      | i >= VU.length (clStarts cl) = False
      | cp >= VU.unsafeIndex (clStarts cl) i
          && cp <= VU.unsafeIndex (clEnds cl) i =
          True
      | otherwise = linear (i + 1)
    search lo hi
      | lo > hi = False
      | otherwise =
          let mid = (lo + hi) `div` 2
           in if cp < VU.unsafeIndex (clStarts cl) mid
                then search lo (mid - 1)
                else
                  if cp > VU.unsafeIndex (clEnds cl) mid
                    then search (mid + 1) hi
                    else True
{-# INLINE classMember #-}

-- | A compiled pattern.
data Program = Program
  { progInsts :: !(VU.Vector Word64)
  , progClasses :: !(V.Vector Class)
  , -- | Number of capture slots: @2 * (groups + 1)@.
    progSlots :: !Int
  , progGroupNames :: !(V.Vector (Maybe T.Text))
  , progAnchored :: !Bool
  , progNullable :: !Bool
  , -- | Exact literal prefixes, when usable as a prefilter.
    progPrefixes :: ![BS.ByteString]
  , -- | First-byte set, when usable as a prefilter.
    progFirstBytes :: ![Word8]
  , progLongest :: !Bool
  }
  deriving (Show)

-- | Number of instructions in the program.
programSize :: Program -> Int
programSize = VU.length . progInsts
