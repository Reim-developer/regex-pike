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
  , Dispatch (..)
  , dispatchTarget
  , CounterKind (..)
  , CounterInfo (..)
  , counterSlots
  , Program (..)
  , programSize
  , programConfigCount
  ) where

import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import qualified Data.Text as T
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as VU
import Data.Word (Word32, Word64)

import Text.Regex.Pike.AST (AssertKind (..))
import Text.Regex.Pike.Prefilter (LiteralInfo)
import Text.Regex.Pike.Unicode (Ranges, rangesPairs)

-- | A VM instruction. Instructions are stored packed into
-- 64-bit words in @Program@; see 'decodeInst'.
data Inst
  = IChar !Word32
  | -- | Dot: dot-all flag, CRLF flag.
    IAny !Bool !Bool
  | IClass !Int
  | -- | Automaton-state dispatch: index into 'progDispatches'.
    -- Consumes one code point and continues at the target
    -- of the first entry whose guard holds and whose ranges
    -- contain the code point; dies when no entry matches.
    IDispatch !Int
  | ISplit !Int !Int
  | IJmp !Int
  | ISave !Int
  | IAssert !AssertKind
  | IMatch
  | -- | Counted repetition of a single-atom body: index
    -- into 'progCounters'. Consumes one code point per
    -- iteration while the count is below the maximum;
    -- exits to the next instruction once the minimum is
    -- met, in greed order.
    ICount !Int
  deriving (Eq, Show)

opChar, opAny, opClass, opSplit, opJmp, opSave, opAssert, opMatch, opDispatch, opCount :: Word64
opChar = 0
opAny = 1
opClass = 2
opSplit = 3
opJmp = 4
opSave = 5
opAssert = 6
opMatch = 7
opDispatch = 8
opCount = 9

encodeInst :: Inst -> Word64
encodeInst inst = case inst of
  IChar c -> pack opChar (fromIntegral c) 0
  IAny d crlf -> pack opAny (boolBit d .|. (boolBit crlf `shiftL` 1)) 0
  IClass i -> pack opClass (fromIntegral i) 0
  IDispatch i -> pack opDispatch (fromIntegral i) 0
  ISplit x y -> pack opSplit (fromIntegral x) (fromIntegral y)
  IJmp x -> pack opJmp (fromIntegral x) 0
  ISave s -> pack opSave (fromIntegral s) 0
  IAssert k -> pack opAssert (fromIntegral (assertKindCode k)) 0
  IMatch -> pack opMatch 0 0
  ICount i -> pack opCount (fromIntegral i) 0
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
        8 -> IDispatch a
        3 -> ISplit a b
        4 -> IJmp a
        5 -> ISave a
        6 -> IAssert (assertKindFromCode a)
        9 -> ICount a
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
assertKindCode AOrigBoundary = 18
assertKindCode ANotOrigBoundary = 19
assertKindCode AGraphemeBoundary = 20
assertKindCode ANotGraphemeBoundary = 21
assertKindCode AWordBoundaryUax = 22
assertKindCode ANotWordBoundaryUax = 23
assertKindCode ASentenceBoundary = 24
assertKindCode ANotSentenceBoundary = 25
assertKindCode ACanonicalBoundary = 26
assertKindCode ANotCanonicalBoundary = 27
assertKindCode AUnitBoundary = 28
assertKindCode ANotUnitBoundary = 29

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
assertKindFromCode 17 = AWordEndHalf False
assertKindFromCode 18 = AOrigBoundary
assertKindFromCode 19 = ANotOrigBoundary
assertKindFromCode 20 = AGraphemeBoundary
assertKindFromCode 21 = ANotGraphemeBoundary
assertKindFromCode 22 = AWordBoundaryUax
assertKindFromCode 23 = ANotWordBoundaryUax
assertKindFromCode 24 = ASentenceBoundary
assertKindFromCode 25 = ANotSentenceBoundary
assertKindFromCode 26 = ACanonicalBoundary
assertKindFromCode 27 = ANotCanonicalBoundary
assertKindFromCode 28 = AUnitBoundary
assertKindFromCode 29 = ANotUnitBoundary
assertKindFromCode _ = AEndText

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
  let rs = rangesPairs rs0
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

-- | One automaton-state dispatch table: entries in priority
-- order, each a class, an optional guard assertion evaluated
-- at the current position, and a target program counter.
-- Dispatch replaces a split chain over the state's
-- transitions, so a state with many transitions costs one
-- thread per position instead of one per transition.
data Dispatch = Dispatch
  { dspEntries :: !(V.Vector (Class, Maybe AssertKind, Int))
  }
  deriving (Eq, Show)

-- | The target of the first entry whose guard holds and
-- whose ranges contain the code point.
dispatchTarget :: Dispatch -> (AssertKind -> Bool) -> Word32 -> Maybe Int
dispatchTarget d guardOk cp = go 0
  where
    go i
      | i >= V.length (dspEntries d) = Nothing
      | otherwise =
          let (cl, g, t) = V.unsafeIndex (dspEntries d) i
           in if maybe True guardOk g && classMember cl cp
                then Just t
                else go (i + 1)
{-# INLINE dispatchTarget #-}

-- | The atom a counter instruction repeats: one stream
-- code point per iteration.
data CounterKind
  = CounterChar !Word32
  | CounterClass !Int
  deriving (Eq, Show)

-- | A counted repetition: atom, minimum and maximum
-- counts ('maxBound' is unbounded), and greed.
data CounterInfo = CounterInfo
  { cntKind :: !CounterKind
  , cntMin :: !Int
  , cntMax :: !Int
  , cntGreedy :: !Bool
  }
  deriving (Eq, Show)

-- | Distinct thread configurations a counter contributes.
-- A bounded counter distinguishes every count. An
-- unbounded counter distinguishes counts only up to its
-- minimum: configurations at or above the minimum have
-- identical futures, and the highest-priority one (the
-- earliest start, as in the expanded star loop) dominates
-- the rest, so they share one configuration.
counterSlots :: CounterInfo -> Int
counterSlots info
  | cntMax info == maxBound = cntMin info + 1
  | otherwise = cntMax info + 1

-- | A compiled pattern.
data Program = Program
  { progInsts :: !(VU.Vector Word64)
  , progClasses :: !(V.Vector Class)
  , progDispatches :: !(V.Vector Dispatch)
  , -- | Number of capture slots: @2 * (groups + 1)@.
    progSlots :: !Int
  , progGroupNames :: !(V.Vector (Maybe T.Text))
  , progAnchored :: !Bool
  , progNullable :: !Bool
  , -- | Exact literal prefixes over stream code points, when
    -- usable as a prefilter.
    progPrefixes :: ![[Word32]]
  , -- | First stream code points of a match, when usable as
    -- a prefilter.
    progFirstCps :: ![Word32]
  , -- | Required literal at a bounded distance from the
    -- match start, when one exists.
    progLiteral :: !(Maybe LiteralInfo)
  , progLongest :: !Bool
  , -- | Whether the input stream is canonically decomposed.
    progCanonical :: !Bool
  , -- | Whether grapheme boundary flags are needed.
    progNeedsGrapheme :: !Bool
  , -- | Whether UAX #29 word boundary flags are needed.
    progNeedsWord :: !Bool
  , -- | Whether UAX #29 sentence boundary flags are needed.
    progNeedsSentence :: !Bool
  , -- | Grapheme-cluster mode: start positions are restricted
    -- to grapheme boundaries.
    progGraphemeMode :: !Bool
  , -- | Whether the DFA search layer may be used.
    progDFA :: !Bool
  , -- | Program counter of the 'IMatch' instruction.
    progMatchPc :: !Int
  , -- | Counter instructions' repetition data, indexed by
    -- the operand of 'ICount'.
    progCounters :: !(V.Vector CounterInfo)
  , -- | First configuration id of each counter's
    -- configurations, offset from 'programSize'.
    progCounterOffsets :: !(VU.Vector Int)
  , -- | Program counter of every thread configuration:
    -- configuration @c < programSize@ is instruction @c@;
    -- higher configurations are counter counts.
    progConfigPc :: !(VU.Vector Int)
  , -- | Counter count of every configuration (@-1@ for
    -- plain instructions; for unbounded counters the count
    -- is clamped at the minimum, per 'counterSlots').
    progConfigCount :: !(VU.Vector Int)
  , -- | Packed per-program-counter counter data for the
    -- VM hot path (indexed by program counter; meaningful
    -- only at 'ICount' instructions): first configuration
    -- id, minimum, maximum, greed flag (0/1), atom kind
    -- (0 = character, 1 = class), and atom value (code
    -- point or class index).
    progCounterBaseByPc :: !(VU.Vector Int)
  , progCounterMinByPc :: !(VU.Vector Int)
  , progCounterMaxByPc :: !(VU.Vector Int)
  , progCounterGreedyByPc :: !(VU.Vector Int)
  , progCounterKindByPc :: !(VU.Vector Int)
  , progCounterValByPc :: !(VU.Vector Int)
  }
  deriving (Show)

-- | Number of instructions in the program.
programSize :: Program -> Int
programSize = VU.length . progInsts

-- | Number of thread configurations: instructions plus
-- counter configurations. Work per stream code point is
-- bounded by this count, and auxiliary space by a
-- constant multiple of it.
programConfigCount :: Program -> Int
programConfigCount = VU.length . progConfigPc
