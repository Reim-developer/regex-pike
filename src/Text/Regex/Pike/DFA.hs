-- | Lazy DFA search layer.
--
-- Search workloads (find the leftmost match) run on a lazy
-- DFA in the style of RE2: a forward DFA over alphabet
-- equivalence classes finds the match end, a reverse DFA
-- finds the leftmost start, and the Pike VM then runs
-- anchored at that start to produce captures. The forward
-- DFA mirrors the Pike VM's thread list exactly (priority
-- order, match cut, start injection at candidate
-- positions), so its match end is the Pike VM's match end;
-- the anchored run is verified against the DFA end and any
-- disagreement falls back to a plain Pike search.
--
-- Alphabet classes partition the scalar values so that
-- every consuming instruction and every word-status test is
-- constant on a class. Transition keys include the
-- assertion context at the target position (neighbour word
-- status, line terminators, boundary flags, and the
-- candidate bit), which is everything epsilon closure can
-- observe. State and transition caches are threaded through
-- the 'DFAEnv' so repeated searches share them.
--
-- The DFA gives up (and the caller falls back to the Pike
-- VM) when the state or transition budget is exceeded, so
-- worst-case behaviour stays $O((m+C)n')$. Counter
-- instructions appear in forward states as count
-- intervals merged by hull: match ends and extendability
-- depend only on the interval endpoints, so the hull is
-- exact for end-finding; the anchored Pike run remains
-- the authority on captures and on the exact end.
{-# LANGUAGE CPP #-}
module Text.Regex.Pike.DFA
  ( DFAEnv
  , mkDFAEnv
  , searchWithDFA
  , dfaWork
  , dfaSteps
  , dfaCacheWork
  , dfaFwdStateCount
  , dfaRevStateCount
  , dfaFwdTransitionCount
  , dfaRevTransitionCount
  , dfaPointCount
  ) where

import Control.Monad.ST (ST)
import Control.Monad.State.Strict (State, get, modify', runState)
import Data.Bits (shiftL, testBit, xor, (.|.))
import qualified Data.IntMap.Strict as IntMap
import Data.List (sort)
#if !MIN_VERSION_base(4,20,0)
import Data.List (foldl')
#endif
import qualified Data.IntSet as IntSet
import qualified Data.Map.Strict as Map
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as VU
import Data.Word (Word32)

import Text.Regex.Pike.AST (AssertKind (..))
import Text.Regex.Pike.Prefilter
  ( findCandidate
  , isCandidateAt
  )
import Text.Regex.Pike.Program
import Text.Regex.Pike.Stream
import Text.Regex.Pike.Unicode.Posix (isWordChar, isWordCharAscii)
import Text.Regex.Pike.Unicode.Ranges (mkRanges, rangesPairs)
import Text.Regex.Pike.Unicode.Tables.Core (wordCharRanges)
import Text.Regex.Pike.VM
  ( AssertCtx (..)
  , SearchMode (..)
  , VMResult (..)
  , VMWorkspace
  , evalAssert
  , runVMWith
  )

-- | A DFA state identifier. Distinct from program
-- counters and stream positions at the type level, so the
-- three cannot be confused.
newtype StateId = StateId Int
  deriving (Eq, Ord, Show)

-- | DFA caches and precomputed program data. Thread one
-- environment through repeated searches on the same program
-- to share the caches.
data DFAEnv = DFAEnv
  { envProg :: !Program
  , envPoints :: !(VU.Vector Int)
  , envReps :: !(VU.Vector Word32)
  , -- | Alphabet class of each ASCII code point: the hot
    -- path of 'classOf' is one unboxed lookup.
    envAsciiClass :: !(VU.Vector Int)
  , envPreds :: !(V.Vector [(Int, Maybe AssertKind)])
  , envConsumingByTarget :: !(Map.Map Int [Int])
  , envCounterExits :: !(Map.Map Int [Int])
  , envLive :: !IntSet.IntSet
  , envBitMask :: !Int
  , envFwdStates :: !(IntMap.IntMap [(FwdState, StateId)])
  , envFwdCount :: !Int
  , envFwdById :: !(IntMap.IntMap ([FwdConfig], Bool, Bool))
  , envFwdCache :: !(IntMap.IntMap (StateId, Bool, Bool, Bool, Bool))
  , envFwdCacheSize :: !Int
  , envFwdStart :: !(IntMap.IntMap StateId)
  , envRevStates :: !(IntMap.IntMap [(RevState, StateId)])
  , envRevCount :: !Int
  , envRevById :: !(IntMap.IntMap RevState)
  , envRevCache :: !(IntMap.IntMap (StateId, Bool, Bool))
  , envRevCacheSize :: !Int
  , envRevStart :: !(IntMap.IntMap StateId)
  , envWork :: !Int
  , -- | Transition steps taken (cache hits and misses).
    envSteps :: !Int
  , -- | Cache entries examined by transition-cache size
    -- queries. A maintained cardinality examines one
    -- value; computing the size by traversal examines
    -- every entry.
    envCacheWork :: !Int
  }

maxStates, maxTransitions, maxWork :: Int
maxStates = 250000
maxTransitions = 800000

-- Total epsilon-closure work (pc visits) the DFA layer
-- will spend before falling back to the Pike VM. State and
-- transition counts alone do not bound construction cost
-- when states hold thousands of pcs (counted repetitions
-- expanded over a long text), so work is budgeted
-- directly.
maxWork = 4000000

-- | Build a DFA environment for a program.
mkDFAEnv :: Program -> DFAEnv
mkDFAEnv prog =
  DFAEnv
    { envProg = prog
    , envPoints = points
    , envReps = reps
    , envAsciiClass =
        VU.generate 128 (classIndexOf points . fromIntegral)
    , envPreds = preds
    , envConsumingByTarget = consumingByTarget prog
    , envCounterExits = cexits
    , envLive = livePcs prog preds (consumingByTarget prog) cexits
    , envBitMask = observableBits prog
    , envFwdStates = IntMap.empty
    , envFwdCount = 0
    , envFwdById = IntMap.empty
    , envFwdCache = IntMap.empty
    , envFwdCacheSize = 0
    , envFwdStart = IntMap.empty
    , envRevStates = IntMap.empty
    , envRevCount = 0
    , envRevById = IntMap.empty
    , envRevCache = IntMap.empty
    , envRevCacheSize = 0
    , envRevStart = IntMap.empty
    , envWork = 0
    , envSteps = 0
    , envCacheWork = 0
    }
  where
    points = VU.fromList (partitionPoints prog)
    reps =
      VU.fromList
        [ fromIntegral (VU.unsafeIndex points i)
        | i <- [0 .. VU.length points - 2]
        ]
    preds = epsilonPreds prog
    cexits = counterExitsOf prog

-- Counter pcs grouped by the pc their exit reaches
-- (the instruction after the counter), so reverse
-- closure and liveness can find the counters whose
-- continuation is present without rescanning the
-- program on every transition.
counterExitsOf :: Program -> Map.Map Int [Int]
counterExitsOf prog =
  Map.fromListWith
    (++)
    [ (pc + 1, [pc])
    | pc <- [0 .. programSize prog - 1]
    , Just _ <- [counterInfoAt prog pc]
    ]

partitionPoints :: Program -> [Int]
partitionPoints prog =
  dedupSorted
    ( [0, 0x110000, 0xD800, 0xE000, 10, 11, 13, 14]
        ++ concatMap instPoints (VU.toList (progInsts prog))
        ++ rangePoints (rangesPairs wordRangesAll)
    )
  where
    instPoints w = case decodeInst w of
      IChar c -> [fromIntegral c, fromIntegral c + 1]
      IClass idx ->
        rangePoints
          ( zip
              (VU.toList (clStarts (V.unsafeIndex (progClasses prog) idx)))
              (VU.toList (clEnds (V.unsafeIndex (progClasses prog) idx)))
          )
      IDispatch idx ->
        concatMap
          ( \(cl, _, _) ->
              rangePoints
                ( zip
                    (VU.toList (clStarts cl))
                    (VU.toList (clEnds cl))
                )
          )
          (V.toList (dspEntries (V.unsafeIndex (progDispatches prog) idx)))
      ICount idx ->
        case cntKind (V.unsafeIndex (progCounters prog) idx) of
          CounterChar c -> [fromIntegral c, fromIntegral c + 1]
          CounterClass ci ->
            rangePoints
              ( zip
                  (VU.toList (clStarts (V.unsafeIndex (progClasses prog) ci)))
                  (VU.toList (clEnds (V.unsafeIndex (progClasses prog) ci)))
              )
      _ -> []
    rangePoints rs =
      concatMap
        (\(lo, hi) -> [fromIntegral lo, fromIntegral hi + 1])
        rs
    wordRangesAll =
      mkRanges
        ([(48, 57), (65, 90), (95, 95), (97, 122)] ++ wordCharRanges)

dedupSorted :: [Int] -> [Int]
dedupSorted = dedup . sort
  where
    dedup (x : y : rest)
      | x == y = dedup (y : rest)
      | otherwise = x : dedup (y : rest)
    dedup xs = xs

epsilonPreds :: Program -> V.Vector [(Int, Maybe AssertKind)]
epsilonPreds prog =
  V.fromList
    [ Map.findWithDefault [] pc table
    | pc <- [0 .. programSize prog - 1]
    ]
  where
    table =
      Map.fromListWith
        (++)
        ( concat
            [ case decodeInst (VU.unsafeIndex (progInsts prog) pc) of
                ISplit x y -> [(x, [(pc, Nothing)]), (y, [(pc, Nothing)])]
                IJmp x -> [(x, [(pc, Nothing)])]
                ISave _ -> [(pc + 1, [(pc, Nothing)])]
                IAssert k -> [(pc + 1, [(pc, Just k)])]
                _ -> []
            | pc <- [0 .. programSize prog - 1]
            ]
        )

classOf :: DFAEnv -> Word32 -> Int
classOf env cp
  | cp < 128 = VU.unsafeIndex (envAsciiClass env) (fromIntegral cp)
  | otherwise = classIndexOf (envPoints env) cp

classIndexOf :: VU.Vector Int -> Word32 -> Int
classIndexOf points cp = search 0 (VU.length points - 1)
  where
    target = fromIntegral cp :: Int
    search lo hi
      | lo >= hi = max 0 (lo - 1)
      | otherwise =
          let mid = (lo + hi) `div` 2
           in if VU.unsafeIndex points mid <= target
                then search (mid + 1) hi
                else search lo mid

classRep :: DFAEnv -> Int -> Word32
classRep env idx = VU.unsafeIndex (envReps env) idx

consumingMatches :: Program -> Int -> Word32 -> Bool
consumingMatches prog pc rep = case decodeInst (VU.unsafeIndex (progInsts prog) pc) of
  IChar c -> rep == c
  IAny dotAll crlf ->
    dotAll || (rep /= 10 && (not crlf || rep /= 13))
  IClass idx -> classMember (V.unsafeIndex (progClasses prog) idx) rep
  IDispatch idx ->
    any
      (\(cl, _, _) -> classMember cl rep)
      (V.toList (dspEntries (V.unsafeIndex (progDispatches prog) idx)))
  ICount _ -> counterMatchesRep prog pc rep
  _ -> False

-- | The counter at a program counter, when it is one.
counterInfoAt :: Program -> Int -> Maybe (Int, CounterInfo)
counterInfoAt prog pc =
  case decodeInst (VU.unsafeIndex (progInsts prog) pc) of
    ICount idx -> Just (idx, V.unsafeIndex (progCounters prog) idx)
    _ -> Nothing

counterMatchesRep :: Program -> Int -> Word32 -> Bool
counterMatchesRep prog pc rep = case counterInfoAt prog pc of
  Just (_, info) -> case cntKind info of
    CounterChar c -> rep == c
    CounterClass ci -> classMember (V.unsafeIndex (progClasses prog) ci) rep
  Nothing -> False

-- | Clamp a count interval for an unbounded counter at
-- its minimum: counts at or above the minimum have
-- identical futures.
clampCountInterval :: CounterInfo -> (Int, Int) -> (Int, Int)
clampCountInterval info (lo, hi)
  | cntMax info == maxBound =
      (min lo (cntMin info), min hi (cntMin info))
  | otherwise = (lo, hi)

-- | The pc a consuming instruction advances to on a code
-- point, when it consumes it. A dispatch advances to the
-- target of the first entry whose guard holds under the
-- assertion context and whose ranges contain the code
-- point, mirroring the Pike VM exactly.
consumingTarget ::
  Program -> AssertCtx -> Int -> Word32 -> Maybe Int
consumingTarget prog ctx pc rep =
  case decodeInst (VU.unsafeIndex (progInsts prog) pc) of
    IDispatch idx ->
      dispatchTarget
        (V.unsafeIndex (progDispatches prog) idx)
        (\k -> evalAssert k ctx)
        rep
    _
      | consumingMatches prog pc rep -> Just (pc + 1)
      | otherwise -> Nothing

isConsuming :: Program -> Int -> Bool
isConsuming prog pc = case decodeInst (VU.unsafeIndex (progInsts prog) pc) of
  IChar _ -> True
  IAny _ _ -> True
  IClass _ -> True
  IDispatch _ -> True
  ICount _ -> True
  _ -> False

-- ---------------------------------------------------------- assertion contexts

-- Context bits: 0 prev word (Unicode), 1 prev word (ASCII),
-- 2 next word (Unicode), 3 next word (ASCII), 4 prev is LF,
-- 5 prev is CR, 6 next is LF, 7 next is CR, 8 at start,
-- 9 at end, 10 original boundary, 11 grapheme boundary,
-- 12 word boundary (UAX #29), 13 sentence boundary,
-- 14 candidate start, 15 canonical boundary, 16 unit
-- boundary.
--
-- Only bits some assertion in the program can observe are
-- computed; the rest stay zero. Word status in particular
-- costs a range search per neighbour, and most programs
-- contain no word assertion. Bit 14 is always observable:
-- start injection depends on it.
observableBits :: Program -> Int
observableBits prog =
  foldl' (.|.) (1 `shiftL` 14) (map assertBits kinds)
  where
    kinds =
      [ k
      | pc <- [0 .. programSize prog - 1]
      , k <- case decodeInst (VU.unsafeIndex (progInsts prog) pc) of
          IAssert k -> [k]
          IDispatch idx ->
            [ g
            | (_, Just g, _) <-
                V.toList (dspEntries (V.unsafeIndex (progDispatches prog) idx))
            ]
          _ -> []
      ]
    assertBits k = case k of
      AStartText -> bit 8
      AEndText -> bit 9
      AStartLine _ -> bits [4, 5, 6, 8]
      AEndLine _ -> bits [5, 6, 7, 9]
      AWordBoundary uni -> wordBits uni
      ANotWordBoundary uni -> wordBits uni
      AWordStart uni -> wordBits uni
      AWordEnd uni -> wordBits uni
      AWordStartHalf uni -> wordBits uni
      AWordEndHalf uni -> wordBits uni
      AOrigBoundary -> bit 10
      ANotOrigBoundary -> bit 10
      ACanonicalBoundary -> bit 15
      ANotCanonicalBoundary -> bit 15
      AUnitBoundary -> bit 16
      ANotUnitBoundary -> bit 16
      AGraphemeBoundary -> bit 11
      ANotGraphemeBoundary -> bit 11
      AWordBoundaryUax -> bit 12
      ANotWordBoundaryUax -> bit 12
      ASentenceBoundary -> bit 13
      ANotSentenceBoundary -> bit 13
    wordBits uni = if uni then bits [0, 2] else bits [1, 3]
    bit i = 1 `shiftL` i
    bits = foldl' (.|.) 0 . map bit

ctxBitsAt :: Int -> Stream -> (Int -> Bool) -> Int -> Int
ctxBitsAt mask st candidate pos
  | mask == 1 `shiftL` 14 =
      -- Only the candidate bit is observable (the common
      -- case: no assertion in the program observes the
      -- neighbours or boundaries).
      if candidate pos then 1 `shiftL` 14 else 0
  | otherwise =
      bitIf 0 (wordU prevCp)
    .|. bitIf 1 (wordA prevCp)
    .|. bitIf 2 (wordU nextCp)
    .|. bitIf 3 (wordA nextCp)
    .|. bitIf 4 (prevCp == 10)
    .|. bitIf 5 (prevCp == 13)
    .|. bitIf 6 (nextCp == 10)
    .|. bitIf 7 (nextCp == 13)
    .|. bitIf 8 (pos == 0)
    .|. bitIf 9 (pos >= stLen st)
    .|. bitIf 10 (isOrigBoundary st pos)
    .|. bitIf 11 (isGraphemeBoundary st pos)
    .|. bitIf 12 (isWordBoundaryUax st pos)
    .|. bitIf 13 (isSentenceBoundary st pos)
    .|. bitIf 14 (candidate pos)
    .|. bitIf 15 (isCanonicalBoundary st pos)
    .|. bitIf 16 (isUnitBoundary st pos)
  where
    bitIf i v
      | testBit mask i && v = 1 `shiftL` i
      | otherwise = 0
    prevCp = streamCpInt st (pos - 1)
    nextCp = streamCpInt st pos
    wordU (-1) = False
    wordU cp = isWordChar (fromIntegral cp)
    wordA (-1) = False
    wordA cp = isWordCharAscii (fromIntegral cp)

ctxFromBits :: Int -> AssertCtx
ctxFromBits bits =
  AssertCtx
    { acPrevCp = repCp 0 1 4 5
    , acNextCp = repCp 2 3 6 7
    , acAtStart = testBit bits 8
    , acAtEnd = testBit bits 9
    , acOrigBoundary = testBit bits 10
    , acCanonicalBoundary = testBit bits 15
    , acUnitBoundary = testBit bits 16
    , acGraphemeBoundary = testBit bits 11
    , acWordBoundaryUax = testBit bits 12
    , acSentenceBoundary = testBit bits 13
    }
  where
    -- Representative code points: assertions observe only
    -- word status and LF/CR identity of the neighbours.
    repCp wordU wordA isLf isCr
      | testBit bits isLf = 10
      | testBit bits isCr = 13
      | testBit bits wordA = 97
      | testBit bits wordU = 0x3B1
      | otherwise = 32

candidateOf :: Program -> SearchMode -> Stream -> Int -> Bool
candidateOf prog mode st pos =
  graphemeOk && case mode of
    Anchored -> False
    Unanchored -> isOrigBoundary st pos
    Prefiltered firstSet prefixes _ ->
      isCandidateAt st firstSet prefixes pos
  where
    graphemeOk =
      not (progGraphemeMode prog) || isGraphemeBoundary st pos

-- ---------------------------------------------------------- forward DFA

-- | A forward thread configuration: program counter and,
-- for counter instructions, the interval of counts live
-- at that counter (plain instructions carry @-1, -1@).
-- Counter configurations merge by interval hull: match
-- ends and extendability depend only on the interval
-- endpoints, so the hull is exact for end-finding.
type FwdConfig = (Int, Int, Int)

type FwdState = ([FwdConfig], Bool)

data FwdFrame = FwdVisit !FwdConfig | FwdCommit !FwdConfig

-- | Closure bookkeeping: plain program counters visited,
-- the hull of counts expanded at each counter, and the
-- counters with a committed configuration.
type FwdSeen =
  (IntSet.IntSet, Map.Map Int (Int, Int), IntSet.IntSet)

emptyFwdSeen :: FwdSeen
emptyFwdSeen = (IntSet.empty, Map.empty, IntSet.empty)

-- Epsilon closure in priority order, mirroring the Pike
-- VM's closure. Returns the committed configurations and
-- the seen state.
closureFwd ::
  Program -> AssertCtx -> FwdSeen -> [FwdFrame] -> ([FwdConfig], FwdSeen)
closureFwd prog ctx seen0 frames0 = go frames0 seen0 []
  where
    longest = progLongest prog
    go [] seen acc = (finalize seen (reverse acc), seen)
    go (FwdCommit cfg@(pc, _, _) : stack) seen@(plain, hulls, committed) acc
      | IntSet.member pc committed = go stack seen acc
      | otherwise =
          go stack (plain, hulls, IntSet.insert pc committed) (cfg : acc)
    go (FwdVisit (pc, lo, hi) : stack) seen acc
      | lo >= 0 = arrive pc lo hi stack seen acc
      | otherwise = visit pc stack seen acc
    visit pc stack seen@(plain, hulls, committed) acc
      | IntSet.member pc plain = go stack seen acc
      | otherwise =
          let seen' = (IntSet.insert pc plain, hulls, committed)
           in case decodeInst (VU.unsafeIndex (progInsts prog) pc) of
                IChar _ -> go stack seen' ((pc, -1, -1) : acc)
                IAny _ _ -> go stack seen' ((pc, -1, -1) : acc)
                IClass _ -> go stack seen' ((pc, -1, -1) : acc)
                IDispatch _ -> go stack seen' ((pc, -1, -1) : acc)
                IMatch
                  | longest -> go stack seen' ((pc, -1, -1) : acc)
                  | otherwise ->
                      (finalize seen' (reverse ((pc, -1, -1) : acc)), seen')
                ICount _ -> expand pc 0 0 stack seen' acc
                IJmp x -> go (FwdVisit (x, -1, -1) : stack) seen' acc
                ISplit x y ->
                  go
                    (FwdVisit (x, -1, -1) : FwdVisit (y, -1, -1) : stack)
                    seen'
                    acc
                ISave _ -> go (FwdVisit (pc + 1, -1, -1) : stack) seen' acc
                IAssert k
                  | evalAssert k ctx ->
                      go (FwdVisit (pc + 1, -1, -1) : stack) seen' acc
                  | otherwise -> go stack seen' acc
    arrive pc lo hi stack seen@(plain, hulls, committed) acc =
      case counterInfoAt prog pc of
        Nothing -> go stack seen acc
        Just (_, info) ->
          let plain' =
                if cntMin info == 0 && cntMax info == maxBound
                  then IntSet.insert pc plain
                  else plain
           in expand pc lo hi stack (plain', hulls, committed) acc
    expand pc lo hi stack seen@(plain, hulls, committed) acc =
      case counterInfoAt prog pc of
        Nothing -> go stack seen acc
        Just (_, info) ->
          let prev = Map.lookup pc hulls
              fresh = subtractInterval (lo, hi) prev
           in if null fresh
                then go stack seen acc
                else
                  let hull' = case prev of
                        Nothing -> (lo, hi)
                        Just (plo, phi) -> (min plo lo, max phi hi)
                      prevHi = maybe (-1) snd prev
                      frames =
                        concatMap (expandFrames pc info prevHi) fresh
                   in go
                        (frames ++ stack)
                        (plain, Map.insert pc hull' hulls, committed)
                        acc
    expandFrames pc info prevHi (a, b) =
      let consumeHi =
            if cntMax info == maxBound
              then b
              else min b (cntMax info - 1)
          commitFrame =
            [FwdCommit (pc, a, consumeHi) | a <= consumeHi]
          exitFrame =
            [ FwdVisit (pc + 1, -1, -1)
            | b >= cntMin info && prevHi < cntMin info
            ]
       in if cntGreedy info
            then commitFrame ++ exitFrame
            else exitFrame ++ commitFrame
    subtractInterval (lo, hi) Nothing = [(lo, hi)]
    subtractInterval (lo, hi) (Just (plo, phi)) =
      [(lo, min hi (plo - 1)) | lo < plo]
        ++ [(max lo (phi + 1), hi) | hi > phi]
    finalize (_, hulls, _) cfgs =
      [ case cfg of
          (_, -1, -1) -> cfg
          (pc, _, _) -> case (counterInfoAt prog pc, Map.lookup pc hulls) of
            (Just (_, info), Just (elo, ehi)) ->
              ( pc
              , elo
              , if cntMax info == maxBound
                  then ehi
                  else min ehi (cntMax info - 1)
              )
            _ -> cfg
      | cfg <- cfgs
      ]

-- Transition cache key: state, alphabet class, and context
-- bits packed into one Int for IntMap lookup. Context bits
-- occupy 17 bits; the class count bounds the middle field.
transitionKey :: DFAEnv -> StateId -> Int -> Int -> Int
transitionKey env (StateId sid) classIdx bits =
  (sid * VU.length (envReps env) + classIdx) * 131072 + bits

-- The cache value carries the target state's match
-- observations (match pc present, matched ever, can
-- extend, configuration set empty) so a run step needs
-- one lookup, not two. Cache cardinalities are tracked
-- in the environment: IntMap.size traverses the whole
-- cache, which made building many transitions quadratic.

-- | Forward transition-cache cardinality and the number
-- of cache entries examined to determine it: reading the
-- maintained cardinality examines one value, where
-- computing the size by traversal would examine every
-- entry.
fwdCacheSize :: DFAEnv -> (Int, Int)
fwdCacheSize env = (envFwdCacheSize env, 1)

-- | Reverse transition-cache cardinality and entries
-- examined, as 'fwdCacheSize'.
revCacheSize :: DFAEnv -> (Int, Int)
revCacheSize env = (envRevCacheSize env, 1)

fwdTransition ::
  StateId ->
  Int ->
  Int ->
  State DFAEnv (Maybe (StateId, Bool, Bool, Bool, Bool))
fwdTransition sid classIdx bits = do
  env <- get
  let key = transitionKey env sid classIdx bits
  modify' (\e -> e {envSteps = envSteps e + 1})
  case IntMap.lookup key (envFwdCache env) of
    Just target -> pure (Just target)
    Nothing -> do
      let (cacheSize, examined) = fwdCacheSize env
      modify' (\e -> e {envCacheWork = envCacheWork e + examined})
      if cacheSize >= maxTransitions || envWork env >= maxWork
        then pure Nothing
        else do
          (configs, matched, _) <- fwdStateById sid
          let targetState =
                computeFwd (envProg env) env (configs, matched) classIdx bits
              work = length configs + length (fst targetState)
          targetId <- fwdStateId targetState
          case targetId of
            Nothing -> do
              modify' (\e -> e {envWork = envWork e + work})
              pure Nothing
            Just tid -> do
              (tconfigs, tmatched, tcanExtend) <- fwdStateById tid
              let entry =
                    ( tid
                    , any
                        (\(pc, _, _) -> pc == progMatchPc (envProg env))
                        tconfigs
                    , tmatched
                    , tcanExtend
                    , null tconfigs
                    )
              modify'
                ( \e ->
                    e
                      { envWork = envWork e + work
                      , envFwdCache =
                          IntMap.insert key entry (envFwdCache e)
                      , envFwdCacheSize = envFwdCacheSize e + 1
                      }
                )
              pure (Just entry)

-- States are keyed by hash buckets: comparing pc lists
-- or sets lexicographically on every lookup dominates
-- search time for programs whose DFA states hold
-- thousands of pcs. The bucket map is an IntMap keyed
-- by the hash itself; bucket members are distinguished
-- by full state equality.
hashConfigs :: [FwdConfig] -> Int
hashConfigs =
  foldl'
    ( \h (pc, lo, hi) ->
        ((h * 1099511628211) `xor` pc) * 31 `xor` (lo * 131 + hi)
    )
    1469598103934665603

fwdKey :: FwdState -> Int
fwdKey (configs, matched) =
  (hashConfigs configs * 31 + length configs)
    `xor` if matched then 1 else 0

fwdStateId :: FwdState -> State DFAEnv (Maybe StateId)
fwdStateId state@(configs, matched) = do
  env <- get
  case IntMap.lookup (fwdKey state) (envFwdStates env) >>= lookup state of
    Just i -> pure (Just i)
    Nothing
      | envFwdCount env >= maxStates -> pure Nothing
      | otherwise -> do
          let i = StateId (envFwdCount env)
              -- Whether a live consuming configuration
              -- remains that could extend a match; computed
              -- once per state, not once per step.
              canExtend =
                any
                  ( \(pc, lo, _) ->
                      IntSet.member pc (envLive env)
                        && (isConsuming (envProg env) pc || lo >= 0)
                  )
                  configs
          modify'
            ( \e ->
                e
                  { envFwdStates =
                      IntMap.insertWith (++) (fwdKey state) [(state, i)] (envFwdStates e)
                  , envFwdCount = envFwdCount e + 1
                  , envFwdById =
                      IntMap.insert
                        (envFwdCount env)
                        (configs, matched, canExtend)
                        (envFwdById e)
                  }
            )
          pure (Just i)

fwdStateById :: StateId -> State DFAEnv ([FwdConfig], Bool, Bool)
fwdStateById (StateId i) = do
  env <- get
  pure (IntMap.findWithDefault ([], False, False) i (envFwdById env))

computeFwd :: Program -> DFAEnv -> FwdState -> Int -> Int -> FwdState
computeFwd prog env (configs, matchedEver) classIdx bits =
  let rep = classRep env classIdx
      ctx = ctxFromBits bits
      raw =
        [ frame
        | cfg <- configs
        , Just frame <- [advanceConfig cfg]
        ]
      advanceConfig (pc, lo, hi)
        | lo < 0 =
            FwdVisit . (\t -> (t, -1, -1)) <$> consumingTarget prog ctx pc rep
        | counterMatchesRep prog pc rep =
            case counterInfoAt prog pc of
              Just (_, info) ->
                let (lo', hi') = clampCountInterval info (lo + 1, hi + 1)
                 in Just (FwdVisit (pc, lo', hi'))
              Nothing -> Nothing
        | otherwise = Nothing
      (closed, seen) = closureFwd prog ctx emptyFwdSeen raw
      hasMatch cfgs = any (\(pc, _, _) -> pc == progMatchPc prog) cfgs
      matchedNow = hasMatch closed
      closed'
        | not (matchedEver || matchedNow) && testBit bits 14 =
            let (extra, _) =
                  closureFwd prog ctx seen [FwdVisit (0, -1, -1)]
             in closed ++ extra
        | otherwise = closed
      matched' = matchedEver || matchedNow || hasMatch closed'
   in (closed', matched')

-- Forward run: the match end, when one exists. 'Nothing'
-- (outer) means the DFA budget was exceeded.
fwdRun ::
  Stream -> Int -> SearchMode -> State DFAEnv (Maybe (Maybe Int))
fwdRun st startPos mode = do
  env <- get
  let prog = envProg env
      candidate = candidateOf prog mode st
      bits0 = ctxBitsAt (envBitMask env) st candidate startPos
  startId <- startStateFor candidate bits0 startPos
  case startId of
    Nothing -> pure Nothing
    Just sid0 -> do
      (configs0, matched0, _) <- fwdStateById sid0
      let end0 =
            if any (\(pc, _, _) -> pc == progMatchPc prog) configs0
              then Just startPos
              else Nothing
      go candidate sid0 startPos end0 (null configs0) matched0
  where
    -- The initial closure depends only on the context
    -- bits; caching its state id keeps repeated searches
    -- (findAll) from re-walking the program's epsilon
    -- graph per match.
    startStateFor candidate bits pos = do
      env <- get
      case IntMap.lookup bits (envFwdStart env) of
        Just cached -> pure (Just cached)
        Nothing -> do
          let prog = envProg env
              ctx = ctxFromBits bits
              (closed, _) =
                closureFwd
                  prog
                  ctx
                  emptyFwdSeen
                  [FwdVisit (0, -1, -1) | candidate pos]
              fresh =
                ( closed
                , any (\(pc, _, _) -> pc == progMatchPc prog) closed
                )
          mid <- fwdStateId fresh
          case mid of
            Just i ->
              modify'
                (\e -> e {envFwdStart = IntMap.insert bits i (envFwdStart e)})
            Nothing -> pure ()
          pure mid
    go candidate sid pos endSoFar stateNull stateMatched
      | pos >= stLen st = pure (Just endSoFar)
      | stateNull && not stateMatched = case mode of
          Prefiltered {} -> do
            env <- get
            case nextCandidate (envProg env) pos of
              Nothing -> pure (Just endSoFar)
              Just cand -> do
                let bits = ctxBitsAt (envBitMask env) st candidate cand
                msid <- startStateFor candidate bits cand
                case msid of
                  Nothing -> pure Nothing
                  Just sid' -> do
                    (configs', matched', _) <- fwdStateById sid'
                    go candidate sid' cand endSoFar (null configs') matched'
          -- An empty state in unanchored mode only means
          -- no thread can start under this position's
          -- assertion context; stepping lets computeFwd
          -- inject the start thread at the next position,
          -- whose context may admit it.
          _ -> step candidate sid pos endSoFar
      | otherwise = step candidate sid pos endSoFar
    -- With no live threads and no match yet, positions
    -- before the next candidate cannot change the state
    -- in prefiltered mode: consuming from the empty state
    -- stays empty and start injection happens only at
    -- candidates. Jump straight to the next candidate.
    nextCandidate prog pos = case mode of
      Prefiltered firstSet prefixes lit ->
        findCandidate
          st
          firstSet
          prefixes
          lit
          (\p -> not (progGraphemeMode prog) || isGraphemeBoundary st p)
          (pos + 1)
          (stLen st)
      _ -> Nothing
    step candidate sid pos endSoFar = do
      env <- get
      let classIdx = classOf env (streamCpOrZero pos)
          bits = ctxBitsAt (envBitMask env) st candidate (pos + 1)
      target <- fwdTransition sid classIdx bits
      case target of
        Nothing -> pure Nothing
        Just (tid, hasMatch, matched', canExtend, nullConfigs) -> do
          let end' =
                if hasMatch
                  then Just (pos + 1)
                  else endSoFar
          -- After a match, new starts are no longer
          -- injected, so the run can stop when no live
          -- consuming pc remains to extend it.
          if matched' && not canExtend
            then pure (Just end')
            else go candidate tid (pos + 1) end' nullConfigs matched'
    streamCpOrZero pos = case streamCpAt st pos of
      Just cp -> cp
      Nothing -> 0

-- ---------------------------------------------------------- reverse DFA

-- | A reverse state: plain pcs reachable backwards, and
-- per counter pc the interval of counts reachable
-- backwards. A counter entry is present when its
-- interval contains zero.
type RevState = (IntSet.IntSet, Map.Map Int (Int, Int))

revEntryPresent :: RevState -> Int -> Bool
revEntryPresent (normal, intervals) pc =
  IntSet.member pc normal
    || maybe False (\(lo, _) -> lo == 0) (Map.lookup pc intervals)

revStateSize :: RevState -> Int
revStateSize (normal, intervals) =
  IntSet.size normal + Map.size intervals

revStateEmpty :: RevState -> Bool
revStateEmpty (normal, intervals) =
  IntSet.null normal && Map.null intervals

revKey :: RevState -> Int
revKey state@(normal, intervals) =
  Map.foldlWithKey'
    ( \h pc (lo, hi) ->
        ((h * 1099511628211) `xor` pc) * 31 `xor` (lo * 131 + hi)
    )
    ( IntSet.foldl'
        (\h pc -> (h * 1099511628211) `xor` pc)
        1469598103934665603
        normal
    )
    intervals
    * 31
    + revStateSize state

data RevItem = RevPlain !Int | RevCounterEntry !Int

reverseClosure ::
  Program ->
  V.Vector [(Int, Maybe AssertKind)] ->
  Map.Map Int [Int] ->
  AssertCtx ->
  RevState ->
  RevState
reverseClosure prog preds counterExits ctx (normal0, intervals0) =
  go initial normal0 intervals0
  where
    initial =
      [RevPlain pc | pc <- IntSet.toList normal0]
        ++ [ RevCounterEntry pc
           | (pc, (lo, _)) <- Map.toList intervals0
           , lo == 0
           ]
    go [] normal intervals = (normal, intervals)
    go (item : rest) normal intervals =
      let pc = case item of
            RevPlain p -> p
            RevCounterEntry p -> p
          (rest1, normal1, intervals1) =
            foldl'
              addPred
              (rest, normal, intervals)
              (V.unsafeIndex preds pc)
          (rest2, normal2, intervals2) =
            foldl'
              addExit
              (rest1, normal1, intervals1)
              (Map.findWithDefault [] pc counterExits)
       in go rest2 normal2 intervals2
      where
        addPred acc (p, mAssert)
          | maybe True (\k -> evalAssert k ctx) mAssert = addPresent acc p
          | otherwise = acc
        addExit acc cpc = case counterInfoAt prog cpc of
          Just (_, info) ->
            addInterval
              acc
              cpc
              ( cntMin info
              , if cntMax info == maxBound
                  then cntMin info
                  else cntMax info
              )
          Nothing -> acc
    addPresent (rest, normal, intervals) p =
      case counterInfoAt prog p of
        Just _ -> addInterval (rest, normal, intervals) p (0, 0)
        Nothing
          | IntSet.member p normal -> (rest, normal, intervals)
          | otherwise ->
              (RevPlain p : rest, IntSet.insert p normal, intervals)
    addInterval (rest, normal, intervals) pc (a, b) =
      case Map.lookup pc intervals of
        Just (lo, hi)
          | lo <= a && b <= hi -> (rest, normal, intervals)
          | otherwise ->
              let merged = (min lo a, max hi b)
                  entryNew = fst merged == 0 && lo /= 0
               in ( if entryNew then RevCounterEntry pc : rest else rest
                  , normal
                  , Map.insert pc merged intervals
                  )
        Nothing ->
          ( if a == 0 then RevCounterEntry pc : rest else rest
          , normal
          , Map.insert pc (a, b) intervals
          )

-- The cache value carries the observations a reverse
-- step makes: whether the target state has pc 0 present
-- and whether it is empty. An empty reverse state stays
-- empty under every further reverse step (no present pc
-- has predecessors to seed), so the reverse run stops
-- as soon as it reaches one.
revTransition ::
  StateId -> Int -> Int -> State DFAEnv (Maybe (StateId, Bool, Bool))
revTransition sid classIdx bits = do
  env <- get
  let key = transitionKey env sid classIdx bits
  modify' (\e -> e {envSteps = envSteps e + 1})
  case IntMap.lookup key (envRevCache env) of
    Just target -> pure (Just target)
    Nothing -> do
      let (cacheSize, examined) = revCacheSize env
      modify' (\e -> e {envCacheWork = envCacheWork e + examined})
      if cacheSize >= maxTransitions || envWork env >= maxWork
        then pure Nothing
        else do
          state <- revStateById sid
          let targetState = computeRev env state classIdx bits
              work = revStateSize state + revStateSize targetState
          targetId <- revStateId targetState
          case targetId of
            Nothing -> do
              modify' (\e -> e {envWork = envWork e + work})
              pure Nothing
            Just tid -> do
              let entry =
                    ( tid
                    , revEntryPresent targetState 0
                    , revStateEmpty targetState
                    )
              modify'
                ( \e ->
                    e
                      { envWork = envWork e + work
                      , envRevCache =
                          IntMap.insert key entry (envRevCache e)
                      , envRevCacheSize = envRevCacheSize e + 1
                      }
                )
              pure (Just entry)

revStateId :: RevState -> State DFAEnv (Maybe StateId)
revStateId state = do
  env <- get
  case IntMap.lookup (revKey state) (envRevStates env) >>= lookup state of
    Just i -> pure (Just i)
    Nothing
      | envRevCount env >= maxStates -> pure Nothing
      | otherwise -> do
          let i = StateId (envRevCount env)
          modify'
            ( \e ->
                e
                  { envRevStates =
                      IntMap.insertWith (++) (revKey state) [(state, i)] (envRevStates e)
                  , envRevCount = envRevCount e + 1
                  , envRevById =
                      IntMap.insert (envRevCount env) state (envRevById e)
                  }
            )
          pure (Just i)

revStateById :: StateId -> State DFAEnv RevState
revStateById (StateId i) = do
  env <- get
  pure (IntMap.findWithDefault (IntSet.empty, Map.empty) i (envRevById env))

-- Pcs from which the match pc is reachable through epsilon
-- or consuming steps. Once a forward run has matched, it
-- can stop as soon as no live consuming pc remains: later
-- starts are no longer injected, so no thread can extend
-- the match.
livePcs ::
  Program ->
  V.Vector [(Int, Maybe AssertKind)] ->
  Map.Map Int [Int] ->
  Map.Map Int [Int] ->
  IntSet.IntSet
livePcs prog preds byTarget counterExits =
  go [progMatchPc prog] (IntSet.singleton (progMatchPc prog))
  where
    -- Counter exits reach the continuation, so a counter
    -- pc is live when its continuation is.
    go [] acc = acc
    go (pc : rest) acc =
      let new =
            [ p
            | p <-
                map fst (V.unsafeIndex preds pc)
                  ++ Map.findWithDefault [] pc byTarget
                  ++ Map.findWithDefault [] pc counterExits
            , not (IntSet.member p acc)
            ]
       in go (new ++ rest) (foldr IntSet.insert acc new)

-- Consuming pcs grouped by every pc they can advance to,
-- so a reverse step inspects only predecessors of the
-- current state set instead of scanning the whole program.
-- A dispatch advances to one of its entry targets, so it
-- is grouped under each of them.
consumingByTarget :: Program -> Map.Map Int [Int]
consumingByTarget prog =
  Map.fromListWith
    (++)
    [ (target, [pc])
    | pc <- [0 .. programSize prog - 1]
    , target <- targetsOf pc
    ]
  where
    targetsOf pc =
      case decodeInst (VU.unsafeIndex (progInsts prog) pc) of
        ICount _ -> [pc]
        IDispatch idx ->
          [ t
          | (_, _, t) <-
              V.toList
                (dspEntries (V.unsafeIndex (progDispatches prog) idx))
          ]
        _
          | isConsuming prog pc -> [pc + 1]
          | otherwise -> []

computeRev :: DFAEnv -> RevState -> Int -> Int -> RevState
computeRev env (normalNext, intervalsNext) classIdx bits =
  let prog = envProg env
      rep = classRep env classIdx
      ctx = ctxFromBits bits
      presentTargets =
        IntSet.toList normalNext
          ++ [ pc
             | (pc, (lo, _)) <- Map.toList intervalsNext
             , lo == 0
             , not (IntSet.member pc normalNext)
             ]
      seeds =
        IntSet.fromList
          [ pc
          | target <- presentTargets
          , pc <- Map.findWithDefault [] target (envConsumingByTarget env)
          , consumingTarget prog ctx pc rep == Just target
          ]
      counterSeeds =
        Map.fromList
          [ (pc, shifted)
          | (pc, (lo, hi)) <- Map.toList intervalsNext
          , Just (_, info) <- [counterInfoAt prog pc]
          , counterMatchesRep prog pc rep
          , let shifted = shiftBack info lo hi
          , fst shifted <= snd shifted
          ]
      shiftBack info lo hi
        | cntMax info == maxBound =
            ( max 0 (lo - 1)
            , if hi >= cntMin info then cntMin info else hi - 1
            )
        | otherwise = (max 0 (lo - 1), min (hi - 1) (cntMax info - 1))
   in reverseClosure prog (envPreds env) (envCounterExits env) ctx (seeds, counterSeeds)

-- Reverse run: the leftmost start reaching the match end.
revRun ::
  Stream -> Int -> Int -> SearchMode -> State DFAEnv (Maybe Int)
revRun st startPos end mode = do
  env <- get
  let prog = envProg env
      candidate = candidateOf prog mode st
      bitsEnd = ctxBitsAt (envBitMask env) st candidate end
  -- The reverse closure of the match pc depends only on
  -- the context bits at the match end; cache its state id
  -- for the same reason as the forward start state.
  startId <- case IntMap.lookup bitsEnd (envRevStart env) of
    Just cached -> pure (Just cached)
    Nothing -> do
      let fresh =
            reverseClosure
              prog
              (envPreds env)
              (envCounterExits env)
              (ctxFromBits bitsEnd)
              (IntSet.singleton (progMatchPc prog), Map.empty)
      mid <- revStateId fresh
      case mid of
        Just i ->
          modify' (\e -> e {envRevStart = IntMap.insert bitsEnd i (envRevStart e)})
        Nothing -> pure ()
      pure mid
  case startId of
    Nothing -> pure Nothing
    Just rid0 -> do
      r0 <- revStateById rid0
      go candidate rid0 end (revEntryPresent r0 0) (revStateEmpty r0) Nothing
  where
    go candidate rid pos hasZero stateEmpty best = do
      env <- get
      let best' =
            if candidate pos && hasZero
              then Just pos
              else best
      if pos <= startPos || stateEmpty
        then pure best'
        else do
          let classIdx = classOf env (streamCpOrZero (pos - 1))
              bits = ctxBitsAt (envBitMask env) st candidate (pos - 1)
          target <- revTransition rid classIdx bits
          case target of
            Nothing -> pure Nothing
            Just (tid, hasZero', empty') ->
              go candidate tid (pos - 1) hasZero' empty' best'
    streamCpOrZero pos = case streamCpAt st pos of
      Just cp -> cp
      Nothing -> 0

-- ---------------------------------------------------------- search

-- | Search with the DFA layer, falling back to the Pike VM
-- when the DFA is disabled, the mode is anchored, the text
-- is short, the DFA budget is exceeded, or verification of
-- the anchored capture run fails. The VM workspace is
-- shared with the caller's other searches.
searchWithDFA ::
  VMWorkspace s ->
  DFAEnv ->
  Program ->
  Stream ->
  Int ->
  SearchMode ->
  Bool ->
  ST s (Maybe VMResult, DFAEnv)
searchWithDFA ws env prog st startPos mode light
  | not (progDFA prog) || isAnchored || stLen st - startPos < 64 = do
      res <- pikeSearch
      pure (res, env)
  | otherwise =
      case runState (fwdRun st startPos mode) env of
        (Nothing, env1) -> do
          res <- pikeSearch
          pure (res, env1)
        (Just Nothing, env1) -> pure (Nothing, env1)
        (Just (Just end), env1) ->
          case runState (revRun st startPos end mode) env1 of
            (Nothing, env2) -> do
              res <- pikeSearch
              pure (res, env2)
            (Just start, env2) -> finish start end env2
  where
    isAnchored = case mode of
      Anchored -> True
      _ -> False
    pikeSearch = runVMWith ws prog st startPos (stLen st) mode light
    finish start end env2
      | light =
          pure
            ( Just
                VMResult
                  { vmrByteCaps = [bytePosAt st start, bytePosAt st end]
                  , vmrCharCaps = [charPosAt st start, charPosAt st end]
                  , vmrStreamCaps = [start, end]
                  , vmrSteps = 0
                  }
            , env2
            )
      | otherwise = do
          anchored <- runVMWith ws prog st start end Anchored False
          case anchored of
            Just res
              | take 2 (vmrStreamCaps res) == [start, end] ->
                  pure (Just res, env2)
            _ -> do
              res <- pikeSearch
              pure (res, env2)

-- ---------------------------------------------------------- counters

-- | Epsilon-closure work (pc visits) spent building DFA
-- transitions in this environment.
dfaWork :: DFAEnv -> Int
dfaWork = envWork

-- | DFA transition steps taken (cache hits and misses).
dfaSteps :: DFAEnv -> Int
dfaSteps = envSteps

-- | Cache entries examined by transition-cache size
-- queries.
dfaCacheWork :: DFAEnv -> Int
dfaCacheWork = envCacheWork

-- | Forward DFA states built.
dfaFwdStateCount :: DFAEnv -> Int
dfaFwdStateCount = envFwdCount

-- | Reverse DFA states built.
dfaRevStateCount :: DFAEnv -> Int
dfaRevStateCount = envRevCount

-- | Forward transitions cached.
dfaFwdTransitionCount :: DFAEnv -> Int
dfaFwdTransitionCount = envFwdCacheSize

-- | Reverse transitions cached.
dfaRevTransitionCount :: DFAEnv -> Int
dfaRevTransitionCount = envRevCacheSize

-- | Alphabet partition points.
dfaPointCount :: DFAEnv -> Int
dfaPointCount = VU.length . envPoints
