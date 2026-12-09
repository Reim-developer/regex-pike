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
-- worst-case behaviour stays $O(mn')$.
{-# LANGUAGE CPP #-}
module Text.Regex.Pike.DFA
  ( DFAEnv
  , mkDFAEnv
  , searchWithDFA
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
  , envLive :: !IntSet.IntSet
  , envBitMask :: !Int
  , envFwdStates :: !(Map.Map (Int, Int) [(([Int], Bool), StateId)])
  , envFwdCount :: !Int
  , envFwdById :: !(IntMap.IntMap ([Int], Bool, Bool))
  , envFwdCache :: !(IntMap.IntMap (StateId, Bool, Bool, Bool))
  , envFwdStart :: !(IntMap.IntMap StateId)
  , envRevStates :: !(Map.Map (Int, Int) [(IntSet.IntSet, StateId)])
  , envRevCount :: !Int
  , envRevById :: !(IntMap.IntMap IntSet.IntSet)
  , envRevCache :: !(IntMap.IntMap (StateId, Bool))
  , envRevStart :: !(IntMap.IntMap StateId)
  , envWork :: !Int
  }

maxStates, maxTransitions, maxWork :: Int
maxStates = 20000
maxTransitions = 200000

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
    , envLive = livePcs prog preds (consumingByTarget prog)
    , envBitMask = observableBits prog
    , envFwdStates = Map.empty
    , envFwdCount = 0
    , envFwdById = IntMap.empty
    , envFwdCache = IntMap.empty
    , envFwdStart = IntMap.empty
    , envRevStates = Map.empty
    , envRevCount = 0
    , envRevById = IntMap.empty
    , envRevCache = IntMap.empty
    , envRevStart = IntMap.empty
    , envWork = 0
    }
  where
    points = VU.fromList (partitionPoints prog)
    reps =
      VU.fromList
        [ fromIntegral (VU.unsafeIndex points i)
        | i <- [0 .. VU.length points - 2]
        ]
    preds = epsilonPreds prog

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
  _ -> False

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

type FwdState = ([Int], Bool)

-- Epsilon closure in priority order, mirroring the Pike
-- VM's closure. Returns the committed pcs and the seen set.
closureFwd ::
  Program -> AssertCtx -> IntSet.IntSet -> [Int] -> ([Int], IntSet.IntSet)
closureFwd prog ctx seen0 raw = go raw seen0 []
  where
    longest = progLongest prog
    go [] seen acc = (reverse acc, seen)
    go (pc : stack) seen acc
      | IntSet.member pc seen = go stack seen acc
      | otherwise =
          let seen' = IntSet.insert pc seen
           in case decodeInst (VU.unsafeIndex (progInsts prog) pc) of
                IChar _ -> go stack seen' (pc : acc)
                IAny _ _ -> go stack seen' (pc : acc)
                IClass _ -> go stack seen' (pc : acc)
                IDispatch _ -> go stack seen' (pc : acc)
                IMatch
                  | longest -> go stack seen' (pc : acc)
                  | otherwise -> (reverse (pc : acc), seen')
                IJmp x -> go (x : stack) seen' acc
                ISplit x y -> go (x : y : stack) seen' acc
                ISave _ -> go (pc + 1 : stack) seen' acc
                IAssert k
                  | evalAssert k ctx -> go (pc + 1 : stack) seen' acc
                  | otherwise -> go stack seen' acc

-- Transition cache key: state, alphabet class, and context
-- bits packed into one Int for IntMap lookup. Context bits
-- occupy 17 bits; the class count bounds the middle field.
transitionKey :: DFAEnv -> StateId -> Int -> Int -> Int
transitionKey env (StateId sid) classIdx bits =
  (sid * VU.length (envReps env) + classIdx) * 131072 + bits

-- The cache value carries the target state's match
-- observations (match pc present, matched ever, can extend)
-- so a run step needs one lookup, not two.
fwdTransition ::
  StateId -> Int -> Int -> State DFAEnv (Maybe (StateId, Bool, Bool, Bool))
fwdTransition sid classIdx bits = do
  env <- get
  let key = transitionKey env sid classIdx bits
  case IntMap.lookup key (envFwdCache env) of
    Just target -> pure (Just target)
    Nothing
      | IntMap.size (envFwdCache env) >= maxTransitions -> pure Nothing
      | envWork env >= maxWork -> pure Nothing
      | otherwise -> do
          (pcs, matched, _) <- fwdStateById sid
          let targetState =
                computeFwd (envProg env) env (pcs, matched) classIdx bits
          modify'
            ( \e ->
                e {envWork = envWork e + length pcs + length (fst targetState)}
            )
          targetId <- fwdStateId targetState
          case targetId of
            Nothing -> pure Nothing
            Just tid -> do
              (tpcs, tmatched, tcanExtend) <- fwdStateById tid
              let entry =
                    ( tid
                    , progMatchPc (envProg env) `elem` tpcs
                    , tmatched
                    , tcanExtend
                    )
              modify'
                ( \e ->
                    e
                      { envFwdCache =
                          IntMap.insert key entry (envFwdCache e)
                      }
                )
              pure (Just entry)

-- States are keyed by (size, hash) buckets: comparing
-- pc lists or sets lexicographically on every lookup
-- dominates search time for programs whose DFA states
-- hold thousands of pcs.
hashPcs :: [Int] -> Int
hashPcs = foldl' (\h pc -> (h * 1099511628211) `xor` pc) 1469598103934665603

fwdKey :: FwdState -> (Int, Int)
fwdKey (pcs, matched) =
  (length pcs, hashPcs pcs `xor` if matched then 1 else 0)

revKey :: IntSet.IntSet -> (Int, Int)
revKey set =
  ( IntSet.size set
  , IntSet.foldl' (\h pc -> (h * 1099511628211) `xor` pc) 1469598103934665603 set
  )

fwdStateId :: FwdState -> State DFAEnv (Maybe StateId)
fwdStateId state@(pcs, matched) = do
  env <- get
  case Map.lookup (fwdKey state) (envFwdStates env) >>= lookup state of
    Just i -> pure (Just i)
    Nothing
      | envFwdCount env >= maxStates -> pure Nothing
      | otherwise -> do
          let i = StateId (envFwdCount env)
              -- Whether a live consuming pc remains that
              -- could extend a match; computed once per
              -- state, not once per step.
              canExtend =
                any
                  ( \pc ->
                      IntSet.member pc (envLive env)
                        && isConsuming (envProg env) pc
                  )
                  pcs
          modify'
            ( \e ->
                e
                  { envFwdStates =
                      Map.insertWith (++) (fwdKey state) [(state, i)] (envFwdStates e)
                  , envFwdCount = envFwdCount e + 1
                  , envFwdById =
                      IntMap.insert
                        (envFwdCount env)
                        (pcs, matched, canExtend)
                        (envFwdById e)
                  }
            )
          pure (Just i)

fwdStateById :: StateId -> State DFAEnv ([Int], Bool, Bool)
fwdStateById (StateId i) = do
  env <- get
  pure (IntMap.findWithDefault ([], False, False) i (envFwdById env))

computeFwd :: Program -> DFAEnv -> FwdState -> Int -> Int -> FwdState
computeFwd prog env (pcs, matchedEver) classIdx bits =
  let rep = classRep env classIdx
      ctx = ctxFromBits bits
      raw =
        [ target
        | pc <- pcs
        , Just target <- [consumingTarget prog ctx pc rep]
        ]
      (closed, seen) = closureFwd prog ctx IntSet.empty raw
      matchedNow = progMatchPc prog `elem` closed
      closed'
        | not (matchedEver || matchedNow) && testBit bits 14 =
            let (extra, _) = closureFwd prog ctx seen [0]
             in closed ++ extra
        | otherwise = closed
      matched' =
        matchedEver || matchedNow || progMatchPc prog `elem` closed'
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
      (pcs0, _, _) <- fwdStateById sid0
      let end0 =
            if progMatchPc prog `elem` pcs0
              then Just startPos
              else Nothing
      go candidate sid0 startPos end0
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
                closureFwd prog ctx IntSet.empty [0 | candidate pos]
              fresh = (closed, progMatchPc prog `elem` closed)
          mid <- fwdStateId fresh
          case mid of
            Just i ->
              modify'
                (\e -> e {envFwdStart = IntMap.insert bits i (envFwdStart e)})
            Nothing -> pure ()
          pure mid
    go candidate sid pos endSoFar
      | pos >= stLen st = pure (Just endSoFar)
      | otherwise = do
          (pcs, matched, _) <- fwdStateById sid
          if null pcs && not matched
            then do
              env <- get
              case nextCandidate (envProg env) pos of
                Nothing -> pure (Just endSoFar)
                Just cand -> do
                  let bits = ctxBitsAt (envBitMask env) st candidate cand
                  msid <- startStateFor candidate bits cand
                  case msid of
                    Nothing -> pure Nothing
                    Just sid' -> go candidate sid' cand endSoFar
            else step candidate sid pos endSoFar
    -- With no live threads and no match yet, positions
    -- before the next candidate cannot change the state:
    -- consuming from the empty state stays empty and
    -- start injection happens only at candidates. Jump
    -- straight to the next candidate.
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
        Just (tid, hasMatch, matched', canExtend) -> do
          let end' =
                if hasMatch
                  then Just (pos + 1)
                  else endSoFar
          -- After a match, new starts are no longer
          -- injected, so the run can stop when no live
          -- consuming pc remains to extend it.
          if matched' && not canExtend
            then pure (Just end')
            else go candidate tid (pos + 1) end'
    streamCpOrZero pos = case streamCpAt st pos of
      Just cp -> cp
      Nothing -> 0

-- ---------------------------------------------------------- reverse DFA

reverseClosure ::
  Program -> V.Vector [(Int, Maybe AssertKind)] -> AssertCtx -> IntSet.IntSet -> IntSet.IntSet
reverseClosure _ preds ctx set0 = go (IntSet.toList set0) set0
  where
    go [] acc = acc
    go (pc : rest) acc =
      let new =
            [ p
            | (p, mAssert) <- V.unsafeIndex preds pc
            , not (IntSet.member p acc)
            , maybe True (\k -> evalAssert k ctx) mAssert
            ]
       in go (new ++ rest) (foldr IntSet.insert acc new)

-- The cache value carries whether the target state
-- contains pc 0, the only observation a reverse step makes.
revTransition ::
  StateId -> Int -> Int -> State DFAEnv (Maybe (StateId, Bool))
revTransition sid classIdx bits = do
  env <- get
  let key = transitionKey env sid classIdx bits
  case IntMap.lookup key (envRevCache env) of
    Just target -> pure (Just target)
    Nothing
      | IntMap.size (envRevCache env) >= maxTransitions -> pure Nothing
      | envWork env >= maxWork -> pure Nothing
      | otherwise -> do
          state <- revStateById sid
          let targetState = computeRev env state classIdx bits
          modify'
            ( \e ->
                e
                  { envWork =
                      envWork e + IntSet.size state + IntSet.size targetState
                  }
            )
          targetId <- revStateId targetState
          case targetId of
            Nothing -> pure Nothing
            Just tid -> do
              let entry = (tid, IntSet.member 0 targetState)
              modify'
                ( \e ->
                    e
                      { envRevCache =
                          IntMap.insert key entry (envRevCache e)
                      }
                )
              pure (Just entry)

revStateId :: IntSet.IntSet -> State DFAEnv (Maybe StateId)
revStateId state = do
  env <- get
  case Map.lookup (revKey state) (envRevStates env) >>= lookup state of
    Just i -> pure (Just i)
    Nothing
      | envRevCount env >= maxStates -> pure Nothing
      | otherwise -> do
          let i = StateId (envRevCount env)
          modify'
            ( \e ->
                e
                  { envRevStates =
                      Map.insertWith (++) (revKey state) [(state, i)] (envRevStates e)
                  , envRevCount = envRevCount e + 1
                  , envRevById =
                      IntMap.insert (envRevCount env) state (envRevById e)
                  }
            )
          pure (Just i)

revStateById :: StateId -> State DFAEnv IntSet.IntSet
revStateById (StateId i) = do
  env <- get
  pure (IntMap.findWithDefault IntSet.empty i (envRevById env))

-- Pcs from which the match pc is reachable through epsilon
-- or consuming steps. Once a forward run has matched, it
-- can stop as soon as no live consuming pc remains: later
-- starts are no longer injected, so no thread can extend
-- the match.
livePcs ::
  Program ->
  V.Vector [(Int, Maybe AssertKind)] ->
  Map.Map Int [Int] ->
  IntSet.IntSet
livePcs prog preds byTarget = go [progMatchPc prog] (IntSet.singleton (progMatchPc prog))
  where
    go [] acc = acc
    go (pc : rest) acc =
      let new =
            [ p
            | p <-
                map fst (V.unsafeIndex preds pc)
                  ++ Map.findWithDefault [] pc byTarget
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
        IDispatch idx ->
          [ t
          | (_, _, t) <-
              V.toList
                (dspEntries (V.unsafeIndex (progDispatches prog) idx))
          ]
        _
          | isConsuming prog pc -> [pc + 1]
          | otherwise -> []

computeRev :: DFAEnv -> IntSet.IntSet -> Int -> Int -> IntSet.IntSet
computeRev env stateNext classIdx bits =
  let prog = envProg env
      rep = classRep env classIdx
      ctx = ctxFromBits bits
      seeds =
        IntSet.fromList
          [ pc
          | target <- IntSet.toList stateNext
          , pc <- Map.findWithDefault [] target (envConsumingByTarget env)
          , consumingTarget prog ctx pc rep == Just target
          ]
   in reverseClosure prog (envPreds env) ctx seeds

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
              (ctxFromBits bitsEnd)
              (IntSet.singleton (progMatchPc prog))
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
      go candidate rid0 end (IntSet.member 0 r0) Nothing
  where
    go candidate rid pos hasZero best = do
      env <- get
      let best' =
            if candidate pos && hasZero
              then Just pos
              else best
      if pos <= startPos
        then pure best'
        else do
          let classIdx = classOf env (streamCpOrZero (pos - 1))
              bits = ctxBitsAt (envBitMask env) st candidate (pos - 1)
          target <- revTransition rid classIdx bits
          case target of
            Nothing -> pure Nothing
            Just (tid, hasZero') -> go candidate tid (pos - 1) hasZero' best'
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
