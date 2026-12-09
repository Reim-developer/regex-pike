{-# LANGUAGE ScopedTypeVariables #-}

-- | The Pike virtual machine.
--
-- Thompson NFA simulation with priority-ordered thread lists
-- over the input stream ("Text.Regex.Pike.Stream"). At most
-- one thread per program counter is live at any position: a
-- generation-stamped seen array deduplicates epsilon
-- closure, which bounds work per stream code point by the
-- number of thread configurations and gives the
-- $O((m+C)n')$ guarantee for a program of $m$
-- instructions with $C$ counter configurations and a
-- stream of $n'$ code points ($n' \le 4n$ for a text of
-- $n$ code points; see @performance.md@). Epsilon closure
-- is an explicit-stack loop; stack frames are program
-- counters, capture-restore records, and counter frames.
-- Thread lists hold configuration ids: plain instructions
-- are their own configurations, and counter
-- configurations (one per distinguishable count) follow
-- them. Capture storage is flat and
-- row-major: row @pc@ of a thread list's bank holds the
-- captures of the highest-priority thread at @pc@ in that
-- list. Banks swap with the lists, so a thread advanced
-- into the next list never overwrites the row of a same-pc
-- thread still pending in the current list.
--
-- Semantics are leftmost-first: when a thread reaches
-- 'IMatch', lower-priority threads are cut, higher-priority
-- threads already advanced continue, and no new start
-- positions are injected. Longest-match mode disables the
-- cut and keeps the last snapshot.
--
-- Start threads are injected only at original boundaries
-- (and at grapheme boundaries in grapheme mode): every
-- consuming atom ends at an original boundary, so no match
-- can start inside a decomposition.
module Text.Regex.Pike.VM
  ( VMResult (..)
  , SearchMode (..)
  , AssertCtx (..)
  , assertCtxAt
  , evalAssert
  , runVM
  , runVMCounted
  , VMWorkspace
  , newVMWorkspace
  , runVMWith
  , runVMCountedWith
  ) where

import Control.Monad.ST (ST, runST)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as VU
import qualified Data.Vector.Unboxed.Mutable as MVU
import Data.Word (Word32)

import Text.Regex.Pike.AST (AssertKind (..))
import Text.Regex.Pike.Prefilter
  ( FirstSet
  , LiteralInfo
  , findCandidate
  , isCandidateAt
  )
import Text.Regex.Pike.Program
import Text.Regex.Pike.Stream
import Text.Regex.Pike.Unicode.Posix (isWordChar, isWordCharAscii)

-- | A successful match: capture slot values in byte
-- offsets, code-point offsets, and stream positions (@-1@
-- is unset), and the number of thread steps executed.
data VMResult = VMResult
  { vmrByteCaps :: [Int]
  , vmrCharCaps :: [Int]
  , vmrStreamCaps :: [Int]
  , vmrSteps :: !Int
  }
  deriving (Eq, Show)

-- | How start positions are chosen during a search.
data SearchMode
  = -- | Inject the start thread only at the start position.
    Anchored
  | -- | Inject the start thread at every original boundary.
    Unanchored
  | -- | Inject only at prefilter candidate positions, and
    -- skip directly to the next candidate while no thread
    -- is live. The search remains a single pass: every
    -- position is processed at most once.
    Prefiltered !FirstSet ![[Word32]] !(Maybe LiteralInfo)

-- | Assertion context at a stream position: neighbouring
-- stream code points (@-1@ at the edges) and boundary
-- flags. Shared with the DFA layer, which keys transitions
-- on the same context.
data AssertCtx = AssertCtx
  { acPrevCp :: !Int
  , acNextCp :: !Int
  , acAtStart :: !Bool
  , acAtEnd :: !Bool
  , acOrigBoundary :: !Bool
  , acCanonicalBoundary :: !Bool
  , acUnitBoundary :: !Bool
  , acGraphemeBoundary :: !Bool
  , acWordBoundaryUax :: !Bool
  , acSentenceBoundary :: !Bool
  }
  deriving (Eq, Show)

-- | Assertion context at a stream position.
assertCtxAt :: Stream -> Int -> AssertCtx
assertCtxAt st pos =
  AssertCtx
    { acPrevCp = streamCpInt st (pos - 1)
    , acNextCp = streamCpInt st pos
    , acAtStart = pos == 0
    , acAtEnd = pos >= stLen st
    , acOrigBoundary = isOrigBoundary st pos
    , acCanonicalBoundary = isCanonicalBoundary st pos
    , acUnitBoundary = isUnitBoundary st pos
    , acGraphemeBoundary = isGraphemeBoundary st pos
    , acWordBoundaryUax = isWordBoundaryUax st pos
    , acSentenceBoundary = isSentenceBoundary st pos
    }
{-# INLINE assertCtxAt #-}

-- | Evaluate an assertion in a context. Word assertions use
-- the neighbouring stream code points; on the canonical
-- stream a decomposed character's starter and marks carry
-- the word status of the original character (marks are word
-- characters), so @\\b@ agrees with the original text at
-- original boundaries.
evalAssert :: AssertKind -> AssertCtx -> Bool
evalAssert kind ctx = case kind of
  AStartText -> acAtStart ctx
  AEndText -> acAtEnd ctx
  AStartLine crlf ->
    acAtStart ctx
      || acPrevCp ctx == 10
      || (crlf && acPrevCp ctx == 13 && acNextCp ctx /= 10)
  AEndLine crlf ->
    acAtEnd ctx
      || (acNextCp ctx == 10 && not (crlf && acPrevCp ctx == 13))
      || (crlf && acNextCp ctx == 13)
  AWordBoundary uni -> isW uni (acPrevCp ctx) /= isW uni (acNextCp ctx)
  ANotWordBoundary uni -> isW uni (acPrevCp ctx) == isW uni (acNextCp ctx)
  AWordStart uni -> not (isW uni (acPrevCp ctx)) && isW uni (acNextCp ctx)
  AWordEnd uni -> isW uni (acPrevCp ctx) && not (isW uni (acNextCp ctx))
  AWordStartHalf uni -> not (isW uni (acPrevCp ctx))
  AWordEndHalf uni -> not (isW uni (acNextCp ctx))
  AOrigBoundary -> acOrigBoundary ctx
  ANotOrigBoundary -> not (acOrigBoundary ctx)
  ACanonicalBoundary -> acCanonicalBoundary ctx
  ANotCanonicalBoundary -> not (acCanonicalBoundary ctx)
  AUnitBoundary -> acUnitBoundary ctx
  ANotUnitBoundary -> not (acUnitBoundary ctx)
  AGraphemeBoundary -> acGraphemeBoundary ctx
  ANotGraphemeBoundary -> not (acGraphemeBoundary ctx)
  AWordBoundaryUax -> acWordBoundaryUax ctx
  ANotWordBoundaryUax -> not (acWordBoundaryUax ctx)
  ASentenceBoundary -> acSentenceBoundary ctx
  ANotSentenceBoundary -> not (acSentenceBoundary ctx)
  where
    isW _ (-1) = False
    isW uni cp
      | uni = isWordChar (fromIntegral cp :: Word32)
      | otherwise = isWordCharAscii (fromIntegral cp :: Word32)
{-# INLINE evalAssert #-}

-- | Run a search. Arguments: program, stream, start stream
-- position, end limit (stream positions beyond the limit
-- are not consumed; 'AEndText' still means the end of the
-- text), search mode, and light mode (only the whole-match
-- slots are tracked).
runVM ::
  Program -> Stream -> Int -> Int -> SearchMode -> Bool -> Maybe VMResult
runVM prog stream startPos endLimit mode light =
  fst (runVMCounted prog stream startPos endLimit mode light)

-- | Like 'runVM', but also returns the number of thread
-- steps executed, including when no match is found. The
-- step count is the machine-independent quantity bounded
-- by 2(n'+1)(m+C) for a stream of n' code points, a
-- program of m instructions, and C counter
-- configurations.
runVMCounted ::
  Program ->
  Stream ->
  Int ->
  Int ->
  SearchMode ->
  Bool ->
  (Maybe VMResult, Int)
runVMCounted prog stream startPos endLimit mode light = runST $ do
  ws <- newVMWorkspace prog
  runVMCountedWith ws prog stream startPos endLimit mode light

-- | Reusable VM scratch space for one program. Repeated
-- searches (findAll over many matches) share a workspace
-- instead of allocating program-sized capture banks per
-- search. A workspace holds no observable state between
-- runs: every run resets the seen stamps, and capture rows
-- are written before they are read.
data VMWorkspace s = VMWorkspace
  { wsStride :: !Int
  , wsClist :: !(MVU.MVector s Int)
  , wsNlist :: !(MVU.MVector s Int)
  , wsSeen :: !(MVU.MVector s Int)
  , -- | Next free seen-generation stamp. Stamps increase
    -- monotonically across runs sharing the workspace, so
    -- a run never clears the seen array: clearing costs
    -- O(m) per search, which dominates find-all over
    -- programs with tens of thousands of instructions.
    wsGen :: !(MVU.MVector s Int)
  , wsCapsS0 :: !(MVU.MVector s Int)
  , wsCapsS1 :: !(MVU.MVector s Int)
  , wsWorkS :: !(MVU.MVector s Int)
  , wsBestS :: !(MVU.MVector s Int)
  , wsStackTag :: !(MVU.MVector s Int)
  , wsStackA :: !(MVU.MVector s Int)
  , wsStackB :: !(MVU.MVector s Int)
  }

-- | Allocate a workspace for a program. Capture banks are
-- uninitialized: rows are written by 'commitRow' before any
-- read, and the work row is reset at every closure entry.
newVMWorkspace :: Program -> ST s (VMWorkspace s)
newVMWorkspace prog = do
  let n = programConfigCount prog
      stride = progSlots prog
      stackCap = 3 * n + 16
  VMWorkspace stride
    <$> MVU.new n
    <*> MVU.new n
    <*> MVU.replicate n 0
    <*> MVU.replicate 1 1
    <*> MVU.new (n * stride)
    <*> MVU.new (n * stride)
    <*> MVU.new stride
    <*> MVU.new stride
    <*> MVU.new stackCap
    <*> MVU.new stackCap
    <*> MVU.new stackCap

-- | 'runVM' with a shared workspace.
runVMWith ::
  VMWorkspace s ->
  Program ->
  Stream ->
  Int ->
  Int ->
  SearchMode ->
  Bool ->
  ST s (Maybe VMResult)
runVMWith ws prog stream startPos endLimit mode light =
  fst <$> runVMCountedWith ws prog stream startPos endLimit mode light

-- | 'runVMCounted' with a shared workspace.
runVMCountedWith ::
  forall s.
  VMWorkspace s ->
  Program ->
  Stream ->
  Int ->
  Int ->
  SearchMode ->
  Bool ->
  ST s (Maybe VMResult, Int)
runVMCountedWith ws prog stream startPos endLimit mode light = do
  let stride = wsStride ws
      slots = if light then 2 else stride
      insts = progInsts prog
      classes = progClasses prog
      longest = progLongest prog
      graphemeMode = progGraphemeMode prog
      limit = max startPos (min endLimit (stLen stream))
      clist0 = wsClist ws
      nlist0 = wsNlist ws
      seen = wsSeen ws
      configBase = programSize prog
      counterBase = progCounterBaseByPc prog
      counterMin = progCounterMinByPc prog
      counterMax = progCounterMaxByPc prog
      counterGreedy = progCounterGreedyByPc prog
      counterKind = progCounterKindByPc prog
      counterVal = progCounterValByPc prog
      -- Capture rows are banked per thread list: a thread
      -- advanced into the next list must not overwrite the
      -- capture row of a same-configuration thread still
      -- pending in the current list (its snapshot is taken
      -- later in the same pass).
      capsS0 = wsCapsS0 ws
      capsS1 = wsCapsS1 ws
      workS = wsWorkS ws
      bestS = wsBestS ws
      stackTag = wsStackTag ws
      stackA = wsStackA ws
      stackB = wsStackB ws
  gen0 <- MVU.unsafeRead (wsGen ws) 0
  let -- Copy a capture row between banks. The explicit
      -- 'ST' signatures on the local helpers keep them
      -- monomorphic: without them the mutable-vector
      -- operations generalize over 'PrimMonad' and every
      -- step pays dictionary dispatch.
      copyRowTo ::
        MVU.MVector s Int ->
        Int ->
        MVU.MVector s Int ->
        Int ->
        ST s ()
      copyRowTo src srcOff dst dstOff = go 0
        where
          go :: Int -> ST s ()
          go k
            | k >= slots = pure ()
            | otherwise = do
                v <- MVU.unsafeRead src (srcOff + k)
                MVU.unsafeWrite dst (dstOff + k) v
                go (k + 1)
      commitRow :: MVU.MVector s Int -> Int -> ST s ()
      commitRow dstS pc = copyRowTo workS 0 dstS (pc * stride)
      snapshot :: MVU.MVector s Int -> Int -> ST s ()
      snapshot srcS pc = copyRowTo srcS (pc * stride) bestS 0
      pushPc :: Int -> Int -> ST s ()
      pushPc sp pc = do
        MVU.unsafeWrite stackTag sp 0
        MVU.unsafeWrite stackA sp pc
      pushFrame :: Int -> Int -> Int -> Int -> ST s ()
      pushFrame sp tag a b = do
        MVU.unsafeWrite stackTag sp tag
        MVU.unsafeWrite stackA sp a
        MVU.unsafeWrite stackB sp b
      -- Epsilon closure: add the frame's thread and
      -- everything reachable from it at stream position pos
      -- to the thread list, in priority order. Save
      -- instructions record the stream position; byte and
      -- code-point spans are derived from stream capture
      -- pairs when the match completes, since a span
      -- endpoint depends on both ends of its interval under
      -- canonical reordering. Stack frames: tag 0 visits a
      -- program counter, tag 1 restores a capture slot,
      -- tag 2 commits a counter configuration (lazy
      -- counters commit after their exit closure), and
      -- tag 3 arrives at a counter with a clamped count.
      addThread ::
        MVU.MVector s Int ->
        MVU.MVector s Int ->
        MVU.MVector s Int ->
        Int ->
        Int ->
        Int ->
        Int ->
        Int ->
        Int ->
        Int ->
        AssertCtx ->
        ST s Int
      addThread dstS srcS list gen len0 frameTag frameA frameB srcRow pos ctx = do
        if srcRow < 0
          then MVU.set workS (-1)
          else copyRowTo srcS (srcRow * stride) workS 0
        pushFrame 0 frameTag frameA frameB
        closure list gen 1 len0
        where
          closure :: MVU.MVector s Int -> Int -> Int -> Int -> ST s Int
          closure lst g !sp !len
            | sp == 0 = pure len
            | otherwise = do
                let sp' = sp - 1
                tag <- MVU.unsafeRead stackTag sp'
                case tag of
                  1 -> do
                    slot <- MVU.unsafeRead stackA sp'
                    oldS <- MVU.unsafeRead stackB sp'
                    MVU.unsafeWrite workS slot oldS
                    closure lst g sp' len
                  2 -> do
                    cfgId <- MVU.unsafeRead stackA sp'
                    seenVal <- MVU.unsafeRead seen cfgId
                    if seenVal == g
                      then closure lst g sp' len
                      else do
                        MVU.unsafeWrite seen cfgId g
                        commitRow dstS cfgId
                        MVU.unsafeWrite lst len cfgId
                        closure lst g sp' (len + 1)
                  3 -> do
                    pc <- MVU.unsafeRead stackA sp'
                    c <- MVU.unsafeRead stackB sp'
                    -- A star-shaped counter (minimum 0,
                    -- unbounded) has one identity for entry
                    -- and loop, as an expanded star's entry
                    -- split branches to its loop split when
                    -- the body always consumes: stamp the pc
                    -- on consumption arrival so a re-entry
                    -- later in this closure finds it visited
                    -- and dies instead of stealing captures
                    -- (regression 014). Bounded and
                    -- minimum-positive counters keep entry
                    -- and loop distinct, as their expanded
                    -- copies do.
                    case decodeInst (VU.unsafeIndex insts pc) of
                      ICount _ -> do
                        if VU.unsafeIndex counterMin pc == 0
                          && VU.unsafeIndex counterMax pc == maxBound
                          then MVU.unsafeWrite seen pc g
                          else pure ()
                        counterExpand pc c sp' len
                      _ -> closure lst g sp' len
                  _ -> do
                    pc <- MVU.unsafeRead stackA sp'
                    seenVal <- MVU.unsafeRead seen pc
                    if seenVal == g
                      then closure lst g sp' len
                      else do
                        MVU.unsafeWrite seen pc g
                        case decodeInst (VU.unsafeIndex insts pc) of
                          IChar _ -> commit pc
                          IAny _ _ -> commit pc
                          IClass _ -> commit pc
                          IDispatch _ -> commit pc
                          IMatch -> commit pc
                          ICount _ -> counterExpand pc 0 sp' len
                          IJmp x -> do
                            pushPc sp' x
                            closure lst g (sp' + 1) len
                          ISplit x y -> do
                            pushPc sp' y
                            pushPc (sp' + 1) x
                            closure lst g (sp' + 2) len
                          ISave s
                            | light && s >= 2 -> do
                                pushPc sp' (pc + 1)
                                closure lst g (sp' + 1) len
                            | otherwise -> do
                                oldS <- MVU.unsafeRead workS s
                                MVU.unsafeWrite stackTag sp' 1
                                MVU.unsafeWrite stackA sp' s
                                MVU.unsafeWrite stackB sp' oldS
                                MVU.unsafeWrite workS s pos
                                pushPc (sp' + 1) (pc + 1)
                                closure lst g (sp' + 2) len
                          IAssert kind
                            | evalAssert kind ctx -> do
                                pushPc sp' (pc + 1)
                                closure lst g (sp' + 1) len
                            | otherwise -> closure lst g sp' len
            where
              commit :: Int -> ST s Int
              commit pc = do
                commitRow dstS pc
                MVU.unsafeWrite lst len pc
                closure lst g (sp - 1) (len + 1)
              -- Expand a counter arrival with clamped count
              -- c. The consume configuration commits in
              -- greed order relative to the exit closure; an
              -- arrival whose configuration is already
              -- stamped is dominated by the earlier thread
              -- at that configuration, exactly as a second
              -- arrival at an expanded copy is dominated.
              counterExpand :: Int -> Int -> Int -> Int -> ST s Int
              counterExpand pc c sp' lenC = do
                let cfgId = VU.unsafeIndex counterBase pc + c
                    canExit = c >= VU.unsafeIndex counterMin pc
                    canConsume = c < VU.unsafeIndex counterMax pc
                    greedy = VU.unsafeIndex counterGreedy pc == 1
                case (canExit, canConsume, greedy) of
                  (True, True, True) -> do
                    pushPc sp' (pc + 1)
                    pushFrame (sp' + 1) 2 cfgId 0
                    closure lst g (sp' + 2) lenC
                  (True, True, False) -> do
                    pushFrame sp' 2 cfgId 0
                    pushPc (sp' + 1) (pc + 1)
                    closure lst g (sp' + 2) lenC
                  (True, False, _) -> do
                    pushPc sp' (pc + 1)
                    closure lst g (sp' + 1) lenC
                  (False, True, _) -> do
                    pushFrame sp' 2 cfgId 0
                    closure lst g (sp' + 1) lenC
                  (False, False, _) -> closure lst g sp' lenC
      counterMatches :: Int -> Word32 -> Bool
      counterMatches pc cp =
        if VU.unsafeIndex counterKind pc == 0
          then cp == fromIntegral (VU.unsafeIndex counterVal pc)
          else
            classMember
              (V.unsafeIndex classes (VU.unsafeIndex counterVal pc))
              cp
      -- Process one thread list at position pos: consuming
      -- instructions that match the stream code point at pos
      -- advance into the next list; IMatch snapshots the
      -- captures and (unless longest) cuts the rest.
      process ::
        MVU.MVector s Int ->
        MVU.MVector s Int ->
        Int ->
        MVU.MVector s Int ->
        MVU.MVector s Int ->
        Int ->
        Int ->
        Int ->
        ST s (Int, Bool, Int)
      process clist clistS clistLen nlist nlistS ngen pos steps0 =
        go 0 0 False steps0
        where
          nextCp = if pos < limit then streamCpInt stream pos else -1
          ctx = assertCtxAt stream pos
          ctxNext = assertCtxAt stream (pos + 1)
          go :: Int -> Int -> Bool -> Int -> ST s (Int, Bool, Int)
          go !i !nlen !matched !steps
            | i >= clistLen = pure (nlen, matched, steps)
            | otherwise = do
                cfgId <- MVU.unsafeRead clist i
                let pc =
                      if cfgId < configBase
                        then cfgId
                        else VU.unsafeIndex (progConfigPc prog) cfgId
                case decodeInst (VU.unsafeIndex insts pc) of
                  IChar c
                    | nextCp == fromIntegral c -> advance cfgId pc
                    | otherwise -> go (i + 1) nlen matched (steps + 1)
                  IAny dotAll crlf
                    | nextCp >= 0
                        && ( dotAll
                               || ( nextCp /= 10
                                      && (not crlf || nextCp /= 13)
                                  )
                           ) ->
                        advance cfgId pc
                    | otherwise -> go (i + 1) nlen matched (steps + 1)
                  IClass idx
                    | nextCp >= 0
                        && classMember
                          (V.unsafeIndex classes idx)
                          (fromIntegral nextCp) ->
                        advance cfgId pc
                    | otherwise -> go (i + 1) nlen matched (steps + 1)
                  IDispatch idx
                    | nextCp >= 0 ->
                        case dispatchTarget
                          (V.unsafeIndex (progDispatches prog) idx)
                          (\k -> evalAssert k ctx)
                          (fromIntegral nextCp) of
                          Just target -> advanceTo target cfgId
                          Nothing -> go (i + 1) nlen matched (steps + 1)
                    | otherwise -> go (i + 1) nlen matched (steps + 1)
                  ICount _
                    | nextCp >= 0
                        && counterMatches pc (fromIntegral nextCp) ->
                        advanceCounter cfgId pc
                    | otherwise -> go (i + 1) nlen matched (steps + 1)
                  IMatch -> do
                    snapshot clistS cfgId
                    if longest
                      then go (i + 1) nlen True (steps + 1)
                      else pure (nlen, True, steps + 1)
                  _ -> go (i + 1) nlen matched (steps + 1)
            where
              advance :: Int -> Int -> ST s (Int, Bool, Int)
              advance cfgId pc = advanceTo (pc + 1) cfgId
              advanceTo :: Int -> Int -> ST s (Int, Bool, Int)
              advanceTo target cfgId = do
                nlen' <-
                  addThread
                    nlistS
                    clistS
                    nlist
                    ngen
                    nlen
                    0
                    target
                    0
                    cfgId
                    (pos + 1)
                    ctxNext
                go (i + 1) nlen' matched (steps + 1)
              advanceCounter :: Int -> Int -> ST s (Int, Bool, Int)
              advanceCounter cfgId pc = do
                let c = VU.unsafeIndex (progConfigCount prog) cfgId
                    cNext =
                      if VU.unsafeIndex counterMax pc == maxBound
                        then min (c + 1) (VU.unsafeIndex counterMin pc)
                        else c + 1
                nlen' <-
                  addThread
                    nlistS
                    clistS
                    nlist
                    ngen
                    nlen
                    3
                    pc
                    cNext
                    cfgId
                    (pos + 1)
                    ctxNext
                go (i + 1) nlen' matched (steps + 1)
      finish :: Bool -> Int -> Int -> ST s (Maybe VMResult, Int)
      finish matched steps gen = do
        MVU.unsafeWrite (wsGen ws) 0 (gen + 2)
        if not matched
          then pure (Nothing, steps)
          else do
            ss <- take slots . VU.toList <$> VU.freeze bestS
            let pairs (a : b : rest) = (a, b) : pairs rest
                pairs _ = []
                conv f (a, b)
                  | a < 0 || b < 0 = (-1, -1)
                  | otherwise = f stream a b
                flatten = concatMap (\(a, b) -> [a, b])
                bs = flatten (map (conv byteSpanOf) (pairs ss))
                cs = flatten (map (conv charSpanOf) (pairs ss))
            pure (Just (VMResult bs cs ss steps), steps)
      injectHere pos = case mode of
        Anchored -> pos == startPos
        Unanchored ->
          isOrigBoundary stream pos
            && (not graphemeMode || isGraphemeBoundary stream pos)
        Prefiltered firstSet prefixes _ ->
          isCandidateAt stream firstSet prefixes pos
            && (not graphemeMode || isGraphemeBoundary stream pos)
      loop ::
        MVU.MVector s Int ->
        MVU.MVector s Int ->
        MVU.MVector s Int ->
        MVU.MVector s Int ->
        Int ->
        Int ->
        Int ->
        Bool ->
        Int ->
        ST s (Maybe VMResult, Int)
      loop clist clistS nlist nlistS !gen !pos !clistLen !matched !steps
        | gen > 1000000000000 = do
            MVU.set seen 0
            loop clist clistS nlist nlistS 1 pos clistLen matched steps
        | clistLen == 0 && not matched, Prefiltered firstSet prefixes lit <- mode =
            case
              findCandidate
                stream
                firstSet
                prefixes
                lit
                (\p -> not graphemeMode || isGraphemeBoundary stream p)
                pos
                limit of
              Nothing -> finish False steps gen
              Just cand
                | cand > pos ->
                    loop clist clistS nlist nlistS gen cand 0 matched steps
                | otherwise -> stepHere
        | otherwise = stepHere
        where
          stepHere = do
            clistLen1 <-
              if not matched && injectHere pos
                then
                  addThread
                    clistS
                    clistS
                    clist
                    gen
                    clistLen
                    0
                    0
                    0
                    (-1)
                    pos
                    (assertCtxAt stream pos)
                else pure clistLen
            (nlistLen, matchedNow, steps') <-
              process
                clist
                clistS
                clistLen1
                nlist
                nlistS
                (gen + 1)
                pos
                steps
            let matched' = matched || matchedNow
            if pos >= limit
              then finish matched' steps' gen
              else
                if nlistLen == 0 && (matched' || isAnchored)
                  then finish matched' steps' gen
                  else
                    loop
                      nlist
                      nlistS
                      clist
                      clistS
                      (gen + 1)
                      (pos + 1)
                      nlistLen
                      matched'
                      steps'
      isAnchored = case mode of
        Anchored -> True
        _ -> False
  loop clist0 capsS0 nlist0 capsS1 gen0 startPos 0 False 0
