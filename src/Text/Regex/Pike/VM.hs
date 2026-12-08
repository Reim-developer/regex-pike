-- | The Pike virtual machine.
--
-- Thompson NFA simulation with priority-ordered thread lists
-- over the input stream ("Text.Regex.Pike.Stream"). At most
-- one thread per program counter is live at any position: a
-- generation-stamped seen array deduplicates epsilon
-- closure, which bounds work per stream code point by the
-- program size and gives the $O(mn')$ guarantee for a
-- program of $m$ instructions and a stream of $n'$ code
-- points ($n' \le 4n$ for a text of $n$ code points; see
-- @performance.md@). Epsilon closure is an explicit-stack
-- loop; stack frames are program counters and
-- capture-restore records. Capture storage is flat and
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
import qualified Data.IntSet as IntSet
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as VU
import qualified Data.Vector.Unboxed.Mutable as MVU
import Data.Word (Word32)

import Text.Regex.Pike.AST (AssertKind (..))
import Text.Regex.Pike.Prefilter (findCandidate, isCandidateAt)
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
    Prefiltered !IntSet.IntSet ![[Word32]]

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
-- step count is the machine-independent quantity bounded by
-- $2(n'+1)m$.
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
  , wsCapsB0 :: !(MVU.MVector s Int)
  , wsCapsC0 :: !(MVU.MVector s Int)
  , wsCapsS0 :: !(MVU.MVector s Int)
  , wsCapsB1 :: !(MVU.MVector s Int)
  , wsCapsC1 :: !(MVU.MVector s Int)
  , wsCapsS1 :: !(MVU.MVector s Int)
  , wsWorkB :: !(MVU.MVector s Int)
  , wsWorkC :: !(MVU.MVector s Int)
  , wsWorkS :: !(MVU.MVector s Int)
  , wsBestB :: !(MVU.MVector s Int)
  , wsBestC :: !(MVU.MVector s Int)
  , wsBestS :: !(MVU.MVector s Int)
  , wsStackTag :: !(MVU.MVector s Int)
  , wsStackA :: !(MVU.MVector s Int)
  , wsStackB :: !(MVU.MVector s Int)
  , wsStackC :: !(MVU.MVector s Int)
  , wsStackD :: !(MVU.MVector s Int)
  }

-- | Allocate a workspace for a program. Capture banks are
-- uninitialized: rows are written by 'commitRow' before any
-- read, and the work row is reset at every closure entry.
newVMWorkspace :: Program -> ST s (VMWorkspace s)
newVMWorkspace prog = do
  let n = programSize prog
      stride = progSlots prog
      stackCap = 2 * n + 16
  VMWorkspace stride
    <$> MVU.new n
    <*> MVU.new n
    <*> MVU.new n
    <*> MVU.new (n * stride)
    <*> MVU.new (n * stride)
    <*> MVU.new (n * stride)
    <*> MVU.new (n * stride)
    <*> MVU.new (n * stride)
    <*> MVU.new (n * stride)
    <*> MVU.new stride
    <*> MVU.new stride
    <*> MVU.new stride
    <*> MVU.new stride
    <*> MVU.new stride
    <*> MVU.new stride
    <*> MVU.new stackCap
    <*> MVU.new stackCap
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
      -- Capture rows are banked per thread list: a thread
      -- advanced into the next list must not overwrite the
      -- capture row of a same-pc thread still pending in the
      -- current list (its snapshot is taken later in the same
      -- pass).
      capsB0 = wsCapsB0 ws
      capsC0 = wsCapsC0 ws
      capsS0 = wsCapsS0 ws
      capsB1 = wsCapsB1 ws
      capsC1 = wsCapsC1 ws
      capsS1 = wsCapsS1 ws
      workB = wsWorkB ws
      workC = wsWorkC ws
      workS = wsWorkS ws
      bestB = wsBestB ws
      bestC = wsBestC ws
      bestS = wsBestS ws
      stackTag = wsStackTag ws
      stackA = wsStackA ws
      stackB = wsStackB ws
      stackC = wsStackC ws
      stackD = wsStackD ws
  MVU.set seen 0
  let copyRow src dst rowOff = go 0
        where
          go s
            | s >= slots = pure ()
            | otherwise = do
                v <- MVU.unsafeRead src (rowOff + s)
                MVU.unsafeWrite dst s v
                go (s + 1)
      commitRow dstB dstC dstS pc = go 0
        where
          go s
            | s >= slots = pure ()
            | otherwise = do
                vb <- MVU.unsafeRead workB s
                MVU.unsafeWrite dstB (pc * stride + s) vb
                vc <- MVU.unsafeRead workC s
                MVU.unsafeWrite dstC (pc * stride + s) vc
                vs <- MVU.unsafeRead workS s
                MVU.unsafeWrite dstS (pc * stride + s) vs
                go (s + 1)
      snapshot srcB srcC srcS pc = go 0
        where
          go s
            | s >= slots = pure ()
            | otherwise = do
                vb <- MVU.unsafeRead srcB (pc * stride + s)
                MVU.unsafeWrite bestB s vb
                vc <- MVU.unsafeRead srcC (pc * stride + s)
                MVU.unsafeWrite bestC s vc
                vs <- MVU.unsafeRead srcS (pc * stride + s)
                MVU.unsafeWrite bestS s vs
                go (s + 1)
      pushPc sp pc = do
        MVU.unsafeWrite stackTag sp 0
        MVU.unsafeWrite stackA sp pc
      -- Epsilon closure: add pc0 and everything reachable
      -- from it at stream position pos to the thread list,
      -- in priority order. Save instructions record the
      -- position's original offsets; saves happen only at
      -- original boundaries, so the recorded offsets are
      -- exact span endpoints.
      addThread dstB dstC dstS srcB srcC srcS list gen len0 pc0 srcRow pos = do
        if srcRow < 0
          then do
            MVU.set workB (-1)
            MVU.set workC (-1)
            MVU.set workS (-1)
          else do
            copyRow srcB workB (srcRow * stride)
            copyRow srcC workC (srcRow * stride)
            copyRow srcS workS (srcRow * stride)
        pushPc 0 pc0
        closure list gen 1 len0
        where
          ctx = assertCtxAt stream pos
          posB = bytePosAt stream pos
          posC = charPosAt stream pos
          closure lst g !sp !len
            | sp == 0 = pure len
            | otherwise = do
                let sp' = sp - 1
                tag <- MVU.unsafeRead stackTag sp'
                if tag == 1
                  then do
                    slot <- MVU.unsafeRead stackA sp'
                    oldB <- MVU.unsafeRead stackB sp'
                    oldC <- MVU.unsafeRead stackC sp'
                    oldS <- MVU.unsafeRead stackD sp'
                    MVU.unsafeWrite workB slot oldB
                    MVU.unsafeWrite workC slot oldC
                    MVU.unsafeWrite workS slot oldS
                    closure lst g sp' len
                  else do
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
                          IMatch -> commit pc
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
                                oldB <- MVU.unsafeRead workB s
                                oldC <- MVU.unsafeRead workC s
                                oldS <- MVU.unsafeRead workS s
                                MVU.unsafeWrite stackTag sp' 1
                                MVU.unsafeWrite stackA sp' s
                                MVU.unsafeWrite stackB sp' oldB
                                MVU.unsafeWrite stackC sp' oldC
                                MVU.unsafeWrite stackD sp' oldS
                                MVU.unsafeWrite workB s posB
                                MVU.unsafeWrite workC s posC
                                MVU.unsafeWrite workS s pos
                                pushPc (sp' + 1) (pc + 1)
                                closure lst g (sp' + 2) len
                          IAssert kind
                            | evalAssert kind ctx -> do
                                pushPc sp' (pc + 1)
                                closure lst g (sp' + 1) len
                            | otherwise -> closure lst g sp' len
            where
              commit pc = do
                commitRow dstB dstC dstS pc
                MVU.unsafeWrite lst len pc
                closure lst g (sp - 1) (len + 1)
      -- Process one thread list at position pos: consuming
      -- instructions that match the stream code point at pos
      -- advance into the next list; IMatch snapshots the
      -- captures and (unless longest) cuts the rest.
      process clist clistB clistC clistS clistLen nlist nlistB nlistC nlistS ngen pos steps0 =
        go 0 0 False steps0
        where
          nextCp = if pos < limit then streamCpInt stream pos else -1
          go !i !nlen !matched !steps
            | i >= clistLen = pure (nlen, matched, steps)
            | otherwise = do
                pc <- MVU.unsafeRead clist i
                case decodeInst (VU.unsafeIndex insts pc) of
                  IChar c
                    | nextCp == fromIntegral c -> advance pc
                    | otherwise -> go (i + 1) nlen matched (steps + 1)
                  IAny dotAll crlf
                    | nextCp >= 0
                        && ( dotAll
                               || ( nextCp /= 10
                                      && (not crlf || nextCp /= 13)
                                  )
                           ) ->
                        advance pc
                    | otherwise -> go (i + 1) nlen matched (steps + 1)
                  IClass idx
                    | nextCp >= 0
                        && classMember
                          (V.unsafeIndex classes idx)
                          (fromIntegral nextCp) ->
                        advance pc
                    | otherwise -> go (i + 1) nlen matched (steps + 1)
                  IMatch -> do
                    snapshot clistB clistC clistS pc
                    if longest
                      then go (i + 1) nlen True (steps + 1)
                      else pure (nlen, True, steps + 1)
                  _ -> go (i + 1) nlen matched (steps + 1)
            where
              advance pc = do
                nlen' <-
                  addThread
                    nlistB
                    nlistC
                    nlistS
                    clistB
                    clistC
                    clistS
                    nlist
                    ngen
                    nlen
                    (pc + 1)
                    pc
                    (pos + 1)
                go (i + 1) nlen' matched (steps + 1)
      finish matched steps
        | not matched = pure (Nothing, steps)
        | otherwise = do
            bs <- take slots . VU.toList <$> VU.freeze bestB
            cs <- take slots . VU.toList <$> VU.freeze bestC
            ss <- take slots . VU.toList <$> VU.freeze bestS
            pure (Just (VMResult bs cs ss steps), steps)
      injectHere pos = case mode of
        Anchored -> pos == startPos
        Unanchored ->
          isOrigBoundary stream pos
            && (not graphemeMode || isGraphemeBoundary stream pos)
        Prefiltered firstCps prefixes ->
          isCandidateAt stream firstCps prefixes pos
            && (not graphemeMode || isGraphemeBoundary stream pos)
      loop clist clistB clistC clistS nlist nlistB nlistC nlistS !gen !pos !clistLen !matched !steps
        | gen > 1000000000000 = do
            MVU.set seen 0
            loop clist clistB clistC clistS nlist nlistB nlistC nlistS 1 pos clistLen matched steps
        | clistLen == 0 && not matched, Prefiltered firstCps prefixes <- mode =
            case findCandidate stream firstCps prefixes pos limit of
              Nothing -> finish False steps
              Just cand
                | cand > pos ->
                    loop clist clistB clistC clistS nlist nlistB nlistC nlistS gen cand 0 matched steps
                | otherwise -> stepHere
        | otherwise = stepHere
        where
          stepHere = do
            clistLen1 <-
              if not matched && injectHere pos
                then
                  addThread
                    clistB
                    clistC
                    clistS
                    clistB
                    clistC
                    clistS
                    clist
                    gen
                    clistLen
                    0
                    (-1)
                    pos
                else pure clistLen
            (nlistLen, matchedNow, steps') <-
              process
                clist
                clistB
                clistC
                clistS
                clistLen1
                nlist
                nlistB
                nlistC
                nlistS
                (gen + 1)
                pos
                steps
            let matched' = matched || matchedNow
            if pos >= limit
              then finish matched' steps'
              else
                if nlistLen == 0 && (matched' || isAnchored)
                  then finish matched' steps'
                  else
                    loop
                      nlist
                      nlistB
                      nlistC
                      nlistS
                      clist
                      clistB
                      clistC
                      clistS
                      (gen + 1)
                      (pos + 1)
                      nlistLen
                      matched'
                      steps'
      isAnchored = case mode of
        Anchored -> True
        _ -> False
  loop clist0 capsB0 capsC0 capsS0 nlist0 capsB1 capsC1 capsS1 1 startPos 0 False 0
