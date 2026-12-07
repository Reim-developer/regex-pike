-- | The Pike virtual machine.
--
-- Thompson NFA simulation with priority-ordered thread lists.
-- At most one thread per program counter is live at any position:
-- a generation-stamped seen array deduplicates epsilon closure,
-- which bounds work per input code point by the program size and
-- gives the $O(mn)$ guarantee. Epsilon closure is an explicit-stack
-- loop; stack frames are program counters and capture-restore
-- records. Capture storage is flat and row-major: row @pc@ of a
-- thread list's bank holds the captures of the highest-priority
-- thread at @pc@ in that list. Banks swap with the lists, so a
-- thread advanced into the next list never overwrites the row
-- of a same-pc thread still pending in the current list.
--
-- Semantics are leftmost-first: when a thread reaches 'IMatch',
-- lower-priority threads are cut, higher-priority threads already
-- advanced continue, and no new start positions are injected.
-- Longest-match mode disables the cut and keeps the last snapshot.
module Text.Regex.Pike.VM
  ( VMResult (..)
  , SearchMode (..)
  , runVM
  , runVMCounted
  ) where

import Control.Monad.ST (ST, runST)
import qualified Data.ByteString as BS
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as VU
import qualified Data.Vector.Unboxed.Mutable as MVU
import Data.Word (Word32, Word8)

import Text.Regex.Pike.AST (AssertKind (..))
import Text.Regex.Pike.Program
import Text.Regex.Pike.Prefilter (findCandidate, isCandidateAt)
import Text.Regex.Pike.Unicode (isWordChar, isWordCharAscii)
import Text.Regex.Pike.Utf8 (countCps, decodeAt, decodePrev)

-- | A successful match: capture slot values in byte offsets and
-- code-point offsets (@-1@ is unset), and the number of thread
-- steps executed.
data VMResult = VMResult
  { vmrByteCaps :: [Int]
  , vmrCharCaps :: [Int]
  , vmrSteps :: !Int
  }
  deriving (Eq, Show)

-- | How start positions are chosen during a search.
data SearchMode
  = -- | Inject the start thread only at the start position.
    Anchored
  | -- | Inject the start thread at every position.
    Unanchored
  | -- | Inject only at prefilter candidate positions, and skip
    -- directly to the next candidate while no thread is live.
    -- The search remains a single pass: every position is
    -- processed at most once.
    Prefiltered ![Word8] ![BS.ByteString]

-- | Run a search. Arguments: program, input (UTF-8), start byte
-- offset, start code-point offset, search mode, and light mode
-- (only the whole-match slots are tracked).
runVM ::
  Program -> BS.ByteString -> Int -> Int -> SearchMode -> Bool -> Maybe VMResult
runVM prog input startB startC mode light =
  fst (runVMCounted prog input startB startC mode light)

-- | Like 'runVM', but also returns the number of thread steps
-- executed, including when no match is found. The step count
-- is the machine-independent quantity bounded by $2(n+1)m$.
runVMCounted ::
  Program ->
  BS.ByteString ->
  Int ->
  Int ->
  SearchMode ->
  Bool ->
  (Maybe VMResult, Int)
runVMCounted prog input startB startC mode light = runST $ do
  let n = programSize prog
      slots = if light then 2 else progSlots prog
      insts = progInsts prog
      classes = progClasses prog
      longest = progLongest prog
      inputLen = BS.length input
      stackCap = 2 * n + 16
  clist0 <- MVU.new n :: ST s (MVU.MVector s Int)
  nlist0 <- MVU.new n :: ST s (MVU.MVector s Int)
  seen <- MVU.replicate n 0 :: ST s (MVU.MVector s Int)
  -- Capture rows are banked per thread list: a thread advanced
  -- into the next list must not overwrite the capture row of a
  -- same-pc thread still pending in the current list (its
  -- snapshot is taken later in the same pass).
  capsB0 <- MVU.replicate (n * slots) (-1) :: ST s (MVU.MVector s Int)
  capsC0 <- MVU.replicate (n * slots) (-1) :: ST s (MVU.MVector s Int)
  capsB1 <- MVU.replicate (n * slots) (-1) :: ST s (MVU.MVector s Int)
  capsC1 <- MVU.replicate (n * slots) (-1) :: ST s (MVU.MVector s Int)
  workB <- MVU.replicate slots (-1) :: ST s (MVU.MVector s Int)
  workC <- MVU.replicate slots (-1) :: ST s (MVU.MVector s Int)
  bestB <- MVU.replicate slots (-1) :: ST s (MVU.MVector s Int)
  bestC <- MVU.replicate slots (-1) :: ST s (MVU.MVector s Int)
  stackTag <- MVU.new stackCap :: ST s (MVU.MVector s Int)
  stackA <- MVU.new stackCap :: ST s (MVU.MVector s Int)
  stackB <- MVU.new stackCap :: ST s (MVU.MVector s Int)
  stackC <- MVU.new stackCap :: ST s (MVU.MVector s Int)
  let copyRow src dst rowOff = go 0
        where
          go s
            | s >= slots = pure ()
            | otherwise = do
                v <- MVU.unsafeRead src (rowOff + s)
                MVU.unsafeWrite dst s v
                go (s + 1)
      commitRow dstB dstC pc = go 0
        where
          go s
            | s >= slots = pure ()
            | otherwise = do
                vb <- MVU.unsafeRead workB s
                MVU.unsafeWrite dstB (pc * slots + s) vb
                vc <- MVU.unsafeRead workC s
                MVU.unsafeWrite dstC (pc * slots + s) vc
                go (s + 1)
      snapshot srcB srcC pc = go 0
        where
          go s
            | s >= slots = pure ()
            | otherwise = do
                vb <- MVU.unsafeRead srcB (pc * slots + s)
                MVU.unsafeWrite bestB s vb
                vc <- MVU.unsafeRead srcC (pc * slots + s)
                MVU.unsafeWrite bestC s vc
                go (s + 1)
      pushPc sp pc = do
        MVU.unsafeWrite stackTag sp 0
        MVU.unsafeWrite stackA sp pc
      addThread dstB dstC srcB srcC list gen len0 pc0 srcRow posB posC prevCp nextCp nextNextCp = do
        if srcRow < 0
          then do
            MVU.set workB (-1)
            MVU.set workC (-1)
          else do
            copyRow srcB workB (srcRow * slots)
            copyRow srcC workC (srcRow * slots)
        pushPc 0 pc0
        closure list gen 1 len0
        where
          atStart = posB == 0
          atEnd = posB >= inputLen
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
                    MVU.unsafeWrite workB slot oldB
                    MVU.unsafeWrite workC slot oldC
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
                                MVU.unsafeWrite stackTag sp' 1
                                MVU.unsafeWrite stackA sp' s
                                MVU.unsafeWrite stackB sp' oldB
                                MVU.unsafeWrite stackC sp' oldC
                                MVU.unsafeWrite workB s posB
                                MVU.unsafeWrite workC s posC
                                pushPc (sp' + 1) (pc + 1)
                                closure lst g (sp' + 2) len
                          IAssert kind
                            | evalAssert
                                kind
                                prevCp
                                nextCp
                                nextNextCp
                                atStart
                                atEnd -> do
                                pushPc sp' (pc + 1)
                                closure lst g (sp' + 1) len
                            | otherwise -> closure lst g sp' len
            where
              commit pc = do
                commitRow dstB dstC pc
                MVU.unsafeWrite lst len pc
                closure lst g (sp - 1) (len + 1)
      process clist clistB clistC clistLen nlist nlistB nlistC ngen bp cpCount nextCp nextLen nextNextCp nextNextNextCp steps0 =
        go 0 0 False steps0
        where
          posB' = bp + nextLen
          posC' = cpCount + 1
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
                    snapshot clistB clistC pc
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
                    clistB
                    clistC
                    nlist
                    ngen
                    nlen
                    (pc + 1)
                    pc
                    posB'
                    posC'
                    nextCp
                    nextNextCp
                    nextNextNextCp
                go (i + 1) nlen' matched (steps + 1)
      finish matched steps
        | not matched = pure (Nothing, steps)
        | otherwise = do
            bs <- VU.toList <$> VU.freeze bestB
            cs <- VU.toList <$> VU.freeze bestC
            pure (Just (VMResult bs cs steps), steps)
      loop clist clistB clistC nlist nlistB nlistC !gen !bp !cpCount !prevCp !clistLen !matched !steps
        | gen > 1000000000000 = do
            MVU.set seen 0
            loop clist clistB clistC nlist nlistB nlistC 1 bp cpCount prevCp clistLen matched steps
        | clistLen == 0 && not matched, Prefiltered fbs pfs <- mode =
            case findCandidate fbs pfs input bp of
              Nothing -> finish False steps
              Just cand
                | cand > bp ->
                    loop
                      clist
                      clistB
                      clistC
                      nlist
                      nlistB
                      nlistC
                      gen
                      cand
                      (cpCount + countCps input bp cand)
                      (prevCpAt cand)
                      0
                      matched
                      steps
                | otherwise -> stepHere
        | otherwise = stepHere
        where
          stepHere = do
            let (nextCp, nextLen) = case decodeAt input bp of
                  Just (c, l) -> (fromIntegral c, l)
                  Nothing -> (-1, 0)
                nextNextCp = cpAt (bp + nextLen)
                nextNextNextCp =
                  if nextNextCp < 0
                    then -1
                    else cpAt (bp + nextLen + cpLenAt (bp + nextLen))
                atEnd = bp >= inputLen
                injectHere = case mode of
                  Anchored -> bp == startB
                  Unanchored -> True
                  Prefiltered fbs pfs -> isCandidateAt fbs pfs input bp
            clistLen1 <-
              if not matched && injectHere
                then
                  addThread
                    clistB
                    clistC
                    clistB
                    clistC
                    clist
                    gen
                    clistLen
                    0
                    (-1)
                    bp
                    cpCount
                    prevCp
                    nextCp
                    nextNextCp
                else pure clistLen
            (nlistLen, matchedNow, steps') <-
              process
                clist
                clistB
                clistC
                clistLen1
                nlist
                nlistB
                nlistC
                (gen + 1)
                bp
                cpCount
                nextCp
                nextLen
                nextNextCp
                nextNextNextCp
                steps
            let matched' = matched || matchedNow
            if atEnd
              then finish matched' steps'
              else
                if nlistLen == 0 && (matched' || isAnchored)
                  then finish matched' steps'
                  else
                    loop
                      nlist
                      nlistB
                      nlistC
                      clist
                      clistB
                      clistC
                      (gen + 1)
                      (bp + nextLen)
                      (cpCount + 1)
                      nextCp
                      nlistLen
                      matched'
                      steps'
      isAnchored = case mode of
        Anchored -> True
        _ -> False
      prevCpAt pos = case decodePrev input pos of
        Just c -> fromIntegral c
        Nothing -> -1
      cpAt pos = case decodeAt input pos of
        Just (c, _) -> fromIntegral c
        Nothing -> -1
      cpLenAt pos = case decodeAt input pos of
        Just (_, l) -> l
        Nothing -> 0
      startPrev = case decodePrev input startB of
        Just c -> fromIntegral c
        Nothing -> -1
  loop clist0 capsB0 capsC0 nlist0 capsB1 capsC1 1 startB startC startPrev 0 False 0

evalAssert ::
  AssertKind -> Int -> Int -> Int -> Bool -> Bool -> Bool
evalAssert kind prevCp nextCp _nextNextCp atStart atEnd =
  case kind of
    AStartText -> atStart
    AEndText -> atEnd
    AStartLine crlf ->
      atStart || prevCp == 10 || (crlf && prevCp == 13 && nextCp /= 10)
    AEndLine crlf ->
      atEnd
        || (nextCp == 10 && not (crlf && prevCp == 13))
        || (crlf && nextCp == 13)
    AWordBoundary uni -> isW uni prevCp /= isW uni nextCp
    ANotWordBoundary uni -> isW uni prevCp == isW uni nextCp
    AWordStart uni -> not (isW uni prevCp) && isW uni nextCp
    AWordEnd uni -> isW uni prevCp && not (isW uni nextCp)
    AWordStartHalf uni -> not (isW uni prevCp)
    AWordEndHalf uni -> not (isW uni nextCp)
  where
    isW _ (-1) = False
    isW uni cp
      | uni = isWordChar (fromIntegral cp :: Word32)
      | otherwise = isWordCharAscii (fromIntegral cp :: Word32)
{-# INLINE evalAssert #-}
