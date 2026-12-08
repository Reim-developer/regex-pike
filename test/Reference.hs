{-# LANGUAGE OverloadedStrings #-}

-- | Independent reference matcher for the canonical
-- differential.
--
-- The reference implements the documented canonical-mode
-- semantics directly, by backtracking over the decomposed
-- stream: pattern atoms match decomposed code-point
-- sequences (marks as multisets within a segment, full-fold
-- feeds under case-insensitive matching), match boundaries
-- align to canonical and original boundaries, and capture
-- boundaries align to original boundaries. It shares the
-- parser and the Unicode tables with the library, but none
-- of the compiler, automaton, VM, or DFA machinery, so
-- agreement is evidence about the matching semantics.
--
-- Only the pattern subset produced by the canonical
-- generator is supported: literals, explicit-member classes,
-- dot, groups, alternation, and quantifiers. Anything else
-- makes 'refFindAll' return 'Nothing' (case skipped).
module Reference
  ( RefMatch (..)
  , refFindAll
  ) where

import qualified Data.ByteString as BS
import Data.List (sortBy)
import Data.Maybe (isJust)
import qualified Data.Map.Strict as Map
import Data.Ord (comparing)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Vector as V
import Data.Word (Word32)

import Text.Regex.Pike.Internal
  ( Ast (..)
  , ClassExpr (..)
  , Greed (..)
  , Pipeline (..)
  , cccOf
  , decomposeCp
  , defaultFlags
  , parsePattern
  , pipelineCp
  , rangesToList
  )

data RefMatch = RefMatch
  { rmSpan :: (Int, Int)
  , rmCharSpan :: (Int, Int)
  , rmCaptures :: [Maybe (Int, Int)]
  , rmCharCaptures :: [Maybe (Int, Int)]
  }
  deriving (Eq, Show)

-- Stream code point with the index of its original code
-- point.
data SCp = SCp
  { scCp :: !Word32
  , scOrig :: !Int
  }

data Ctx = Ctx
  { ctxStream :: V.Vector SCp
  , ctxLen :: !Int
  , ctxOrigCps :: [Word32]
  , ctxByteOffs :: [Int]
  , ctxGroups :: !Int
  , -- | Cumulative stream-entry counts per original code
    -- point: entry @k@ counts entries of code points
    -- @[0,k)@.
    ctxCounts :: V.Vector Int
  , -- | One plus the greatest owner before each position.
    ctxMaxBefore :: V.Vector Int
  , -- | Whether each position is an original boundary (no
    -- original code point straddles it).
    ctxReportable :: V.Vector Bool
  }

type Caps = Map.Map Int (Maybe (Int, Int))

-- | Reference find-all. 'Nothing' means the pattern is
-- outside the supported subset or the step budget ran out.
refFindAll :: T.Text -> T.Text -> Maybe [RefMatch]
refFindAll pat txt = do
  (ast, groups, _) <-
    either (const Nothing) Just (parsePattern defaultFlags (TE.encodeUtf8 pat))
  let origCps = map (fromIntegral . fromEnum) (T.unpack txt)
      pieces = map decomposeCp origCps
      stream =
        canonicalOrder
          [ SCp d i
          | (i, seq') <- zip [0 ..] pieces
          , d <- seq'
          ]
      owners = map scOrig stream
      ctx =
        Ctx
          { ctxStream = V.fromList stream
          , ctxLen = length stream
          , ctxOrigCps = origCps
          , ctxByteOffs = byteOffsets txt
          , ctxGroups = groups
          , ctxCounts =
              V.fromList (scanl (+) 0 (map length pieces))
          , ctxMaxBefore =
              V.fromList
                (scanl (\acc o -> max acc (o + 1)) 0 owners)
          , ctxReportable =
              let firstIdx =
                    V.accumulate
                      min
                      (V.replicate (length origCps) (length stream + 1))
                      (V.fromList (zip owners [0 ..]))
                  lastIdx =
                    V.accumulate
                      max
                      (V.replicate (length origCps) (-1))
                      (V.fromList (zip owners [0 ..]))
                  lastAtFirst =
                    V.accumulate
                      max
                      (V.replicate (length stream + 1) (-1))
                      ( V.fromList
                          [ (firstIdx V.! c, lastIdx V.! c)
                          | c <- [0 .. length origCps - 1]
                          ]
                      )
                  prefixMax = V.scanl max (-1) lastAtFirst
               in V.generate
                    (length stream + 1)
                    (\p -> prefixMax V.! p < p)
          }
  if supportedAst ast
    then do
      (matches, _) <- findAll ctx ast 0 Nothing (budgetFor ctx)
      pure (map (toRefMatch ctx) matches)
    else Nothing

-- The budget bounds reference backtracking per case.
-- Cases that exhaust it are skipped by the differential;
-- the budget is sized so budget-burning cases stay cheap
-- while ordinary generated cases finish far below it.
budgetFor :: Ctx -> Int
budgetFor ctx = 100000 + 5000 * ctxLen ctx

byteOffsets :: T.Text -> [Int]
byteOffsets txt =
  scanl (+) 0 [BS.length (TE.encodeUtf8 (T.singleton c)) | c <- T.unpack txt]

toRefMatch :: Ctx -> (Int, Int, Caps) -> RefMatch
toRefMatch ctx (s, e, caps) =
  RefMatch
    { rmSpan = byteSpan (s, e)
    , rmCharSpan = charSpan (s, e)
    , rmCaptures = [byteSpan <$> capOf i | i <- [0 .. ctxGroups ctx]]
    , rmCharCaptures = [charSpan <$> capOf i | i <- [0 .. ctxGroups ctx]]
    }
  where
    capOf 0 = Just (s, e)
    capOf i = Map.findWithDefault Nothing i caps
    charSpan (a, b)
      | a >= b =
          let k = ctxMaxBefore ctx V.! a in (k, k)
      | otherwise =
          let owners =
                V.map scOrig (V.slice a (b - a) (ctxStream ctx))
           in (V.minimum owners, V.maximum owners + 1)
    byteSpan p =
      let (lo, hi) = charSpan p
       in (ctxByteOffs ctx !! lo, ctxByteOffs ctx !! hi)

-- Place the combining marks of each normalization segment
-- in canonical order (stable sort by combining class),
-- mirroring the engine's stream construction.
canonicalOrder :: [SCp] -> [SCp]
canonicalOrder = concatMap orderSegment . segments
  where
    segments [] = []
    segments (e : es)
      | cccOf (scCp e) == 0 =
          let (marks, rest) = span (\x -> cccOf (scCp x) /= 0) es
           in (e : marks) : segments rest
      | otherwise =
          let (marks, rest) = span (\x -> cccOf (scCp x) /= 0) (e : es)
           in marks : segments rest
    orderSegment [] = []
    orderSegment (e : es)
      | cccOf (scCp e) == 0 = e : sortBy (comparing (cccOf . scCp)) es
      | otherwise = sortBy (comparing (cccOf . scCp)) (e : es)

-- An original boundary: no original code point has stream
-- entries on both sides of the position.
origBoundary :: Ctx -> Int -> Bool
origBoundary ctx p = ctxReportable ctx V.! p

canonicalBoundary :: Ctx -> Int -> Bool
canonicalBoundary ctx p =
  p == 0
    || p >= ctxLen ctx
    || cccOf (scCp (ctxStream ctx V.! p)) == 0

-- A canonical unit boundary: a canonical boundary that
-- does not split a Hangul jamo sequence (V after L, or T
-- after an L+V pair). A bare V does not chain to T.
unitBoundary :: Ctx -> Int -> Bool
unitBoundary ctx p = canonicalBoundary ctx p && not (hangulChain p)
  where
    cpAt i = scCp (ctxStream ctx V.! i)
    hangulChain q
      | q <= 0 || q >= ctxLen ctx = False
      | isV (cpAt q) && isL (cpAt (q - 1)) = True
      | isT (cpAt q) && isV (cpAt (q - 1)) && q >= 2 && isL (cpAt (q - 2)) = True
      | otherwise = False
    isL x = x >= 0x1100 && x < 0x1160
    isV x = x >= 0x1160 && x < 0x11A8
    isT x = x >= 0x11A8 && x < 0x1200

nextOrigBoundary :: Ctx -> Int -> Int
nextOrigBoundary ctx p =
  let k = ctxMaxBefore ctx V.! p
      at j = ctxCounts ctx V.! min (length (ctxOrigCps ctx)) j
   in if at k > p then at k else at (k + 1)

-- The matcher returns the remaining budget alongside the
-- result so failed paths also consume budget.
type Res = (Maybe (Int, Caps), Int)

findAll ::
  Ctx -> Ast -> Int -> Maybe Int -> Int -> Maybe ([(Int, Int, Caps)], Int)
findAll ctx ast pos lastEnd budget
  | budget <= 0 = Nothing
  | otherwise = case searchFrom ctx ast pos budget of
      -- Budget exhaustion must not masquerade as a
      -- no-match result: it skips the case instead.
      (Nothing, budget')
        | budget' <= 0 -> Nothing
        | otherwise -> Just ([], budget')
      (Just (s, e, caps), budget')
        | s == e && lastEnd == Just e ->
            findAll ctx ast (nextOrigBoundary ctx e) lastEnd budget'
        | otherwise -> do
            (rest, budget'') <-
              findAll
                ctx
                ast
                (if s == e then nextOrigBoundary ctx e else e)
                (Just e)
                budget'
            pure ((s, e, caps) : rest, budget'')

searchFrom :: Ctx -> Ast -> Int -> Int -> (Maybe (Int, Int, Caps), Int)
searchFrom ctx ast pos budget
  | pos > ctxLen ctx || budget <= 0 = (Nothing, budget)
  | origBoundary ctx pos && canonicalBoundary ctx pos =
      case matchAst ctx ast pos Map.empty finish (budget - 1) of
        (Just (e, caps), budget') -> (Just (pos, e, caps), budget')
        (Nothing, budget') -> searchFrom ctx ast (pos + 1) budget'
  | otherwise = searchFrom ctx ast (pos + 1) (budget - 1)
  where
    finish e caps budget'
      | origBoundary ctx e && canonicalBoundary ctx e =
          (Just (e, caps), budget')
      | otherwise = (Nothing, budget')

type Cont = Int -> Caps -> Int -> Res

matchAst :: Ctx -> Ast -> Int -> Caps -> Cont -> Int -> Res
matchAst ctx ast pos caps k budget
  | budget <= 0 = (Nothing, budget)
  | otherwise = case ast of
      AEmpty -> k pos caps (budget - 1)
      AConcat es -> matchConcat ctx es pos caps k (budget - 1)
      AAlt es -> tryBranches es (budget - 1)
      AGroup e -> matchAst ctx e pos caps k (budget - 1)
      ACapture i _ e
        | origBoundary ctx pos ->
            matchAst ctx e pos caps saveEnd (budget - 1)
        | otherwise -> (Nothing, budget - 1)
        where
          saveEnd end caps' budget'
            | origBoundary ctx end =
                k end (Map.insert i (Just (pos, end)) caps') budget'
            | otherwise = (Nothing, budget')
      ARepeat e mn mx greed _ ->
        matchRepeat ctx e mn mx greed 0 pos caps k (budget - 1)
      ALit c ci uni -> matchRun ctx [c] ci uni pos caps k (budget - 1)
      AClass expr ci uni -> matchClass ctx expr ci uni pos caps k (budget - 1)
      AAny dotAll _ -> matchDot ctx dotAll pos caps k (budget - 1)
      _ -> (Nothing, budget - 1)
  where
    tryBranches [] b = (Nothing, b)
    tryBranches (e : es) b =
      case matchAst ctx e pos caps k b of
        (Just r, b') -> (Just r, b')
        (Nothing, b') -> tryBranches es b'

matchConcat :: Ctx -> [Ast] -> Int -> Caps -> Cont -> Int -> Res
matchConcat _ [] pos caps k budget = k pos caps budget
matchConcat ctx (ALit c ci uni : rest) pos caps k budget =
  let (run, rest') = collectRun ci uni rest
   in matchRun
        ctx
        (c : run)
        ci
        uni
        pos
        caps
        (\p caps' b -> matchConcat ctx rest' p caps' k b)
        budget
  where
    collectRun _ _ [] = ([], [])
    collectRun ci' uni' (ALit c' ci'' uni'' : more)
      | ci' == ci'' && uni' == uni'' =
          let (run', rest'') = collectRun ci' uni' more
           in (c' : run', rest'')
    collectRun _ _ items = ([], items)
matchConcat ctx (e : rest) pos caps k budget =
  matchAst
    ctx
    e
    pos
    caps
    (\p caps' b -> matchConcat ctx rest p caps' k b)
    budget

matchRepeat ::
  Ctx ->
  Ast ->
  Int ->
  Maybe Int ->
  Greed ->
  Int ->
  Int ->
  Caps ->
  Cont ->
  Int ->
  Res
matchRepeat ctx e mn mx greed count pos caps k budget
  | budget <= 0 = (Nothing, budget)
  | otherwise = case greed of
      Greedy -> tryMore (budget - 1) `orElse` tryStop
      Lazy -> tryStop (budget - 1) `orElse` tryMore
  where
    -- The remaining budget threads through failed
    -- alternatives: discarding it would let backtracking
    -- burn unbounded time without exhausting the budget.
    orElse (Just r, b) _ = (Just r, b)
    orElse (Nothing, b) other = other b
    tryStop b
      | count >= mn = k pos caps b
      | otherwise = (Nothing, b)
    tryMore b
      | maybe False (count >=) mx = (Nothing, b)
      | otherwise = matchAst ctx e pos caps next b
      where
        next p caps' b'
          -- An iteration that makes no progress commits its
          -- captures only while the minimum count is unmet
          -- (Pike VM semantics: the loop-back thread of an
          -- empty iteration is discarded once the minimum
          -- is satisfied, so (a?)*b on "aab" keeps (1,2),
          -- while (a?)+ on "" keeps (0,0)).
          | p == pos && count >= mn = k p caps b'
          | p == pos =
              matchRepeat ctx e mn mx greed (count + 1) p caps' k b'
          | otherwise =
              matchRepeat ctx e mn mx greed (count + 1) p caps' k b'

-- Segments: (starter, marks sorted by (ccc, cp)).
type Segment = (Maybe Word32, [Word32])

segmentize :: [Word32] -> [Segment]
segmentize cps = map sortMarks (foldl step [] cps)
  where
    step segs cp
      | cccOf cp == 0 = segs ++ [(Just cp, [])]
      | otherwise = case segs of
          [] -> [(Nothing, [cp])]
          _ -> case reverse segs of
            ((starter, marks) : revInit) ->
              reverse revInit ++ [(starter, marks ++ [cp])]
            [] -> [(Nothing, [cp])]
    sortMarks (s, marks) =
      (s, sortBy (comparing (\m -> (cccOf m, m))) marks)

-- Match a segment sequence at a stream position. Under
-- case-insensitive matching each stream code point feeds
-- its full-fold sequence; a feed that overshoots the
-- segment sequence fails.
matchSegments :: Ctx -> Bool -> [Segment] -> Int -> Maybe Int
matchSegments ctx ci segments pos = go (normalize segments) pos
  where
    normalize ((Nothing, []) : rest) = normalize rest
    normalize segs = segs
    go [] p = Just p
    go segs p
      | p >= ctxLen ctx = Nothing
      | otherwise =
          let cp = scCp (ctxStream ctx V.! p)
              feed = if ci then pipelineCp PipeCaseless cp else [cp]
           in case applyFeed segs feed of
                Nothing -> Nothing
                Just segs' -> go (normalize segs') (p + 1)
    applyFeed segs [] = Just segs
    applyFeed [] (_ : _) = Nothing
    applyFeed ((starter, marks) : rest) (f : fs)
      | Just f == starter = applyFeed ((Nothing, marks) : rest) fs
      | starter == Nothing && f `elem` marks =
          applyFeed ((Nothing, removeOne f marks) : rest) fs
      | starter == Nothing && null marks = applyFeed rest (f : fs)
      | otherwise = Nothing
    removeOne _ [] = []
    removeOne x (y : ys)
      | x == y = ys
      | otherwise = y : removeOne x ys

matchRun ::
  Ctx -> [Word32] -> Bool -> Bool -> Int -> Caps -> Cont -> Int -> Res
matchRun ctx runCps ci uni pos caps k budget
  | not uni = (Nothing, budget)
  | otherwise =
      let pipe = if ci then PipeCaseless else PipeCanonical
          segments = segmentize (concatMap (pipelineCp pipe) runCps)
       in case matchSegments ctx ci segments pos of
            Nothing -> (Nothing, budget)
            Just p -> k p caps budget

matchClass ::
  Ctx -> ClassExpr -> Bool -> Bool -> Int -> Caps -> Cont -> Int -> Res
matchClass ctx expr ci uni pos caps k budget
  | not uni = (Nothing, budget)
  | otherwise = case classMembers expr of
      Nothing -> (Nothing, budget)
      Just members
        | length members > 5000 -> (Nothing, budget)
        | otherwise ->
            let pipe = if ci then PipeCaseless else PipeCanonical
                memberSegs =
                  [segmentize (pipelineCp pipe m) | m <- members]
                ends =
                  [ e
                  | segs <- memberSegs
                  , Just e <- [matchSegments ctx ci segs pos]
                  ]
                -- Longer member matches win; shorter ones
                -- remain available when the continuation
                -- fails.
                tryEnds [] b = (Nothing, b)
                tryEnds (e : es) b = case k e caps b of
                  (Just r, b') -> (Just r, b')
                  (Nothing, b') -> tryEnds es b'
             in tryEnds (sortBy (flip compare) (distinct ends)) budget

-- | Member code points of a supported class expression:
-- explicit ranges and unions of them. Anything else is
-- outside the reference subset.
classMembers :: ClassExpr -> Maybe [Word32]
classMembers (CERanges ranges) = Just (rangesToList ranges)
classMembers (CEUnion es) = concat <$> traverse classMembers es
classMembers _ = Nothing

-- | Whether every class in the pattern is inside the
-- reference subset. Unsupported patterns skip the case
-- instead of judging it as a non-match.
supportedAst :: Ast -> Bool
supportedAst ast = case ast of
  AEmpty -> True
  AConcat es -> all supportedAst es
  AAlt es -> all supportedAst es
  AGroup e -> supportedAst e
  ACapture _ _ e -> supportedAst e
  ARepeat e _ _ _ _ -> supportedAst e
  ALit _ _ uni -> uni
  AClass expr _ uni -> uni && isJust (classMembers expr)
  AAny _ _ -> True
  AAssert _ -> False
  AFrag _ -> False
  AGraphemeCluster _ _ -> False

distinct :: Eq a => [a] -> [a]
distinct = foldr (\x acc -> if x `elem` acc then acc else x : acc) []

matchDot :: Ctx -> Bool -> Int -> Caps -> Cont -> Int -> Res
matchDot ctx dotAll pos caps k budget
  | pos >= ctxLen ctx = (Nothing, budget)
  | not dotAll && scCp (ctxStream ctx V.! pos) == 10 = (Nothing, budget)
  | otherwise = k (consume (pos + 1)) caps budget
  where
    consume p
      | p >= ctxLen ctx = p
      | unitBoundary ctx p = p
      | otherwise = consume (p + 1)
