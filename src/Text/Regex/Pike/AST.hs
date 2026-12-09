-- | Pattern abstract syntax and compile-time analyses.
--
-- Flags are resolved during parsing: each literal, class, dot, and
-- assertion node carries the flag values in effect at its position.
-- Size estimation uses saturating arithmetic so that expansion
-- blowup is detected before any instruction is emitted.
module Text.Regex.Pike.AST
  ( Flags (..)
  , defaultFlags
  , Greed (..)
  , AssertKind (..)
  , ClassExpr (..)
  , Ast (..)
  , FragData (..)
  , FragSegment (..)
  , FoldMode (..)
  , normalizeRepetitions
  , astSize
  , largestRepeatSpan
  , nullable
  , anchoredAst
  , exactLiteral
  , streamPrefixes
  , firstCps
  , streamLenRange
  , requiredLiteral
  ) where

import qualified Data.Text as T
import Data.Word (Word32)

import Text.Regex.Pike.Error (Span (..))
import Text.Regex.Pike.Unicode.Folding (foldOrbit)
import Text.Regex.Pike.Unicode.Normalization (decomposeCp)
import Text.Regex.Pike.Unicode.Ranges (Ranges)

-- | Pattern flags: @i@, @m@, @s@, @x@, @U@, @u@, @R@.
data Flags = Flags
  { fCaseInsensitive :: !Bool
  , fMultiLine :: !Bool
  , fDotAll :: !Bool
  , fIgnoreWhitespace :: !Bool
  , fSwapGreed :: !Bool
  , fUnicode :: !Bool
  , fCRLF :: !Bool
  }
  deriving (Eq, Show)

-- | The flag state at pattern start: Unicode mode on,
-- every other flag off.
defaultFlags :: Flags
defaultFlags =
  Flags
    { fCaseInsensitive = False
    , fMultiLine = False
    , fDotAll = False
    , fIgnoreWhitespace = False
    , fSwapGreed = False
    , fUnicode = True
    , fCRLF = False
    }

-- | Repetition preference: 'Greedy' prefers more
-- iterations, 'Lazy' prefers fewer.
data Greed = Greedy | Lazy
  deriving (Eq, Show)

-- | Zero-width assertions. The boolean payloads are the CRLF mode
-- for line assertions and the Unicode mode for word assertions.
-- The boundary assertions over stream positions
-- ('AOrigBoundary', 'AGraphemeBoundary', 'AWordBoundaryUax',
-- 'ASentenceBoundary') are evaluated against the boundary
-- arrays of the input stream; 'AOrigBoundary' and
-- 'ANotOrigBoundary' are internal (emitted by the compiler for
-- fragment boundaries, never parsed).
data AssertKind
  = AStartText
  | AEndText
  | AStartLine !Bool
  | AEndLine !Bool
  | AWordBoundary !Bool
  | ANotWordBoundary !Bool
  | AWordStart !Bool
  | AWordEnd !Bool
  | AWordStartHalf !Bool
  | AWordEndHalf !Bool
  | -- | At an original code-point boundary of the stream.
    AOrigBoundary
  | -- | Inside the decomposition of one original code point.
    ANotOrigBoundary
  | -- | At a canonical boundary: the stream position does not
    -- split a starter from its combining marks (the next
    -- stream code point is a starter, or the position is at
    -- an edge of the stream). Match and capture boundaries
    -- in canonical mode align to canonical boundaries.
    ACanonicalBoundary
  | ANotCanonicalBoundary
  | -- | At a canonical unit boundary: a canonical boundary
    -- that does not split a Hangul jamo sequence (L+V or
    -- LV+T). The dot in canonical mode consumes one
    -- canonical unit.
    AUnitBoundary
  | ANotUnitBoundary
  | -- | At an extended grapheme cluster boundary (@\\b{g}@).
    AGraphemeBoundary
  | ANotGraphemeBoundary
  | -- | At a UAX #29 default word boundary (@\\b{w}@).
    AWordBoundaryUax
  | ANotWordBoundaryUax
  | -- | At a UAX #29 default sentence boundary (@\\b{s}@).
    ASentenceBoundary
  | ANotSentenceBoundary
  deriving (Eq, Ord, Show)

-- | Character-class expressions. Set operations are resolved to
-- ranges by the compiler.
data ClassExpr
  = CERanges !Ranges
  | CEUnion ![ClassExpr]
  | CEInter !ClassExpr !ClassExpr
  | CEDiff !ClassExpr !ClassExpr
  | CESymDiff !ClassExpr !ClassExpr
  | CENeg !ClassExpr
  | CEProperty !T.Text !Span
  | CEPosix !T.Text !Bool
  | -- | A literal string item (@\\q{...}@), matched as a unit.
    CEString ![Word32] !Span
  deriving (Eq, Ord, Show)

-- | How a fragment's code points are matched against the
-- stream.
data FoldMode
  = -- | Exact code-point equality (decomposed alphabet).
    FoldNone
  | -- | Simple case folding: a stream code point matches a
    -- pattern code point when their simple folds agree.
    FoldSimple
  | -- | Full case folding: stream code points are matched by
    -- feeding their full fold sequences into the segment
    -- automaton (UAX #21 composition boundaries).
    FoldFull
  deriving (Eq, Ord, Show)

-- | One normalization segment of a fragment: an optional
-- starter and its combining marks in canonical order.
data FragSegment = FragSegment
  { fragStarter :: !(Maybe Word32)
  , fragMarks :: ![Word32]
  }
  deriving (Eq, Ord, Show)

-- | A transformed literal run (see
-- "Text.Regex.Pike.Transform").
data FragData
  = -- | Segment automata over the stream alphabet. The boolean
    -- is 'True' when segment marks must be consumed in the
    -- given order (canonical equivalence off); 'False' when
    -- marks match as a multiset in any order.
    FragSegments ![FragSegment] !FoldMode !Bool
  | -- | Exact original code points (non-Unicode mode): each
    -- position lists the acceptable original code points
    -- (ASCII case orbit when case-insensitive).
    FragExact ![[Word32]]
  deriving (Eq, Ord, Show)

-- | The pattern abstract syntax tree produced by the
-- parser and rewritten by the transform.
data Ast
  = AEmpty
  | -- | Literal code point, with case-insensitive and Unicode flags.
    ALit !Word32 !Bool !Bool
  | -- | Dot, with dot-all and CRLF flags.
    AAny !Bool !Bool
  | -- | Character class, with case-insensitive and Unicode flags.
    AClass !ClassExpr !Bool !Bool
  | AConcat ![Ast]
  | AAlt ![Ast]
  | -- | Repetition: minimum, maximum ('Nothing' is unbounded),
    -- greed, and the span of the quantifier.
    ARepeat !Ast !Int !(Maybe Int) !Greed !Span
  | ACapture !Int !(Maybe T.Text) !Ast
  | AAssert !AssertKind
  | -- | Transformed literal run.
    AFrag !FragData
  | -- | Non-capturing group (from @\\N{...}@ sequences).
    AGroup !Ast
  | -- | Extended grapheme cluster (@\\X@), with dot-all and
    -- CRLF flags restricting the cluster's first code point.
    AGraphemeCluster !Bool !Bool
  deriving (Eq, Show)

-- | Normalize repetitions and report the capture-group indices
-- that remain live.
--
-- A repetition with minimum and maximum zero matches only the
-- empty string, so its subexpression is dropped entirely:
-- capture groups inside it never participate and do not extend
-- the reported group count. A repetition whose subexpression
-- can match only the empty string is clamped to at most one
-- iteration, since further iterations at the same position
-- cannot change the outcome. A repetition of exactly one is
-- replaced by its subexpression.
normalizeRepetitions :: Ast -> (Ast, [Int])
normalizeRepetitions = go
  where
    go AEmpty = (AEmpty, [])
    go (ALit c ci uni) = (ALit c ci uni, [])
    go (AAny da crlf) = (AAny da crlf, [])
    go (AClass ce ci uni) = (AClass ce ci uni, [])
    go (AAssert k) = (AAssert k, [])
    go (ACapture i name e) =
      let (e', live) = go e
       in (ACapture i name e', i : live)
    go (AGroup e) =
      let (e', live) = go e
       in (AGroup e', live)
    go (AFrag fd) = (AFrag fd, [])
    go (AGraphemeCluster d c) = (AGraphemeCluster d c, [])
    go (AConcat es) =
      let (es', lives) = unzip (map go es)
       in (AConcat es', concat lives)
    go (AAlt es) =
      let (es', lives) = unzip (map go es)
       in (AAlt es', concat lives)
    go (ARepeat e n mx g sp) =
      let (e', live) = go e
          (n', mx')
            | maximumLen e' == Just 0 =
                (min n 1, Just (maybe 1 (min 1) mx))
            | otherwise = (n, mx)
       in if n' == 0 && mx' == Just 0
            then (AEmpty, [])
            else
              if n' == 1 && mx' == Just 1
                then (e', live)
                else (ARepeat e' n' mx' g sp, live)

-- | Maximum matched length in code points, when bounded.
-- 'Nothing' means unbounded or unknown; only an exact
-- @'Just' 0@ result is used, for the repetition clamp above.
maximumLen :: Ast -> Maybe Int
maximumLen AEmpty = Just 0
maximumLen (ALit _ _ _) = Just 1
maximumLen (AAny _ _) = Just 1
maximumLen (AClass _ _ _) = Just 1
maximumLen (AAssert _) = Just 0
maximumLen (ACapture _ _ e) = maximumLen e
maximumLen (AGroup e) = maximumLen e
maximumLen (AFrag _) = Nothing
maximumLen (AGraphemeCluster _ _) = Nothing
maximumLen (AConcat es) = sum <$> traverse maximumLen es
maximumLen (AAlt es) =
  case traverse maximumLen es of
    Just [] -> Just 0
    Just ns -> Just (maximum ns)
    Nothing -> Nothing
maximumLen (ARepeat e _ mx _ _) =
  case maximumLen e of
    Just 0 -> Just 0
    Just m -> (* m) <$> mx
    Nothing -> Nothing

-- | Estimated instruction count, saturated at @cap + 1@. The
-- first argument bounds the instruction count of a class atom
-- from its resolved ranges, and the second bounds a fragment
-- automaton; both are computed by the compiler, which
-- resolves classes and builds automata before estimating.
-- The third argument decides whether a repetition body
-- compiles to a single counter instruction.
astSize ::
  (ClassExpr -> Bool -> Bool -> Int) ->
  (FragData -> Int) ->
  (Ast -> Bool) ->
  Int ->
  Ast ->
  Int
astSize classSize fragBound counterOk cap = go
  where
    sat = cap + 1
    add a b = min sat (a + b)
    mul a b
      | a == 0 || b == 0 = 0
      | a > sat `div` b = sat
      | otherwise = min sat (a * b)
    go AEmpty = 0
    go (ALit _ _ _) = 1
    go (AAny _ _) = 8
    go (AClass expr ci uni) = classSize expr ci uni
    go (AAssert _) = 1
    go (AFrag fd) = fragBound fd
    go (AGroup e) = go e
    go (AGraphemeCluster _ _) = 24
    go (ACapture _ _ e) = add 6 (go e)
    go (AConcat es) = foldl add 0 (map go es)
    go (AAlt es) =
      add (foldl add 0 (map go es)) (2 * max 0 (length es - 1))
    go (ARepeat e n mx _ _)
      | counterOk e = 1
      | otherwise =
          let s = go e
           in case mx of
            -- {n,} emits n copies whose last copy loops
            -- (one loop split); {0,} is a star (entry and
            -- loop splits around one copy).
            Nothing
              | n == 0 -> add s 2
              | otherwise -> add (mul s n) 1
            Just m -> add (mul s n) (mul (add s 1) (m - n))

-- | Span of the repetition contributing the largest estimated size.
largestRepeatSpan ::
  (ClassExpr -> Bool -> Bool -> Int) ->
  (FragData -> Int) ->
  (Ast -> Bool) ->
  Int ->
  Ast ->
  Maybe Span
largestRepeatSpan classSize fragBound counterOk cap ast =
  case candidates of
    [] -> Nothing
    _ -> Just (snd (maximum candidates))
  where
    candidates = collect ast
    collect (ARepeat e _ _ _ sp) =
      (astSize classSize fragBound counterOk cap (ARepeat e 0 Nothing Greedy sp), sp)
        : collect e
    collect (AConcat es) = concatMap collect es
    collect (AAlt es) = concatMap collect es
    collect (ACapture _ _ e) = collect e
    collect (AGroup e) = collect e
    collect _ = []

-- | Whether the pattern can match the empty string.
nullable :: Ast -> Bool
nullable AEmpty = True
nullable (ALit _ _ _) = False
nullable (AAny _ _) = False
nullable (AClass _ _ _) = False
nullable (AAssert _) = True
nullable (ACapture _ _ e) = nullable e
nullable (AGroup e) = nullable e
nullable (AFrag _) = False
nullable (AGraphemeCluster _ _) = False
nullable (AConcat es) = all nullable es
nullable (AAlt es) = any nullable es
nullable (ARepeat e n _ _ _) = n == 0 || nullable e

-- | Whether every match must start at the beginning of the text.
anchoredAst :: Ast -> Bool
anchoredAst (AAssert AStartText) = True
anchoredAst (ACapture _ _ e) = anchoredAst e
anchoredAst (AGroup e) = anchoredAst e
anchoredAst (AConcat (e : _)) = anchoredAst e
anchoredAst (AConcat []) = False
anchoredAst (AAlt es) = not (null es) && all anchoredAst es
anchoredAst (ARepeat e n _ _ _) = n >= 1 && anchoredAst e
anchoredAst _ = False

-- | The single stream code-point sequence matched by the
-- pattern, when there is one. The boolean selects the
-- canonical (decomposed) stream alphabet. Assertions are
-- ignored: the result is used for prefix computation, where
-- a zero-width prefix is sound.
exactLiteral :: Bool -> Ast -> Maybe [Word32]
exactLiteral _ AEmpty = Just []
exactLiteral canonical (ALit c False _) =
  Just (if canonical then decomposeCp c else [c])
exactLiteral _ (ALit _ True _) = Nothing
exactLiteral _ (AAssert _) = Just []
exactLiteral canonical (ACapture _ _ e) = exactLiteral canonical e
exactLiteral canonical (AGroup e) = exactLiteral canonical e
exactLiteral canonical (AConcat es) =
  concat <$> traverse (exactLiteral canonical) es
exactLiteral canonical (AAlt [e]) = exactLiteral canonical e
exactLiteral canonical (AAlt es) =
  case traverse (exactLiteral canonical) es of
    Just (x : xs) | all (== x) xs -> Just x
    _ -> Nothing
exactLiteral canonical (ARepeat e n (Just m) _ _)
  | n == m = concat . replicate n <$> exactLiteral canonical e
exactLiteral canonical (AFrag fd) = fragExactLiteral canonical fd
exactLiteral _ _ = Nothing

fragExactLiteral :: Bool -> FragData -> Maybe [Word32]
fragExactLiteral _ (FragSegments segments FoldNone _)
  | all markless segments =
      Just [s | FragSegment (Just s) _ <- segments]
  where
    markless (FragSegment (Just _) []) = True
    markless _ = False
fragExactLiteral canonical (FragExact positions) =
  concatMap seqOf <$> mapM singleton positions
  where
    singleton [c] = Just c
    singleton _ = Nothing
    seqOf c = if canonical then decomposeCp c else [c]
fragExactLiteral _ _ = Nothing

-- | Exact literal prefixes over stream code points: every
-- match begins with one of the returned sequences. The empty
-- list means no usable prefix set exists. Prefixes are
-- truncated to 32 code points; truncation preserves the
-- prefix property.
streamPrefixes :: Bool -> Ast -> [[Word32]]
streamPrefixes canonical ast
  | nullable ast = []
  | otherwise = case prefixesOf canonical ast of
      Just ps ->
        let ps' = dedup (filter (not . null) (map (take 32) ps))
         in if null ps' || length ps' > 64 then [] else ps'
      Nothing -> []

prefixesOf :: Bool -> Ast -> Maybe [[Word32]]
prefixesOf canonical (AFrag fd) = fragPrefixes canonical fd
prefixesOf _ (AAssert _) = Just [[]]
prefixesOf _ AEmpty = Just [[]]
prefixesOf canonical (ACapture _ _ e) = prefixesOf canonical e
prefixesOf canonical (AGroup e) = prefixesOf canonical e
prefixesOf canonical (AConcat es) = concatPrefixes canonical [[]] es
prefixesOf canonical (AAlt es) = do
  pss <- traverse (prefixesOf canonical) es
  let ps = concat pss
  if length ps > 64
    then case commonPrefix ps of
      Just p | not (null p) -> Just [p]
      _ -> Nothing
    else Just ps
prefixesOf canonical (ARepeat e n _ _ _)
  | n >= 1 = prefixesOf canonical e
  | otherwise = Nothing
prefixesOf _ _ = Nothing

fragPrefixes :: Bool -> FragData -> Maybe [[Word32]]
fragPrefixes _ (FragSegments segments FoldNone _) = case segments of
  [] -> Just [[]]
  (FragSegment (Just s) _ : _)
    | all markless segments ->
        Just [[s' | FragSegment (Just s') _ <- segments]]
    | otherwise -> Just [[s]]
  _ -> Nothing
  where
    markless (FragSegment (Just _) []) = True
    markless _ = False
fragPrefixes _ (FragSegments segments FoldSimple _) = case segments of
  [] -> Just [[]]
  (FragSegment (Just s) _ : _) -> Just (map (: []) (foldOrbit s))
  (FragSegment Nothing marks : _) ->
    Just (map (: []) (dedup (concatMap foldOrbit marks)))
fragPrefixes _ (FragSegments _ FoldFull _) = Nothing
fragPrefixes canonical (FragExact positions) =
  foldl extend (Just [[]]) positions
  where
    extend acc alts = do
      ps <- acc
      let extended = [p ++ seqOf alt | p <- ps, alt <- alts]
      if length extended > 64 then Nothing else Just extended
    seqOf c = if canonical then decomposeCp c else [c]

concatPrefixes ::
  Bool -> [[Word32]] -> [Ast] -> Maybe [[Word32]]
concatPrefixes _ acc [] = Just acc
concatPrefixes canonical acc (e : es) =
  case exactLiteral canonical e of
    Just seq' -> concatPrefixes canonical (map (++ seq') acc) es
    Nothing -> case prefixesOf canonical e of
      Just ps ->
        let extended = [a ++ p | a <- acc, p <- ps]
         in if length extended > 64
              then Nothing
              else
                if nullable e
                  then do
                    rest <- concatPrefixes canonical acc es
                    Just (extended ++ rest)
                  else Just extended
      Nothing -> Nothing

commonPrefix :: [[Word32]] -> Maybe [Word32]
commonPrefix [] = Nothing
commonPrefix (p : ps) = Just (foldl common p ps)
  where
    common a b = map fst (takeWhile (uncurry (==)) (zip a b))

-- | First stream code points of a match: every match begins
-- with a stream code point in the returned set. The first
-- argument supplies first-code-point sets for atoms
-- (fragments, classes, dot), computed by the compiler from
-- resolved classes and automata. The empty list means no
-- usable set exists (including nullable patterns). Sets
-- larger than 256 code points are not usable.
firstCps :: (Ast -> Maybe [Word32]) -> Ast -> [Word32]
firstCps atomFirst ast
  | nullable ast = []
  | otherwise = case firstSet atomFirst ast of
      Just cps ->
        let cps' = dedup cps
         in if null cps' || length cps' > 256 then [] else cps'
      Nothing -> []

firstSet :: (Ast -> Maybe [Word32]) -> Ast -> Maybe [Word32]
firstSet atomFirst (ACapture _ _ e) = firstSet atomFirst e
firstSet atomFirst (AGroup e) = firstSet atomFirst e
firstSet _ (AAssert _) = Just []
firstSet _ AEmpty = Just []
firstSet atomFirst (AConcat es) = go es
  where
    go [] = Just []
    go (e : rest) = do
      cps <- firstSet atomFirst e
      if nullable e
        then do
          cps' <- go rest
          Just (unionCps cps cps')
        else Just cps
firstSet atomFirst (AAlt es) = do
  sets <- traverse (firstSet atomFirst) es
  let all' = foldl unionCps [] sets
  if length all' > 256 then Nothing else Just all'
firstSet atomFirst (ARepeat e _ _ _ _) = firstSet atomFirst e
firstSet atomFirst atom = atomFirst atom

unionCps :: [Word32] -> [Word32] -> [Word32]
unionCps a b = a ++ [x | x <- b, x `notElem` a]

dedup :: Eq a => [a] -> [a]
dedup = foldr (\x acc -> if x `elem` acc then acc else x : acc) []

-- ---------------------------------------------------------- required literals

-- | Bounds on the number of stream code points a match of
-- the node consumes: a minimum, and a maximum when one is
-- statically known. The class and fragment arguments
-- supply maximum lengths for class and fragment atoms,
-- computed by the compiler from the resolved automata.
-- The boolean selects the canonical stream alphabet.
streamLenRange ::
  Bool ->
  (ClassExpr -> Bool -> Bool -> Maybe Int) ->
  (FragData -> Maybe Int) ->
  Ast ->
  (Int, Maybe Int)
streamLenRange canonical classMax fragMax = go
  where
    cap = 100000000
    addCap a b = min cap (a + b)
    mulCap a b
      | a == 0 || b == 0 = 0
      | a > cap `div` b = cap
      | otherwise = a * b
    go AEmpty = (0, Just 0)
    go (AAssert _) = (0, Just 0)
    go (ALit c ci uni) = case exactLiteral canonical (ALit c ci uni) of
      Just seq' -> (length seq', Just (length seq'))
      Nothing -> (1, Nothing)
    go (AFrag fd) = (fragMinLen canonical fd, fragMax fd)
    go (AClass expr ci uni) = (1, classMax expr ci uni)
    go (AAny _ _) = (1, Nothing)
    go (AGraphemeCluster _ _) = (1, Nothing)
    go (ACapture _ _ e) = go e
    go (AGroup e) = go e
    go (AConcat es) =
      foldl
        (\(mn, mx) e ->
           let (mn', mx') = go e
            in (addCap mn mn', addCap <$> mx <*> mx'))
        (0, Just 0)
        es
    go (AAlt []) = (0, Just 0)
    go (AAlt es) =
      let ranges = map go es
       in ( minimum (map fst ranges)
          , case traverse snd ranges of
              Just mxs -> Just (maximum mxs)
              Nothing -> Nothing
          )
    go (ARepeat e n mx _ _) =
      let (mn, mxE) = go e
       in ( mulCap n mn
          , case mx of
              Just 0 -> Just 0
              Just m -> mulCap m <$> mxE
              Nothing -> Nothing
          )

-- | Minimum stream code points a fragment consumes: each
-- nonempty segment consumes at least one stream code
-- point (a feed sequence has length at least one), and
-- each exact position consumes the shortest alternative
-- sequence.
fragMinLen :: Bool -> FragData -> Int
fragMinLen _ (FragSegments segments _ _) =
  length [() | FragSegment starter marks <- segments, starter /= Nothing || not (null marks)]
fragMinLen canonical (FragExact positions) =
  sum
    [ minimum [length (seqOf alt) | alt <- alts]
    | alts <- positions
    , not (null alts)
    ]
  where
    seqOf c = if canonical then decomposeCp c else [c]

-- | A literal (or literal alternation) occurring in every
-- match, with bounds on the stream distance from the
-- match start to the literal start. Returns the literals
-- and the distance bounds, when a usable literal exists.
-- The class argument supplies a single-code-point literal
-- for class atoms whose singles set is a singleton with
-- no fragment alternatives.
requiredLiteral ::
  Bool ->
  (ClassExpr -> Bool -> Bool -> Maybe Int) ->
  (FragData -> Maybe Int) ->
  (ClassExpr -> Bool -> Bool -> Maybe [Word32]) ->
  Ast ->
  Maybe ([[Word32]], Int, Int)
requiredLiteral canonical classMax fragMax classLit ast =
  case filter sound candidates of
    [] -> Nothing
    cs -> Just (best cs)
  where
    sound (lits, _, _) = not (null lits) && all (not . null) lits
    lenRange = streamLenRange canonical classMax fragMax
    candidates = go ast
    -- Candidates relative to the node start: literals,
    -- minimum distance, maximum distance.
    go :: Ast -> [([[Word32]], Int, Int)]
    go (AConcat es) = concatCands (0, Just 0) es
    go (ACapture _ _ e) = go e
    go (AGroup e) = go e
    go (ARepeat e n _ _ _)
      | n >= 1 = go e
      | otherwise = []
    go (AAlt es) = case traverse litSetOf es of
      Just lits
        | not (null es) && all (all (not . null)) lits ->
            [(concat lits, 0, 0)]
      _ -> []
    go e = case litSetOf e of
      Just lits | all (not . null) lits -> [(lits, 0, 0)]
      _ -> []
    concatCands _ [] = []
    concatCands (mn, mx) (e : es) =
      let here =
            [ (lits, mn + dmn, dmx')
            | (lits, dmn, dmx) <- go e
            , Just mxv <- [mx]
            , let dmx' = mxv + dmx
            , dmx' <= 4096
            ]
          (emn, emx) = lenRange e
          rest =
            concatCands
              ( mn + emn
              , (+) <$> mx <*> emx
              )
              es
       in here ++ rest
    litSetOf :: Ast -> Maybe [[Word32]]
    litSetOf (AAlt es) = concat <$> traverse litSetOf es
    litSetOf (ACapture _ _ e) = litSetOf e
    litSetOf (AGroup e) = litSetOf e
    litSetOf (AClass expr ci uni) = (: []) <$> classLit expr ci uni
    litSetOf e = (: []) <$> exactLiteral canonical e
    best cs =
      foldl1
        (\a b -> if score b > score a then b else a)
        cs
      where
        score (lits, mn, mx) =
          ( minimum (map length lits)
          , negate (mx - mn)
          , sum (map length lits)
          )
