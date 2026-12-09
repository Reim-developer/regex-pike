-- | Character-class resolution and compilation data.
--
-- A class expression resolves to a range set plus literal
-- string alternatives (@\\q{...}@). Case folding closes leaf
-- range sets before set operations and negation, as in
-- Level 1 loose matching. The resolved ranges are then
-- split for the stream alphabet: members whose pipeline
-- output is a single code point become a singles class over
-- stream code points (with preimages under folding), and
-- members with longer outputs become segment-automaton
-- targets. A class therefore matches a fragment that is
-- canonically and caselessly equivalent to a member code
-- point, ending at an original boundary.
--
-- Only non-identity code points (about six thousand) are
-- ever enumerated; singles ranges are computed by range
-- algebra, so complement classes stay cheap.
module Text.Regex.Pike.Compiler.Class
  ( ClassInfo (..)
  , resolveClassExpr
  , buildClassInfo
  ) where

import Data.List (sort)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Data.Word (Word32)

import Text.Regex.Pike.AST (ClassExpr (..), FoldMode (..), FragSegment (..))
import Text.Regex.Pike.Compiler.Fragment
  ( Automaton
  , automatonBound
  , automatonFirstCps
  , automatonMaxLen
  , buildExactAutomaton
  , buildSegmentAutomaton
  )
import Text.Regex.Pike.Error
  ( Error (..)
  , ParseErrorKind (..)
  , Span (..)
  )
import Text.Regex.Pike.Transform (seqSegments)
import Text.Regex.Pike.Unicode.Folding
  ( foldClose
  , foldCloseAscii
  , fullFoldClose
  )
import Text.Regex.Pike.Unicode.Normalization
  ( Pipeline (..)
  , cccOf
  , decomposeCp
  , decomposeNonidentity
  , feedGroupList
  , feedNonidentityRanges
  , pipelineCp
  , pipelineNonidentity
  )
import Text.Regex.Pike.Unicode.Posix (posixClass)
import Text.Regex.Pike.Unicode.Properties
  ( lookupPropertyWith
  , propertyRegexValues
  )
import Text.Regex.Pike.Unicode.Ranges
  ( Ranges
  , complementRanges
  , diffRanges
  , intersectRanges
  , memberRanges
  , emptyRanges
  , mkRanges
  , nullRanges
  , rangesPairs
  , rangesToList
  , symDiffRanges
  )

-- | Everything the compiler needs to emit a class atom.
data ClassInfo = ClassInfo
  { -- | Instruction bound for size estimation.
    ciBound :: !Int
  , -- | First stream code points, when usable for prefiltering.
    ciFirstCps :: !(Maybe [Word32])
  , -- | Singles ranges over stream code points.
    ciSingles :: !Ranges
  , -- | Fragment automaton for multi-code-point members and
    -- string alternatives.
    ciAutomaton :: !(Maybe Automaton)
  , -- | Maximum stream length of a class match, when known.
    ciMaxLen :: !(Maybe Int)
  , -- | The single stream code point matched, when the
    -- class is a singleton with no fragment alternatives.
    ciLiteral :: !(Maybe [Word32])
  }
  deriving (Show)

-- | Resolve a class expression to ranges, string
-- alternatives, and positive ranges. Arguments: the
-- property-regex matcher, full folding enabled, the
-- expression, case-insensitive flag, Unicode flag.
-- Strings under negation or set operations are rejected:
-- their complement needs lookahead in normal mode.
--
-- Positive ranges track which members reach the final
-- set through positive leaves only (no negation). Under
-- full case folding a positive member may match a span
-- whose fold equals the member's fold (so @[ß]@ matches
-- @ss@), while a member present only through negation
-- matches single code points whose feed equals the
-- member's fold (so @[^ſ]@ matches @ß@ but not @ss@).
resolveClassExpr ::
  (T.Text -> T.Text -> Bool) ->
  Bool ->
  ClassExpr ->
  Bool ->
  Bool ->
  Either Error (Ranges, [[Word32]], Ranges)
resolveClassExpr matchRegex fullFold expr ci uni = go expr
  where
    foldLeaf rs
      | ci && uni && fullFold = fullFoldClose rs
      | ci && uni = foldClose rs
      | ci = foldCloseAscii rs
      | otherwise = rs
    go (CERanges rs) = Right (foldLeaf rs, [], foldLeaf rs)
    go (CEProperty spec sp) = case lookupPropertyWith matchRegex spec of
      Just rs -> Right (foldLeaf rs, [], foldLeaf rs)
      Nothing
        | not (null (propertyRegexValues spec)) ->
            -- A valid value regex matching no property values
            -- denotes the empty set.
            Right (emptyRanges, [], emptyRanges)
        | otherwise -> Left (ParseError sp (BadProperty spec))
    go (CEPosix name neg) =
      case posixClass name of
        Just rs ->
          Right
            ( if neg
                then (complementRanges (foldLeaf rs), [], emptyRanges)
                else (foldLeaf rs, [], foldLeaf rs)
            )
        Nothing ->
          Left
            ( ParseError
                (Span 0 0)
                (BadProperty ("unrecognized POSIX character class: " <> name))
            )
    go (CEString cps _) = Right (emptyRanges, [cps], emptyRanges)
    go (CEUnion es) = do
      parts <- traverse go es
      Right
        ( mconcat [rs | (rs, _, _) <- parts]
        , concat [ss | (_, ss, _) <- parts]
        , mconcat [ps | (_, _, ps) <- parts]
        )
    go (CEInter a b) =
      setOp
        intersectRanges
        (\posA posB _ _ -> intersectRanges posA posB)
        a
        b
    go (CEDiff a b) =
      setOp
        diffRanges
        (\posA _ _ rsB -> diffRanges posA rsB)
        a
        b
    go (CESymDiff a b) =
      setOp
        symDiffRanges
        (\posA posB rsA rsB ->
           mconcat [diffRanges posA rsB, diffRanges posB rsA])
        a
        b
    go (CENeg e) = do
      (rs, strings, _) <- go e
      rejectStrings strings (complementRanges rs, [], emptyRanges)
    setOp op posOp a b = do
      (rsA, stringsA, posA) <- go a
      (rsB, stringsB, posB) <- go b
      rejectStrings
        (stringsA ++ stringsB)
        (op rsA rsB, [], posOp posA posB rsA rsB)
    rejectStrings [] result = Right result
    rejectStrings _ _ =
      Left
        ( Unsupported
            (stringSpan expr)
            "string alternatives in negated or set-operation classes"
            "use a positive class union for \\q{...} strings"
        )

stringSpan :: ClassExpr -> Span
stringSpan (CEString _ sp) = sp
stringSpan (CEUnion es) = case map stringSpan es of
  (sp : _) -> sp
  [] -> Span 0 0
stringSpan (CEInter a b) = firstSpan a b
stringSpan (CEDiff a b) = firstSpan a b
stringSpan (CESymDiff a b) = firstSpan a b
stringSpan (CENeg e) = stringSpan e
stringSpan _ = Span 0 0

firstSpan :: ClassExpr -> ClassExpr -> Span
firstSpan a b = case stringSpan a of
  Span 0 0 -> stringSpan b
  sp -> sp

-- | Build compilation data for a resolved class. Arguments:
-- canonical stream, full folding enabled, case-insensitive
-- flag, Unicode flag, resolved ranges, positive ranges,
-- string alternatives.
buildClassInfo ::
  Bool ->
  Bool ->
  Bool ->
  Bool ->
  Ranges ->
  Ranges ->
  [[Word32]] ->
  ClassInfo
buildClassInfo canonical fullFold ci uni ranges positiveRanges strings
  | not uni = exactInfo
  | otherwise = unicodeInfo
  where
    mode
      | not ci = FoldNone
      | fullFold = FoldFull
      | otherwise = FoldSimple
    exactInfo =
      let singles =
            if canonical
              then diffRanges ranges decompNonidRanges
              else ranges
          members =
            if canonical
              then enumerateRanges (intersectRanges ranges decompNonidRanges)
              else []
          targets =
            [ [members] | not (null members) ]
              ++ [[[c] | c <- str] | str <- strings]
          auto =
            if null targets
              then Nothing
              else Just (buildExactAutomaton canonical targets)
       in finish singles auto
    unicodeInfo =
      let (singles, memberTargets) = case mode of
            FoldNone
              | canonical ->
                  ( diffRanges ranges decompNonidRanges
                  , [ seqSegments True (decomposeCp m)
                    | m <- enumerateRanges
                        (intersectRanges ranges decompNonidRanges)
                    ]
                  )
              | otherwise -> (ranges, [])
            FoldSimple
              | canonical ->
                  ( diffRanges ranges decompNonidRanges
                  , [ seqSegments True (decomposeCp m)
                    | m <- enumerateRanges
                        (intersectRanges ranges decompNonidRanges)
                    ]
                  )
              | otherwise -> (ranges, [])
            FoldFull -> fullFoldSplit
          stringTargets = map stringSegments strings
          targets = memberTargets ++ stringTargets
          auto =
            if null targets
              then Nothing
              else
                Just
                  ( buildSegmentAutomaton
                      mode
                      (not canonical)
                      canonical
                      targets
                  )
       in finish singles auto
    fullFoldSplit =
      let pipe = if canonical then PipeCaseless else PipeFold
          nonid = pipelineNonidentity pipe
          nonidRanges = mkRanges [(cp, cp) | cp <- nonid]
          outs =
            [ (m, pipelineCp pipe m)
            | m <- nonid
            , memberRanges ranges m
            ]
          -- Positive members may match a span whose fold
          -- equals the member's fold; members present only
          -- through negation match single code points
          -- whose feed equals the member's fold, so they
          -- contribute singles preimages instead of
          -- segment targets.
          members =
            [ m
            | (m, out) <- outs
            , length out > 1
            , memberRanges positiveRanges m
            ]
          restricted =
            [ out
            | (m, out) <- outs
            , length out > 1
            , not (memberRanges positiveRanges m)
            ]
          singleTargets = [t | (_, [t]) <- outs]
          targets0 =
            mkRanges
              ( rangesPairs (diffRanges ranges nonidRanges)
                  ++ [(t, t) | t <- singleTargets]
              )
          singles =
            mkRanges
              ( rangesPairs (diffRanges targets0 (feedNonidentityRanges canonical))
                  ++ concatMap
                    rangesPairs
                    [ rs
                    | ([t], rs) <- feedGroupList canonical
                    , memberRanges targets0 t
                    ]
                  ++ concatMap rangesPairs restrictedSingles
              )
          restrictedSingles =
            [ rs
            | out <- restricted
            , rs <-
                maybe
                  []
                  pure
                  ( Map.lookup
                      (segSignature (seqSegments canonical out))
                      feedSigMap
                  )
            ]
              ++ [ mkRanges [(c, c)]
                 | out <- restricted
                 , [FragSegment (Just c) []] <- [seqSegments canonical out]
                 ]
          -- Feed groups indexed by segment signature: a
          -- feed matches a segment sequence exactly when
          -- segmenting the feed by combining class yields
          -- the same (starter, marks multiset) sequence, so
          -- restricted members resolve by lookup instead of
          -- scanning every feed group per member.
          feedSigMap =
            Map.fromListWith
              (<>)
              [ (feedSignature fs, rs)
              | (fs, rs) <- feedGroupList canonical
              ]
          memberTargets =
            [ seqSegments canonical (pipelineCp pipe m) | m <- members ]
       in (singles, memberTargets)
    stringSegments str = case mode of
      FoldFull ->
        seqSegments
          canonical
          ( concatMap
              (pipelineCp (if canonical then PipeCaseless else PipeFold))
              str
          )
      _
        | canonical -> seqSegments True (concatMap decomposeCp str)
        | otherwise -> seqSegments False str
    finish singles auto =
      let singlesBound = if nullRanges singles then 0 else 3
          autoBound = maybe 0 automatonBound auto
          splitBound =
            if singlesBound > 0 && autoBound > 0 then 1 else 0
          bound =
            if singlesBound == 0 && autoBound == 0
              then 1
              else singlesBound + autoBound + splitBound
       in ClassInfo
            { ciBound = bound
            , ciFirstCps = firstCpsOf singles auto
            , ciSingles = singles
            , ciAutomaton = auto
            , ciMaxLen = maxLenOf singles auto
            , ciLiteral = literalOf singles auto
            }
    maxLenOf singles auto =
      let singlesMax = if nullRanges singles then Nothing else Just 1
          autoMax = auto >>= automatonMaxLen
       in case (singlesMax, autoMax) of
            (Just a, Just b) -> Just (max a b)
            (Just a, Nothing) -> if auto == Nothing then Just a else Nothing
            (Nothing, Just b) -> Just b
            (Nothing, Nothing) -> Nothing
    literalOf singles auto = case (rangesPairs singles, auto) of
      ([(lo, hi)], Nothing)
        | lo == hi -> Just [lo]
      _ -> Nothing

decompNonidRanges :: Ranges
decompNonidRanges = mkRanges [(cp, cp) | cp <- decomposeNonidentity]

-- | Segment signature of a feed sequence: segment the
-- sequence by combining class (a new segment at each
-- starter) and sort each segment's marks.
feedSignature :: [Word32] -> [(Maybe Word32, [Word32])]
feedSignature [] = []
feedSignature (f0 : fs0)
  | cccOf f0 == 0 = go (Just f0) [] fs0
  | otherwise = go Nothing [f0] fs0
  where
    go starter marks [] = [(starter, sort marks)]
    go starter marks (f : fs)
      | cccOf f == 0 =
          (starter, sort marks) : go (Just f) [] fs
      | otherwise = go starter (f : marks) fs

-- | Segment signature of a segment sequence: drop empty
-- segments and sort each segment's marks. A feed consumes
-- the segments exactly (starter match, marks as a
-- multiset, nothing left over) exactly when the
-- signatures agree.
segSignature :: [FragSegment] -> [(Maybe Word32, [Word32])]
segSignature segs =
  [ (starter, sort marks)
  | FragSegment starter marks <- segs
  , not (starter == Nothing && null marks)
  ]

-- Enumerate a range set known to be bounded (an intersection
-- with a non-identity set).
enumerateRanges :: Ranges -> [Word32]
enumerateRanges = rangesToList

firstCpsOf :: Ranges -> Maybe Automaton -> Maybe [Word32]
firstCpsOf singles auto =
  let singlesTotal =
        sum [fromIntegral (hi - lo + 1) :: Int | (lo, hi) <- rangesPairs singles]
      autoCps = maybe (Just []) automatonFirstCps auto
   in if singlesTotal > 256
        then Nothing
        else do
          acps <- autoCps
          let all' =
                dedup
                  ( rangesToList singles ++ acps
                  )
          if null all' || length all' > 256 then Nothing else Just all'

dedup :: Eq a => [a] -> [a]
dedup = foldr (\x acc -> if x `elem` acc then acc else x : acc) []
