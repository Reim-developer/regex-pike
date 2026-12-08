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

import qualified Data.Text as T
import Data.Word (Word32)

import Text.Regex.Pike.AST (ClassExpr (..), FoldMode (..))
import Text.Regex.Pike.Compiler.Fragment
  ( Automaton
  , automatonBound
  , automatonFirstCps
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
  , decomposeCp
  , decomposeNonidentity
  , feedGroupList
  , feedNonidentityRanges
  , pipelineCp
  , pipelineNonidentity
  )
import Text.Regex.Pike.Unicode.Posix (posixClass, posixClassUnicode)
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
  }
  deriving (Show)

-- | Resolve a class expression to ranges and string
-- alternatives. Arguments: the property-regex matcher, full
-- folding enabled, the expression, case-insensitive flag,
-- Unicode flag. Strings under negation or set operations
-- are rejected: their complement needs lookahead in normal
-- mode.
resolveClassExpr ::
  (T.Text -> T.Text -> Bool) ->
  Bool ->
  ClassExpr ->
  Bool ->
  Bool ->
  Either Error (Ranges, [[Word32]])
resolveClassExpr matchRegex fullFold expr ci uni = go expr
  where
    foldLeaf rs
      | ci && uni && fullFold = fullFoldClose rs
      | ci && uni = foldClose rs
      | ci = foldCloseAscii rs
      | otherwise = rs
    go (CERanges rs) = Right (foldLeaf rs, [])
    go (CEProperty spec sp) = case lookupPropertyWith matchRegex spec of
      Just rs -> Right (foldLeaf rs, [])
      Nothing
        | not (null (propertyRegexValues spec)) ->
            -- A valid value regex matching no property values
            -- denotes the empty set.
            Right (emptyRanges, [])
        | otherwise -> Left (ParseError sp (BadProperty spec))
    go (CEPosix name neg) =
      case (if uni then posixClassUnicode name else posixClass name) of
        Just rs ->
          Right (if neg then complementRanges (foldLeaf rs) else foldLeaf rs, [])
        Nothing ->
          Left
            ( ParseError
                (Span 0 0)
                (BadProperty ("unrecognized POSIX character class: " <> name))
            )
    go (CEString cps _) = Right (emptyRanges, [cps])
    go (CEUnion es) = do
      parts <- traverse go es
      Right (mconcat (map fst parts), concatMap snd parts)
    go (CEInter a b) = setOp intersectRanges a b
    go (CEDiff a b) = setOp diffRanges a b
    go (CESymDiff a b) = setOp symDiffRanges a b
    go (CENeg e) = do
      (rs, strings) <- go e
      rejectStrings strings (complementRanges rs, [])
    setOp op a b = do
      (rsA, stringsA) <- go a
      (rsB, stringsB) <- go b
      rejectStrings (stringsA ++ stringsB) (op rsA rsB, [])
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
-- flag, Unicode flag, resolved ranges, string alternatives.
buildClassInfo ::
  Bool -> Bool -> Bool -> Bool -> Ranges -> [[Word32]] -> ClassInfo
buildClassInfo canonical fullFold ci uni ranges strings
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
          members =
            [ m
            | m <- nonid
            , memberRanges ranges m
            , length (pipelineCp pipe m) > 1
            ]
          singleTargets =
            [ t
            | m <- nonid
            , memberRanges ranges m
            , [t] <- [pipelineCp pipe m]
            ]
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
              )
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
            }

decompNonidRanges :: Ranges
decompNonidRanges = mkRanges [(cp, cp) | cp <- decomposeNonidentity]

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
