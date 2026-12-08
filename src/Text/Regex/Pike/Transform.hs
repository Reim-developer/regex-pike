-- | Pattern transformation for caseless and canonical
-- matching.
--
-- Literal runs (maximal consecutive literals with equal
-- flags inside one concatenation) become segment fragments:
-- the run's code points pass through the matching pipeline
-- (decompose, fold, decompose for full caseless matching)
-- and split into normalization segments. Capture,
-- quantifier, alternation, and class boundaries break runs,
-- which is what makes composition boundaries fall where
-- UAX #21 puts them: @s{2}@ and @(s)(s)@ do not match @ß@,
-- while the run @ss@ does.
--
-- The transformation also decides whether the input stream
-- is canonically decomposed (only when canonical equivalence
-- is enabled and the pattern contains a Unicode atom) and,
-- in grapheme-cluster mode, appends a grapheme-boundary
-- assertion after every atom and turns dot into a cluster
-- atom.
module Text.Regex.Pike.Transform
  ( transformPattern
  , runToFrag
  , runToFragWith
  , seqSegments
  , hasUnicodeAtom
  ) where

import Data.Word (Word32)

import Text.Regex.Pike.AST
import Text.Regex.Pike.Unicode.Normalization
  ( Pipeline (..)
  , Segment (..)
  , cccOf
  , decomposeCp
  , pipelineCp
  , segmentsOf
  )

-- | Transform a parsed pattern. Arguments: full case folding
-- enabled, canonical equivalence enabled, grapheme-cluster
-- mode. Returns the transformed pattern and whether the
-- input stream must be canonically decomposed.
transformPattern :: Bool -> Bool -> Bool -> Ast -> (Ast, Bool)
transformPattern fullFold canonicalOpt graphemeMode ast =
  -- The canonical stream is used whenever canonical
  -- equivalence is enabled, even for patterns without a
  -- Unicode atom: the dot and match boundaries have
  -- canonical-unit semantics that an identity stream
  -- cannot express.
  let canonical = canonicalOpt
      ctx =
        Ctx
          { ctxFullFold = fullFold
          , ctxCanonical = canonical
          , ctxGrapheme = graphemeMode
          }
   in ( graphemeLead ctx (transformNode ctx ast)
      , canonical
      )
  where
    -- In grapheme mode the match must also start at a
    -- grapheme boundary, not only end atoms at one.
    graphemeLead ctx' body
      | ctxGrapheme ctx' =
          AConcat [AAssert AGraphemeBoundary, body]
      | otherwise = body

data Ctx = Ctx
  { ctxFullFold :: !Bool
  , ctxCanonical :: !Bool
  , ctxGrapheme :: !Bool
  }

-- | Whether the pattern contains a Unicode literal or class.
hasUnicodeAtom :: Ast -> Bool
hasUnicodeAtom (ALit _ _ uni) = uni
hasUnicodeAtom (AClass _ _ uni) = uni
hasUnicodeAtom (AConcat es) = any hasUnicodeAtom es
hasUnicodeAtom (AAlt es) = any hasUnicodeAtom es
hasUnicodeAtom (ARepeat e _ _ _ _) = hasUnicodeAtom e
hasUnicodeAtom (ACapture _ _ e) = hasUnicodeAtom e
hasUnicodeAtom (AGroup e) = hasUnicodeAtom e
hasUnicodeAtom _ = False

transformNode :: Ctx -> Ast -> Ast
transformNode ctx (AConcat es) =
  AConcat (transformItems ctx (flattenConcat es))
transformNode ctx (AAlt es) = AAlt (map (transformNode ctx) es)
transformNode ctx (ARepeat e n mx g sp) =
  ARepeat (transformNode ctx e) n mx g sp
transformNode ctx (ACapture i name e) =
  ACapture i name (transformNode ctx e)
transformNode ctx (AGroup e) = AGroup (transformNode ctx e)
transformNode ctx (ALit c ci uni) =
  wrapAtom ctx (AFrag (runToFrag ctx [c] ci uni))
transformNode ctx (AClass expr ci uni) =
  wrapAtom ctx (AClass expr ci uni)
transformNode ctx (AAny dotAll crlf)
  | ctxGrapheme ctx = AGraphemeCluster dotAll crlf
  | otherwise = AAny dotAll crlf
transformNode _ (AGraphemeCluster d c) = AGraphemeCluster d c
transformNode _ (AFrag fd) = AFrag fd
transformNode _ other = other

-- Flatten nested concatenations so literal runs can span
-- transparent (non-capturing, flag) groups.
flattenConcat :: [Ast] -> [Ast]
flattenConcat = concatMap flat
  where
    flat (AConcat es) = flattenConcat es
    flat e = [e]

transformItems :: Ctx -> [Ast] -> [Ast]
transformItems _ [] = []
transformItems ctx (ALit c ci uni : rest) =
  let (run, rest') = collectRun ci uni rest
      frag = AFrag (runToFrag ctx (c : run) ci uni)
   in atomItems ctx frag ++ transformItems ctx rest'
  where
    collectRun _ _ [] = ([], [])
    collectRun ci' uni' (ALit c' ci'' uni'' : more)
      | ci' == ci'' && uni' == uni'' =
          let (run', rest'') = collectRun ci' uni' more
           in (c' : run', rest'')
    collectRun _ _ items = ([], items)
transformItems ctx (item : rest) =
  transformNode ctx item : transformItems ctx rest

-- In grapheme mode every atom is followed by a grapheme
-- boundary assertion.
atomItems :: Ctx -> Ast -> [Ast]
atomItems ctx atom
  | ctxGrapheme ctx = [atom, AAssert AGraphemeBoundary]
  | otherwise = [atom]

wrapAtom :: Ctx -> Ast -> Ast
wrapAtom ctx atom = case atomItems ctx atom of
  [single] -> single
  items -> AConcat items

-- | Convert a literal run to a fragment. Arguments: the
-- run's code points and the case-insensitive and Unicode
-- flags in effect.
runToFrag :: Ctx -> [Word32] -> Bool -> Bool -> FragData
runToFrag ctx = runToFragWith (ctxFullFold ctx) (ctxCanonical ctx)

-- | Convert a literal run to a fragment with explicit
-- full-folding and canonical-stream settings.
runToFragWith :: Bool -> Bool -> [Word32] -> Bool -> Bool -> FragData
runToFragWith fullFold canonical cps ci uni
  | not uni = FragExact [asciiOrbitOr ci c | c <- cps]
  | otherwise =
      let mode
            | not ci = FoldNone
            | fullFold = FoldFull
            | otherwise = FoldSimple
          seq' = case mode of
            FoldFull ->
              concatMap
                ( pipelineCp
                    (if canonical then PipeCaseless else PipeFold)
                )
                cps
            _ ->
              if canonical
                then concatMap decomposeCp cps
                else cps
       in FragSegments
            (seqSegments canonical seq')
            mode
            (not canonical)
  where
    asciiOrbitOr True c
      | c >= 65 && c <= 90 = [c, c + 32]
      | c >= 97 && c <= 122 = [c, c - 32]
      | otherwise = [c]
    asciiOrbitOr False c = [c]

-- | Split a pipeline output sequence into fragment segments.
-- On the canonical stream marks are sorted into canonical
-- order (segment equality is multiset equality); on the
-- identity stream the written order is preserved.
seqSegments :: Bool -> [Word32] -> [FragSegment]
seqSegments True seq' =
  [ FragSegment (segmentStarter seg) (segmentMarks seg)
  | seg <- segmentsOf seq'
  ]
seqSegments False seq' = orderedSegments seq'

orderedSegments :: [Word32] -> [FragSegment]
orderedSegments [] = []
orderedSegments (c : cs)
  | cccOf c == 0 =
      let (marks, rest) = span (\x -> cccOf x /= 0) cs
       in FragSegment (Just c) marks : orderedSegments rest
  | otherwise =
      let (marks, rest) = span (\x -> cccOf x /= 0) (c : cs)
       in FragSegment Nothing marks : orderedSegments rest
