-- | Linear-time regular expressions with leftmost-first semantics.
--
-- Patterns use the RE2/Rust-@regex@ syntax class: literals,
-- character classes including Unicode properties, alternation,
-- greedy and lazy quantifiers, capturing and named groups,
-- anchors and word boundaries, and inline flags. Backreferences
-- and lookaround are rejected at compile time. Matching runs in
-- $O(mn)$ time for a program of $m$ instructions and a text of
-- $n$ code points, on every input.
--
-- Matches report spans in both byte offsets (into the UTF-8
-- encoding of the input) and code-point offsets.
--
-- Compilation failure is a value; 'renderError' renders it
-- against the pattern with a caret at the error span:
--
-- >>> either (T.lines . renderError "a[") (const []) (compile "a[")
-- ["unclosed character class","    a[","      ^"]
--
-- $setup
-- >>> :set -XOverloadedStrings
-- >>> import Text.Regex.Pike
-- >>> import qualified Data.Text as T
module Text.Regex.Pike
  ( -- * Compilation
    Regex
  , Options (..)
  , defaultOptions
  , compile
  , compileWith
  , compileBytes
  , patternText
  , groupCount
  , groupNames
    -- * Matching
  , Match (..)
  , Span (..)
  , isMatch
  , find
  , findAll
  , findAll'
  , captures
  , fullMatch
  , matchAt
  , findBytes
  , groupSpan
  , groupCharSpan
  , groupText
  , namedGroup
  , namedGroupText
    -- * Replacement and splitting
  , replace
  , replaceChecked
  , replaceWith
  , split
  , splitWith
  , SplitOptions (..)
  , defaultSplitOptions
    -- * Errors
  , Error (..)
  , ParseErrorKind (..)
  , renderError
  , errorMessage
    -- * Information
  , unicodeVersion
  , caseFoldText
  , graphemeClusters
  ) where

import Control.Monad.ST (runST)
import Control.Monad.ST.Unsafe (unsafeInterleaveST)
import qualified Data.ByteString as BS
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import qualified Data.Vector as V

import Text.Regex.Pike.AST (Flags (..), defaultFlags)
import Text.Regex.Pike.Compiler (CompileParams (..), compileAst)
import Text.Regex.Pike.DFA (DFAEnv, mkDFAEnv, searchWithDFA)
import Text.Regex.Pike.Error
import Text.Regex.Pike.Parser (parsePattern)
import Text.Regex.Pike.Prefilter (mkFirstSet)
import Text.Regex.Pike.Program (Program (..))
import Text.Regex.Pike.Stream
  ( Needs (..)
  , Stream
  , buildStream
  , nextOrigBoundary
  , stLen
  , streamPosOfChar
  )
import Text.Regex.Pike.Transform (transformPattern)
import Text.Regex.Pike.Unicode (fullFoldText, unicodeVersion)
import Text.Regex.Pike.Unicode.Segmentation (graphemeBoundaries)
import Text.Regex.Pike.Utf8 (countCps, isBoundary, validateUtf8)
import Text.Regex.Pike.VM
  ( SearchMode (..)
  , VMResult (..)
  , newVMWorkspace
  , runVM
  )

-- | A compiled regular expression.
data Regex = Regex
  { reProgram :: !Program
  , rePattern :: !T.Text
  , reDFAEnv :: !DFAEnv
  }

instance Show Regex where
  show re = "Regex " ++ show (rePattern re)

-- | Compilation options.
data Options = Options
  { -- | Case-insensitive matching. With
    -- 'optFullCaseFolding' (the default) this is UAX #21
    -- caseless matching: @(?i)strasse@ matches @straße@.
    optCaseInsensitive :: !Bool
  , -- | Multi-line mode: @^@ and @$@ match at line boundaries.
    optMultiLine :: !Bool
  , -- | Dot matches every code point, including newline.
    optDotAll :: !Bool
  , -- | Ignore whitespace and comments in the pattern.
    optIgnoreWhitespace :: !Bool
  , -- | Swap greedy and lazy quantifiers.
    optSwapGreed :: !Bool
  , -- | CRLF mode: line terminators are @\\r@, @\\n@, and @\\r\\n@.
    optCRLF :: !Bool
  , -- | Longest overall match instead of leftmost-first.
    -- Captures are leftmost-first for the longest span; this is
    -- not POSIX submatch semantics.
    optLongestMatch :: !Bool
  , -- | Unicode classes and boundaries. When disabled, @\\d@,
    -- @\\w@, @\\s@, and @\\b@ use ASCII definitions and Unicode
    -- property classes are rejected.
    optUnicode :: !Bool
  , -- | Maximum compiled program size, in instructions.
    optMaxProgramSize :: !Int
  , -- | Full case folding under case-insensitive matching
    -- (UAX #21). When disabled, case-insensitive matching
    -- uses simple case folding (the 0.1.0 behaviour).
    optFullCaseFolding :: !Bool
  , -- | Canonical-equivalence-insensitive matching: pattern
    -- and text match up to canonical equivalence, so @å@
    -- matches @a@ followed by a combining ring, in either
    -- normalization form. Spans always refer to the
    -- original text.
    optCanonicalEquivalence :: !Bool
  , -- | Grapheme-cluster mode (UTS #18 section 2.2.1):
    -- matches begin and end on extended grapheme cluster
    -- boundaries and dot matches a whole cluster.
    optGraphemeClusters :: !Bool
  }
  deriving (Eq, Show)

-- | Default compilation options: Unicode mode on, full case
-- folding and canonical equivalence on, every other flag
-- off, program-size cap 1000000 instructions. The cap is a
-- safety valve against pathological patterns; Unicode
-- classes in canonical mode compile to segment automata
-- with tens of thousands of instructions, so the default
-- leaves ample room for them.
defaultOptions :: Options
defaultOptions =
  Options
    { optCaseInsensitive = False
    , optMultiLine = False
    , optDotAll = False
    , optIgnoreWhitespace = False
    , optSwapGreed = False
    , optCRLF = False
    , optLongestMatch = False
    , optUnicode = True
    , optMaxProgramSize = 1000000
    , optFullCaseFolding = True
    , optCanonicalEquivalence = True
    , optGraphemeClusters = False
    }

optionsToFlags :: Options -> Flags
optionsToFlags o =
  defaultFlags
    { fCaseInsensitive = optCaseInsensitive o
    , fMultiLine = optMultiLine o
    , fDotAll = optDotAll o
    , fIgnoreWhitespace = optIgnoreWhitespace o
    , fSwapGreed = optSwapGreed o
    , fUnicode = optUnicode o
    , fCRLF = optCRLF o
    }

-- | Compile a pattern with default options.
--
-- >>> fmap patternText (compile "a+")
-- Right "a+"
--
-- >>> either errorMessage (const "compiled") (compile "a[")
-- "unclosed character class"
compile :: T.Text -> Either Error Regex
compile = compileWith defaultOptions

-- | Compile a pattern with the given options.
compileWith :: Options -> T.Text -> Either Error Regex
compileWith opts pat = do
  let bytes = TE.encodeUtf8 pat
  (ast, groups, names) <- parsePattern (optionsToFlags opts) bytes
  let (ast', canonical) =
        transformPattern
          (optFullCaseFolding opts)
          (optCanonicalEquivalence opts)
          (optGraphemeClusters opts)
          ast
  prog <-
    compileAst
      CompileParams
        { cpCap = optMaxProgramSize opts
        , cpLongest = optLongestMatch opts
        , cpGroups = groups
        , cpNames = names
        , cpPatLen = BS.length bytes
        , cpCanonical = canonical
        , cpGraphemeMode = optGraphemeClusters opts
        , cpDFA = True
        , cpFullFold = optFullCaseFolding opts
        , cpDepth = 0
        }
      ast'
  pure (Regex prog pat (mkDFAEnv prog))

-- | Compile a pattern from UTF-8 bytes.
compileBytes :: Options -> BS.ByteString -> Either Error Regex
compileBytes opts bytes =
  case validateUtf8 bytes of
    Just off -> Left (InvalidUtf8 off)
    Nothing -> compileWith opts (TE.decodeUtf8 bytes)

-- | The pattern text a @Regex@ was compiled from.
patternText :: Regex -> T.Text
patternText = rePattern

-- | Number of capture groups, excluding group 0.
groupCount :: Regex -> Int
groupCount re = V.length (progGroupNames (reProgram re)) - 1

-- | Group names in group order, including group 0 ('Nothing').
groupNames :: Regex -> [Maybe T.Text]
groupNames re = V.toList (progGroupNames (reProgram re))

-- | A match: whole-match span and group spans, each in byte
-- offsets and code-point offsets.
data Match = Match
  { matchSpan :: !Span
  , matchCharSpan :: !(Int, Int)
  , -- | Group spans in byte offsets; index 0 is the whole match.
    matchGroups :: !(V.Vector (Maybe Span))
  , -- | Group spans in code-point offsets.
    matchCharGroups :: !(V.Vector (Maybe (Int, Int)))
  , matchText :: !T.Text
  , matchGroupNames :: !(V.Vector (Maybe T.Text))
  , matchInput :: !T.Text
  , matchInputBytes :: !BS.ByteString
  }
  deriving (Eq, Show)

-- | Byte span of a capture group.
groupSpan :: Match -> Int -> Maybe Span
groupSpan m i = matchGroups m V.!? i >>= id

-- | Code-point span of a capture group.
groupCharSpan :: Match -> Int -> Maybe (Int, Int)
groupCharSpan m i = matchCharGroups m V.!? i >>= id

-- | Text of a capture group.
groupText :: Match -> Int -> Maybe T.Text
groupText m i = do
  Span s e <- groupSpan m i
  pure (sliceBytes (matchInputBytes m) s e)

-- | Byte span of a named capture group: the first group with the
-- name that participated in the match.
namedGroup :: Match -> T.Text -> Maybe Span
namedGroup m name =
  case [i | (i, n) <- zip [0 ..] (V.toList (matchGroupNames m)), n == Just name] of
    [] -> Nothing
    idxs -> firstJust (map (groupSpan m) idxs)
  where
    firstJust [] = Nothing
    firstJust (Just x : _) = Just x
    firstJust (Nothing : rest) = firstJust rest

-- | Text of a named capture group.
--
-- >>> let Right re = compile "(?<user>[a-z]+)@(\\w+)"
-- >>> find re "mail bob@example now" >>= \m -> namedGroupText m "user"
-- Just "bob"
namedGroupText :: Match -> T.Text -> Maybe T.Text
namedGroupText m name = do
  Span s e <- namedGroup m name
  pure (sliceBytes (matchInputBytes m) s e)

-- | Slice a byte span out of the UTF-8 encoding of the input.
-- The encoding is computed once per search and carried in the
-- @Match@; slicing must not re-encode the input. Span
-- endpoints are code-point boundaries in a validated encoding,
-- so decoding cannot fail; the lenient fallback keeps the
-- function total.
sliceBytes :: BS.ByteString -> Int -> Int -> T.Text
sliceBytes bytes s e =
  case TE.decodeUtf8' (BS.take (e - s) (BS.drop s bytes)) of
    Right t -> t
    Left _ -> TE.decodeUtf8With lenientDecode (BS.take (e - s) (BS.drop s bytes))

toMatch :: Regex -> T.Text -> BS.ByteString -> VMResult -> Match
toMatch re input bytes res =
  let slots = vmrByteCaps res
      cslots = vmrCharCaps res
      pairs (a : b : rest) = (a, b) : pairs rest
      pairs _ = []
      bspans =
        V.fromList
          [ if s >= 0 && e >= 0 then Just (Span s e) else Nothing
          | (s, e) <- pairs slots
          ]
      cspans =
        V.fromList
          [ if s >= 0 && e >= 0 then Just (s, e) else Nothing
          | (s, e) <- pairs cslots
          ]
      whole = case bspans V.!? 0 of
        Just (Just sp) -> sp
        _ -> Span 0 0
      cwhole = case cspans V.!? 0 of
        Just (Just cs) -> cs
        _ -> (0, 0)
   in Match
        { matchSpan = whole
        , matchCharSpan = cwhole
        , matchGroups = bspans
        , matchCharGroups = cspans
        , matchText = sliceBytes bytes (spanStart whole) (spanEnd whole)
        , matchGroupNames = progGroupNames (reProgram re)
        , matchInput = input
        , matchInputBytes = bytes
        }

-- Build the input stream for a program.
streamFor :: Program -> BS.ByteString -> Stream
streamFor prog bytes =
  buildStream
    (progCanonical prog)
    Needs
      { needGrapheme = progNeedsGrapheme prog
      , needWord = progNeedsWord prog
      , needSentence = progNeedsSentence prog
      }
    bytes

modeFor :: Program -> SearchMode
modeFor prog
  | progAnchored prog = Anchored
  | not (null firstSet) || progLiteral prog /= Nothing =
      Prefiltered (mkFirstSet firstSet) prefixes (progLiteral prog)
  | otherwise = Unanchored
  where
    prefixes = progPrefixes prog
    firstSet
      | not (null (progFirstCps prog)) = progFirstCps prog
      | otherwise = [c | (c : _) <- prefixes]

searchFrom ::
  Regex -> T.Text -> BS.ByteString -> Int -> Int -> Bool -> Maybe Match
searchFrom re input bytes _startB startC light =
  let prog = reProgram re
      stream = streamFor prog bytes
      startPos = streamPosOfChar stream startC
      res = runST $ do
        ws <- newVMWorkspace prog
        fst <$> searchWithDFA ws (reDFAEnv re) prog stream startPos (modeFor prog) light
   in toMatch re input bytes <$> res

-- | Whether the pattern matches anywhere in the text.
isMatch :: Regex -> T.Text -> Bool
isMatch re input =
  case searchFrom re input (TE.encodeUtf8 input) 0 0 True of
    Just _ -> True
    Nothing -> False

-- | The leftmost-first match in the text, if any.
--
-- >>> let Right re = compile "(?<user>[a-z]+)@(\\w+)"
-- >>> fmap matchText (find re "mail bob@example now")
-- Just "bob@example"
-- >>> fmap matchSpan (find re "mail bob@example now")
-- Just (Span {spanStart = 5, spanEnd = 16})
find :: Regex -> T.Text -> Maybe Match
find re input = searchFrom re input (TE.encodeUtf8 input) 0 0 False

-- | All non-overlapping matches, left to right. The list is lazy:
-- matches are produced as demanded. After an empty match, the
-- search advances by one code point. An empty match whose end
-- equals the end of the preceding match is not reported; the
-- search advances by one code point instead.
--
-- >>> let Right re = compile "[a-z][0-9]"
-- >>> map matchText (findAll re "a1 b2 c")
-- ["a1","b2"]
findAll :: Regex -> T.Text -> [Match]
findAll re input = runST $ do
  -- One VM workspace and one DFA environment serve the
  -- whole scan; the list stays lazy through
  -- 'unsafeInterleaveST'. The workspace is scratch space
  -- with no observable state between searches, so sharing
  -- it across interleaved steps is safe.
  ws <- newVMWorkspace prog
  go ws (reDFAEnv re) 0 Nothing
  where
    bytes = TE.encodeUtf8 input
    prog = reProgram re
    stream = streamFor prog bytes
    mode = modeFor prog
    go ws env pos lastEnd = unsafeInterleaveST $ do
      (mres, env') <- searchWithDFA ws env prog stream pos mode False
      case mres of
        Nothing -> pure []
        Just res -> do
          let m = toMatch re input bytes res
              s = case vmrStreamCaps res of
                (x : _) -> x
                [] -> 0
              e = vmrStreamCaps res !! 1
              advance
                | e >= stLen stream = pure []
                | otherwise = go ws env' (nextOrigBoundary stream e) lastEnd
          if s == e && lastEnd == Just e
            then advance
            else do
              rest <-
                if s == e
                  then
                    if e >= stLen stream
                      then pure []
                      else go ws env' (nextOrigBoundary stream e) (Just e)
                  else go ws env' e (Just e)
              pure (m : rest)

-- | All non-overlapping matches, strictly.
findAll' :: Regex -> T.Text -> V.Vector Match
findAll' re input = V.fromList (findAll re input)

-- | The leftmost-first match with captures; identical to 'find'.
captures :: Regex -> T.Text -> Maybe Match
captures = find

-- | Match the whole text. Captures are leftmost-first among
-- whole-text matches.
fullMatch :: Regex -> T.Text -> Maybe Match
fullMatch re input =
  let bytes = TE.encodeUtf8 input
      prog = (reProgram re) {progLongest = True}
      stream = streamFor prog bytes
   in case runVM prog stream 0 (stLen stream) Anchored False of
        Just res
          | vmrStreamCaps res !! 1 == stLen stream ->
              Just (toMatch re input bytes res)
        _ -> Nothing

-- | Match anchored at a byte offset. The offset must lie on a
-- code-point boundary; otherwise the result is 'Nothing'.
matchAt :: Regex -> T.Text -> Int -> Maybe Match
matchAt re input offset =
  let bytes = TE.encodeUtf8 input
      prog = reProgram re
      stream = streamFor prog bytes
   in if offset < 0 || offset > BS.length bytes || not (isBoundary bytes offset)
        then Nothing
        else
          toMatch re input bytes
            <$> runVM
              prog
              stream
              (streamPosOfChar stream (countCps bytes 0 offset))
              (stLen stream)
              Anchored
              False

-- | Find a match in UTF-8 bytes. Invalid UTF-8 is an error.
findBytes :: Regex -> BS.ByteString -> Either Error (Maybe Match)
findBytes re bytes =
  case validateUtf8 bytes of
    Just off -> Left (InvalidUtf8 off)
    Nothing -> Right (searchFrom re (TE.decodeUtf8 bytes) bytes 0 0 False)

data TemplatePart
  = TLit !T.Text
  | TGroup !Int
  | TNamed !T.Text

parseTemplate :: T.Text -> [TemplatePart]
parseTemplate t = go (T.unpack t) []
  where
    go [] acc = [TLit (T.pack (reverse acc)) | not (null acc)]
    go ('$' : '$' : rest) acc = go rest ('$' : acc)
    go ('$' : '{' : rest) acc =
      case break (== '}') rest of
        (name, '}' : rest') ->
          flush acc ++ [refPart name] ++ go rest' []
        _ -> go rest ('{' : '$' : acc)
    go ('$' : rest) acc =
      case span isRefChar rest of
        (name@(_ : _), rest') -> flush acc ++ [refPart name] ++ go rest' []
        _ -> go rest ('$' : acc)
    go (c : rest) acc = go rest (c : acc)
    flush [] = []
    flush acc = [TLit (T.pack (reverse acc))]
    isRefChar c =
      (c >= '0' && c <= '9')
        || (c >= 'a' && c <= 'z')
        || (c >= 'A' && c <= 'Z')
        || c `elem` ['_', '.', '[', ']']
    refPart name
      | not (null name) && all (\c -> c >= '0' && c <= '9') name =
          TGroup (parseGroupIndex name)
      | otherwise = TNamed (T.pack name)
    -- Saturating decimal parse: an index past the group count
    -- is rejected or expands to empty downstream, so values
    -- saturate well above any real group count instead of
    -- overflowing.
    parseGroupIndex = foldl step 0
      where
        step acc c = min 1000000000 (acc * 10 + (fromEnum c - fromEnum '0'))

expandTemplate ::
  Bool -> Regex -> [TemplatePart] -> Match -> Either Error T.Text
expandTemplate checked re parts m =
  T.concat <$> traverse expand parts
  where
    expand (TLit t) = Right t
    expand (TGroup i)
      | i > groupCount re =
          if checked
            then
              Left
                ( InvalidTemplate
                    (Span 0 0)
                    ("replacement refers to unknown group " <> T.pack (show i))
                )
            else Right T.empty
      | otherwise = Right (maybe T.empty id (groupText m i))
    expand (TNamed name)
      | name `notElem` [n | Just n <- groupNames re] =
          if checked
            then
              Left
                ( InvalidTemplate
                    (Span 0 0)
                    ("replacement refers to unknown group " <> name)
                )
            else Right T.empty
      | otherwise = Right (maybe T.empty id (namedGroupText m name))

replaceAllWith ::
  (Match -> Either Error T.Text) -> Regex -> T.Text -> Either Error T.Text
replaceAllWith f re input = do
  pieces <- go 0 (findAll re input)
  pure (T.concat pieces)
  where
    bytes = TE.encodeUtf8 input
    go lastEnd [] =
      Right [sliceBytes bytes lastEnd (BS.length bytes)]
    go lastEnd (m : rest) = do
      replacement <- f m
      let Span s e = matchSpan m
          before = sliceBytes bytes lastEnd s
      rest' <- go e rest
      pure (before : replacement : rest')

-- | Replace every match using a template: @$1@, @${name}@, @$0@
-- for the whole match, @$$@ for a literal @$@. References to
-- unknown groups expand to the empty string.
--
-- >>> let Right re = compile "(a+)(b+)"
-- >>> replace re "$2$1" "aabb"
-- "bbaa"
replace :: Regex -> T.Text -> T.Text -> T.Text
replace re template input =
  case replaceAllWith (expandTemplate False re (parseTemplate template)) re input of
    Right t -> t
    Left _ -> input

-- | Replace every match using a template, reporting references to
-- unknown groups as errors.
replaceChecked :: Regex -> T.Text -> T.Text -> Either Error T.Text
replaceChecked re template input =
  replaceAllWith (expandTemplate True re (parseTemplate template)) re input

-- | Replace every match with the result of a function.
replaceWith :: Regex -> (Match -> T.Text) -> T.Text -> T.Text
replaceWith re f input =
  case replaceAllWith (Right . f) re input of
    Right t -> t
    Left _ -> input

-- | Options for 'splitWith'.
data SplitOptions = SplitOptions
  { -- | Maximum number of pieces to return.
    soLimit :: !(Maybe Int)
  , -- | Insert capture-group texts between pieces.
    soIncludeCaptures :: !Bool
  }
  deriving (Eq, Show)

-- | Default split options: no piece limit, capture texts
-- not inserted.
defaultSplitOptions :: SplitOptions
defaultSplitOptions =
  SplitOptions {soLimit = Nothing, soIncludeCaptures = False}

-- | Split the text at every match.
split :: Regex -> T.Text -> [T.Text]
split = splitWith defaultSplitOptions

-- | Split the text at every match, with options.
splitWith :: SplitOptions -> Regex -> T.Text -> [T.Text]
splitWith opts re input =
  applyLimit (go 0 (findAll re input))
  where
    bytes = TE.encodeUtf8 input
    piece s e = sliceBytes bytes s e
    go lastEnd [] = [piece lastEnd (BS.length bytes)]
    go lastEnd (m : rest) =
      let Span s e = matchSpan m
          caps =
            if soIncludeCaptures opts
              then
                [ maybe T.empty id (groupText m i)
                | i <- [1 .. groupCount re]
                ]
              else []
       in piece lastEnd s : caps ++ go e rest
    applyLimit pieces = case soLimit opts of
      Just n | n > 0 -> take n pieces
      _ -> pieces

-- | Full case folding of a text (UAX #21 caseless form).
-- This is the case conversion of UTS #18 RL2.4: two texts
-- are caselessly equal exactly when their foldings are
-- canonically equivalent.
--
-- >>> caseFoldText "Straße"
-- "strasse"
caseFoldText :: T.Text -> T.Text
caseFoldText = fullFoldText

-- | Split a text into extended grapheme clusters (UAX #29).
--
-- >>> graphemeClusters "a\x0301\&b"
-- ["a\769","b"]
graphemeClusters :: T.Text -> [T.Text]
graphemeClusters t =
  [ T.take (e - s) (T.drop s t)
  | (s, e) <- zip bounds (drop 1 bounds)
  ]
  where
    cps = map (fromIntegral . fromEnum) (T.unpack t)
    bounds = [i | (i, b) <- zip [0 ..] (graphemeBoundaries cps), b]
