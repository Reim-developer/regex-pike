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
  ) where

import qualified Data.ByteString as BS
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import qualified Data.Vector as V

import Text.Regex.Pike.AST (Flags (..), defaultFlags)
import Text.Regex.Pike.Compiler (compileAst)
import Text.Regex.Pike.Error
import Text.Regex.Pike.Parser (parsePattern)
import Text.Regex.Pike.Program (Program (..))
import Text.Regex.Pike.Unicode (unicodeVersion)
import Text.Regex.Pike.Utf8 (countCps, decodeAt, isBoundary, validateUtf8)
import Text.Regex.Pike.VM (SearchMode (..), VMResult (..), runVM)

-- | A compiled regular expression.
data Regex = Regex
  { reProgram :: !Program
  , rePattern :: !T.Text
  }

instance Show Regex where
  show re = "Regex " ++ show (rePattern re)

-- | Compilation options.
data Options = Options
  { -- | Case-insensitive matching (simple case folding).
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
  }
  deriving (Eq, Show)

-- | Default compilation options: Unicode mode on, every
-- other flag off, program-size cap 100000 instructions.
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
    , optMaxProgramSize = 100000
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
  prog <-
    compileAst
      (optMaxProgramSize opts)
      (optLongestMatch opts)
      groups
      names
      (BS.length bytes)
      ast
  pure (Regex prog pat)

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

searchFrom ::
  Regex -> T.Text -> BS.ByteString -> Int -> Int -> Bool -> Maybe Match
searchFrom re input bytes startB startC light =
  toMatch re input bytes <$> runVM prog bytes startB startC mode light
  where
    prog = reProgram re
    prefixes = progPrefixes prog
    firstBs = progFirstBytes prog
    mode
      | progAnchored prog = Anchored
      | not (null prefixes) =
          Prefiltered
            (foldl unionB [] (map firstByteOf prefixes))
            prefixes
      | not (null firstBs) = Prefiltered firstBs []
      | otherwise = Unanchored
    unionB a b = a ++ [x | x <- b, x `notElem` a]
    firstByteOf p = maybe [] (\(b, _) -> [b]) (BS.uncons p)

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
findAll re input = go 0 0 Nothing
  where
    bytes = TE.encodeUtf8 input
    go posB posC lastEnd =
      case searchFrom re input bytes posB posC False of
        Nothing -> []
        Just m ->
          let Span s e = matchSpan m
              (_, ce) = matchCharSpan m
              advance =
                case decodeAt bytes e of
                  Just (_, len) -> go (e + len) (ce + 1)
                  Nothing -> const []
           in if s == e && lastEnd == Just e
                then advance lastEnd
                else
                  m :
                    if s == e
                      then advance (Just e)
                      else go e ce (Just e)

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
   in case runVM prog bytes 0 0 Anchored False of
        Just res ->
          let m = toMatch re input bytes res
           in if spanEnd (matchSpan m) == BS.length bytes
                then Just m
                else Nothing
        Nothing -> Nothing

-- | Match anchored at a byte offset. The offset must lie on a
-- code-point boundary; otherwise the result is 'Nothing'.
matchAt :: Regex -> T.Text -> Int -> Maybe Match
matchAt re input offset =
  let bytes = TE.encodeUtf8 input
   in if offset < 0 || offset > BS.length bytes || not (isBoundary bytes offset)
        then Nothing
        else
          toMatch re input bytes
            <$> runVM (reProgram re) bytes offset (countCps bytes 0 offset) Anchored False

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
