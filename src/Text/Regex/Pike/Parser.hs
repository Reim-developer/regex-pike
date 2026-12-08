-- | Pattern parser.
--
-- The parser is a hand-written monad: strict state threaded through
-- 'Either'. State carries the input position, the flags in effect
-- (lexically scoped by groups), capture-group numbering and names,
-- and the nesting depth. Recursive descent follows the precedence
-- alternation, concatenation, repetition, atom.
module Text.Regex.Pike.Parser
  ( P (..)
  , PState (..)
  , parsePattern
  , maxRepeatCount
  , maxNestingDepth
  ) where

import Control.Applicative (Alternative (..), optional)
import Control.Monad (void, when)
import qualified Data.ByteString as BS
import Data.Char (chr, isAlphaNum, isDigit, isLetter)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Data.Word (Word32)

import Text.Regex.Pike.AST
import Text.Regex.Pike.Error
import Text.Regex.Pike.Unicode
  ( emptyRanges
  , lookupName
  , lookupNamedSequence
  , mkRanges
  , perlRanges
  , posixClass
  , propertySpecKnown
  )
import Text.Regex.Pike.Utf8 (decodeAt)

-- | Maximum bound of a counted repetition.
-- Repetition counts are bounded here only to keep the
-- parser's arithmetic small; the program-size estimate
-- (optMaxProgramSize) is the real limit on expansion.
maxRepeatCount :: Int
maxRepeatCount = 1000000

-- | Maximum group/class nesting depth.
maxNestingDepth :: Int
maxNestingDepth = 128

data PState = PState
  { psInput :: !BS.ByteString
  , psPos :: !Int
  , psFlags :: !Flags
  , psGroups :: !Int
  , psNames :: !(Map.Map T.Text Int)
  , psGroupNames :: ![Maybe T.Text]
  , psDepth :: !Int
  }

newtype P a = P {runP :: PState -> Either Error (a, PState)}

instance Functor P where
  fmap f (P g) = P (\s -> (\(a, s') -> (f a, s')) <$> g s)

instance Applicative P where
  pure a = P (\s -> Right (a, s))
  P f <*> P g = P (\s -> do
    (h, s') <- f s
    (a, s'') <- g s'
    Right (h a, s''))

instance Monad P where
  P g >>= f = P (\s -> do
    (a, s') <- g s
    runP (f a) s')

instance Alternative P where
  empty = P (\_ -> Left (ParseError (Span 0 0) UnexpectedEnd))
  P f <|> P g =
    P
      ( \s -> case f s of
          Right r -> Right r
          Left e -> case g s of
            Right r -> Right r
            Left _ -> Left e
      )

-- | Parse a pattern. Returns the AST, the number of capture
-- groups, and group names in group order (excluding group 0).
-- Capture groups inside a zero-maximum repetition are dropped
-- by 'normalizeRepetitions': they keep their index (so later
-- groups are not renumbered) but lose their name and do not
-- extend the group count.
parsePattern ::
  Flags -> BS.ByteString -> Either Error (Ast, Int, [Maybe T.Text])
parsePattern flags input =
  case runP top (initialState flags input) of
    Left e -> Left e
    Right (ast, st) ->
      let (ast', live) = normalizeRepetitions ast
          groupCount = maximum (0 : live)
          names =
            [ if i `elem` live then name else Nothing
            | (i, name) <- zip [1 ..] (reverse (psGroupNames st))
            ]
       in Right (ast', groupCount, take groupCount names)
  where
    top = do
      ast <- parseAlt
      skipX
      eof <- atEnd
      if eof
        then pure ast
        else do
          mc <- peekCp
          errHere (UnexpectedChar (maybe '?' cpChar mc))

initialState :: Flags -> BS.ByteString -> PState
initialState flags input =
  PState
    { psInput = input
    , psPos = 0
    , psFlags = flags
    , psGroups = 0
    , psNames = Map.empty
    , psGroupNames = []
    , psDepth = 0
    }

cpChar :: Word32 -> Char
cpChar = chr . fromIntegral

getState :: P PState
getState = P (\s -> Right (s, s))

modifyState :: (PState -> PState) -> P ()
modifyState f = P (\s -> Right ((), f s))

getPos :: P Int
getPos = psPos <$> getState

getFlags :: P Flags
getFlags = psFlags <$> getState

atEnd :: P Bool
atEnd = do
  st <- getState
  pure (psPos st >= BS.length (psInput st))

peekCp :: P (Maybe Word32)
peekCp = do
  st <- getState
  pure (fst <$> decodeAt (psInput st) (psPos st))

peekCpAt :: Int -> P (Maybe Word32)
peekCpAt off = do
  st <- getState
  let pos = psPos st + off
  if pos >= BS.length (psInput st)
    then pure Nothing
    else pure (fst <$> decodeAt (psInput st) pos)

-- | Byte offset after the code point at the given byte offset.
cpEndAt :: BS.ByteString -> Int -> Int
cpEndAt bs pos = case decodeAt bs pos of
  Just (_, len) -> pos + len
  Nothing -> pos

advance :: P (Maybe Word32)
advance = do
  st <- getState
  case decodeAt (psInput st) (psPos st) of
    Nothing -> pure Nothing
    Just (cp, len) -> do
      modifyState (\s -> s {psPos = psPos s + len})
      pure (Just cp)

advanceIf :: Word32 -> P Bool
advanceIf c = do
  mc <- peekCp
  if mc == Just c
    then advance >> pure True
    else pure False

errAt :: Span -> ParseErrorKind -> P a
errAt sp kind = P (\_ -> Left (ParseError sp kind))

errHere :: ParseErrorKind -> P a
errHere kind = do
  st <- getState
  let pos = psPos st
      end = cpEndAt (psInput st) pos
  errAt (Span pos (max end (pos + 1))) kind

unsupportedAt :: Span -> T.Text -> T.Text -> P a
unsupportedAt sp feature hint =
  P (\_ -> Left (Unsupported sp feature hint))

spanFrom :: Int -> P Span
spanFrom start = Span start <$> getPos

-- | Skip whitespace and comments in extended (@x@) mode.
skipX :: P ()
skipX = do
  flags <- getFlags
  when (fIgnoreWhitespace flags) loop
  where
    loop = do
      mc <- peekCp
      case mc of
        Just c
          | c `elem` [32, 9, 10, 13, 12, 11] -> advance >> loop
          | c == 35 -> skipComment >> loop
        _ -> pure ()
    skipComment = do
      mc <- peekCp
      case mc of
        Just 10 -> pure ()
        Just _ -> advance >> skipComment
        Nothing -> pure ()

parseAlt :: P Ast
parseAlt = do
  first <- parseConcat
  branches <- manyBranch
  pure $ case branches of
    [] -> first
    _ -> AAlt (first : branches)
  where
    manyBranch = do
      skipX
      isBar <- advanceIf 124
      if isBar
        then do
          b <- parseConcat
          rest <- manyBranch
          pure (b : rest)
        else pure []

parseConcat :: P Ast
parseConcat = do
  items <- go
  pure $ case items of
    [] -> AEmpty
    [x] -> x
    xs -> AConcat xs
  where
    go = do
      skipX
      mc <- peekCp
      case mc of
        Nothing -> pure []
        Just 41 -> pure []
        Just 124 -> pure []
        Just _ -> do
          x <- parseRepeat
          rest <- go
          pure (x : rest)

parseRepeat :: P Ast
parseRepeat = do
  atom <- parseAtom
  go atom
  where
    go atom = do
      skipX
      mc <- peekCp
      case mc of
        Just 42 -> quantifier atom 0 Nothing
        Just 43 -> quantifier atom 1 Nothing
        Just 63 -> quantifier atom 0 (Just 1)
        Just 123 -> do
          (n, mx, sp) <- parseCounted
          greed <- parseGreed
          go (ARepeat atom n mx greed sp)
        _ -> pure atom
    quantifier atom n mx = do
      start <- getPos
      void advance
      greed <- parseGreed
      sp <- spanFrom start
      go (ARepeat atom n mx greed sp)

parseGreed :: P Greed
parseGreed = do
  -- The lazy marker binds to the quantifier just parsed.
  -- In x-mode, whitespace between the quantifier and the
  -- marker is ignored, as it is everywhere else: @{2} ?@
  -- is the lazy @{2}?@, not an optional repeat.
  skipX
  lazyMark <- optional (advanceIf 63)
  flags <- getFlags
  let base = case lazyMark of
        Just True -> Lazy
        _ -> Greedy
  pure $
    if fSwapGreed flags
      then case base of
        Greedy -> Lazy
        Lazy -> Greedy
      else base

parseCounted :: P (Int, Maybe Int, Span)
parseCounted = do
  start <- getPos
  void advance
  n <- decimal start
  mc <- peekCp
  (mx, _) <- case mc of
    Just 125 -> advance >> pure (Just n, ())
    Just 44 -> do
      void advance
      mc2 <- peekCp
      case mc2 of
        Just 125 -> advance >> pure (Nothing, ())
        _ -> do
          m <- decimal start
          closeCounted start
          pure (Just m, ())
    Nothing -> errAt (Span start (start + 1)) UnclosedCountedRepetition
    Just _ ->
      errHere
        (BadRepeat "repetition quantifier expects a valid decimal")
  sp <- spanFrom start
  case mx of
    Just m
      | m < n ->
          errAt
            sp
            (BadRepeat "invalid repetition count range, the start must be <= the end")
    _ -> pure ()
  when (n > maxRepeatCount) $
    errAt sp (RepeatCountTooLarge n)
  case mx of
    Just m
      | m > maxRepeatCount -> errAt sp (RepeatCountTooLarge m)
    _ -> pure ()
  pure (n, mx, sp)
  where
    decimal start = do
      mc <- peekCp
      case mc of
        Nothing ->
          errAt (Span start (start + 1)) UnclosedCountedRepetition
        Just c
          | isDigit (cpChar c) -> digits 0
          | otherwise ->
              errHere
                (BadRepeat "repetition quantifier expects a valid decimal")
    digits acc = do
      mc <- peekCp
      case mc of
        Just c
          | isDigit (cpChar c) -> do
              void advance
              digits (min (maxRepeatCount + 1) (acc * 10 + fromIntegral (c - 48)))
        _ -> pure acc
    closeCounted start = do
      mc <- peekCp
      case mc of
        Just 125 -> void advance
        Nothing ->
          errAt (Span start (start + 1)) UnclosedCountedRepetition
        Just _ ->
          errHere
            (BadRepeat "repetition quantifier expects a valid decimal")

parseAtom :: P Ast
parseAtom = do
  mc <- peekCp
  flags <- getFlags
  case mc of
    Nothing -> errHere UnexpectedEnd
    Just 46 -> advance >> pure (AAny (fDotAll flags) (fCRLF flags))
    Just 94 ->
      advance
        >> pure
          ( AAssert
              ( if fMultiLine flags
                  then AStartLine (fCRLF flags)
                  else AStartText
              )
          )
    Just 36 ->
      advance
        >> pure
          ( AAssert
              ( if fMultiLine flags
                  then AEndLine (fCRLF flags)
                  else AEndText
              )
          )
    Just 40 -> parseGroup
    Just 91 -> parseClassAtom
    Just 92 -> parseEscape
    Just c
      | c `elem` [42, 43, 63, 123] ->
          errHere RepetitionMissingExpression
      | c == 41 || c == 124 -> errHere (UnexpectedChar (cpChar c))
      | otherwise -> do
          void advance
          pure (ALit c (fCaseInsensitive flags) (fUnicode flags))

enterDepth :: P ()
enterDepth = do
  st <- getState
  if psDepth st >= maxNestingDepth
    then errHere NestingTooDeep
    else modifyState (\s -> s {psDepth = psDepth s + 1})

exitDepth :: P ()
exitDepth = modifyState (\s -> s {psDepth = psDepth s - 1})

parseGroup :: P Ast
parseGroup = do
  start <- getPos
  void advance
  enterDepth
  savedFlags <- getFlags
  mc <- peekCp
  result <- case mc of
    Just 63 -> do
      void advance
      parseGroupQuestion start savedFlags
    _ -> captureGroup start savedFlags Nothing
  exitDepth
  pure result

captureGroup :: Int -> Flags -> Maybe T.Text -> P Ast
captureGroup start savedFlags mname = do
  idx <- assignGroup mname
  body <- parseAlt
  closeGroup start
  modifyState (\s -> s {psFlags = savedFlags})
  pure (ACapture idx mname body)

assignGroup :: Maybe T.Text -> P Int
assignGroup mname = do
  st <- getState
  let idx = psGroups st + 1
  case mname of
    Just name
      | Map.member name (psNames st) ->
          errHere (DuplicateGroupName name)
    _ -> pure ()
  modifyState
    ( \s ->
        s
          { psGroups = idx
          , psGroupNames = mname : psGroupNames s
          , psNames = case mname of
              Just name -> Map.insert name idx (psNames s)
              Nothing -> psNames s
          }
    )
  pure idx

closeGroup :: Int -> P ()
closeGroup start = do
  skipX
  mc <- peekCp
  case mc of
    Just 41 -> void advance
    _ -> errAt (Span start (start + 1)) UnclosedGroup

parseGroupQuestion :: Int -> Flags -> P Ast
parseGroupQuestion start savedFlags = do
  mc <- peekCp
  case mc of
    Just 58 -> do
      void advance
      body <- parseAlt
      closeGroup start
      modifyState (\s -> s {psFlags = savedFlags})
      pure body
    Just 80 -> do
      void advance
      mc2 <- peekCp
      case mc2 of
        Just 60 -> advance >> namedCapture start savedFlags
        Just 61 -> do
          sp <- spanFrom start
          unsupportedAt
            sp
            "named backreference (?P=name)"
            "backreferences are not supported: linear-time engines cannot express them"
        _ -> errHere (BadFlag 'P')
    Just 60 -> do
      void advance
      mc2 <- peekCp
      case mc2 of
        Just 61 -> do
          sp <- spanFrom start
          unsupportedAt
            sp
            "lookbehind (?<=...)"
            "lookaround is not supported: linear-time engines cannot express it"
        Just 33 -> do
          sp <- spanFrom start
          unsupportedAt
            sp
            "lookbehind (?<!...)"
            "lookaround is not supported: linear-time engines cannot express it"
        _ -> namedCapture start savedFlags
    Just 61 -> do
      sp <- spanFrom start
      unsupportedAt
        sp
        "lookahead (?=...)"
        "lookaround is not supported: linear-time engines cannot express it"
    Just 33 -> do
      sp <- spanFrom start
      unsupportedAt
        sp
        "lookahead (?!...)"
        "lookaround is not supported: linear-time engines cannot express it"
    Just 62 -> do
      sp <- spanFrom start
      unsupportedAt
        sp
        "atomic group (?>...)"
        "atomic groups are not supported: they are unnecessary in a linear-time engine"
    Just 40 -> do
      sp <- spanFrom start
      unsupportedAt
        sp
        "conditional (?(...)...)"
        "conditionals are not supported: linear-time engines cannot express them"
    _ -> parseFlagGroup start savedFlags

namedCapture :: Int -> Flags -> P Ast
namedCapture start savedFlags = do
  name <- parseGroupName start
  captureGroup start savedFlags (Just name)

parseGroupName :: Int -> P T.Text
parseGroupName start = do
  chars <- go []
  let name = T.pack (reverse chars)
  if T.null name
    then errAt (Span start (start + 1)) (InvalidGroupName "empty capture group name")
    else pure name
  where
    go acc = do
      mc <- peekCp
      case mc of
        Just 62 -> advance >> pure acc
        Just c
          | validNameChar (null acc) c -> advance >> go (cpChar c : acc)
          | otherwise ->
              errHere
                ( InvalidGroupName
                    ("invalid capture group character: " <> T.singleton (cpChar c))
                )
        Nothing -> errAt (Span start (start + 1)) UnclosedGroup
    validNameChar isFirst c =
      let ch = cpChar c
       in if isFirst
            then isLetter ch || ch == '_'
            else isAlphaNum ch || ch `elem` ['_', '.', '[', ']']

parseFlagGroup :: Int -> Flags -> P Ast
parseFlagGroup start savedFlags = do
  newFlags <- parseFlagSet savedFlags
  mc <- peekCp
  case mc of
    Just 41 -> do
      void advance
      modifyState (\s -> s {psFlags = newFlags})
      pure AEmpty
    Just 58 -> do
      void advance
      modifyState (\s -> s {psFlags = newFlags})
      body <- parseAlt
      closeGroup start
      modifyState (\s -> s {psFlags = savedFlags})
      pure body
    _ -> errHere (BadFlag (maybe '?' cpChar mc))

parseFlagSet :: Flags -> P Flags
parseFlagSet base = go base True False
  where
    go flags setting seenAny = do
      mc <- peekCp
      case mc of
        Just 45
          | setting -> advance >> go flags False True
          | otherwise -> errHere (BadFlag '-')
        Just c
          | cpChar c `elem` flagLetters -> do
              void advance
              go (applyFlag (cpChar c) setting flags) setting True
        _
          | seenAny -> pure flags
          | otherwise -> errHere (BadFlag (maybe '?' cpChar mc))
    flagLetters :: String
    flagLetters = "imsxUuR"

applyFlag :: Char -> Bool -> Flags -> Flags
applyFlag 'i' v f = f {fCaseInsensitive = v}
applyFlag 'm' v f = f {fMultiLine = v}
applyFlag 's' v f = f {fDotAll = v}
applyFlag 'x' v f = f {fIgnoreWhitespace = v}
applyFlag 'U' v f = f {fSwapGreed = v}
applyFlag 'u' v f = f {fUnicode = v}
applyFlag 'R' v f = f {fCRLF = v}
applyFlag _ _ f = f

parseEscape :: P Ast
parseEscape = do
  start <- getPos
  void advance
  flags <- getFlags
  mc <- peekCp
  case mc of
    Nothing -> errAt (Span start (start + 1)) (BadEscape "incomplete escape sequence")
    Just c -> escapeWith start flags c

escapeWith :: Int -> Flags -> Word32 -> P Ast
escapeWith start flags c
  | c `elem` [100, 68, 115, 83, 119, 87] = do
      void advance
      let kind = cpChar (lowerCp c)
          neg = c `elem` [68, 83, 87]
          expr0 = CERanges (perlRanges kind (fUnicode flags))
          expr = if neg then CENeg expr0 else expr0
      pure (AClass expr (fCaseInsensitive flags) (fUnicode flags))
  | c == 112 || c == 80 = do
      expr <- parseProperty start (c == 80)
      pure (AClass expr (fCaseInsensitive flags) (fUnicode flags))
  | c == 98 = do
      void advance
      mc <- peekCp
      case mc of
        Just 123 -> do
          named <- boundaryKindAhead
          if named
            then do
              kind <- parseBoundaryKind start False
              pure (AAssert (kind (fUnicode flags)))
            else pure (AAssert (AWordBoundary (fUnicode flags)))
        _ -> pure (AAssert (AWordBoundary (fUnicode flags)))
  | c == 66 = do
      void advance
      mc <- peekCp
      case mc of
        Just 123 -> do
          named <- boundaryKindAhead
          if named
            then do
              kind <- parseBoundaryKind start True
              pure (AAssert (kind (fUnicode flags)))
            else pure (AAssert (ANotWordBoundary (fUnicode flags)))
        _ -> pure (AAssert (ANotWordBoundary (fUnicode flags)))
  | c == 88 = advance >> pure (AGraphemeCluster True False)
  | c == 78 = parseNamedChar start flags
  | c == 65 = advance >> pure (AAssert AStartText)
  | c == 122 = advance >> pure (AAssert AEndText)
  | c == 90 = do
      void advance
      sp <- spanFrom start
      unsupportedAt sp "\\Z" "use \\z for end of text"
  | c >= 48 && c <= 57 = do
      void advance
      sp <- spanFrom start
      unsupportedAt
        sp
        ("backreference \\" <> T.singleton (cpChar c))
        "backreferences are not supported: linear-time engines cannot express them; restructure with a repeated group"
  | c == 81 = parseQuoted start flags
  | c `elem` [110, 114, 116, 102, 118, 97] = do
      void advance
      pure (ALit (controlCp c) (fCaseInsensitive flags) (fUnicode flags))
  | c == 120 || c == 117 || c == 85 = do
      cp <- parseHexEscape start c
      pure (ALit cp (fCaseInsensitive flags) (fUnicode flags))
  | isAsciiAlnum c = do
      void advance
      sp <- spanFrom start
      errAt sp (BadEscape ("unrecognized escape sequence: \\" <> T.singleton (cpChar c)))
  | otherwise = do
      void advance
      pure (ALit c (fCaseInsensitive flags) (fUnicode flags))

lowerCp :: Word32 -> Word32
lowerCp c
  | c >= 65 && c <= 90 = c + 32
  | otherwise = c

controlCp :: Word32 -> Word32
controlCp 110 = 10
controlCp 114 = 13
controlCp 116 = 9
controlCp 102 = 12
controlCp 118 = 11
controlCp _ = 7

isAsciiAlnum :: Word32 -> Bool
isAsciiAlnum c =
  (c >= 48 && c <= 57) || (c >= 65 && c <= 90) || (c >= 97 && c <= 122)

-- | Whether one of the valid \\b{...} boundary forms
-- follows at the current position. When none follows, the
-- brace is left for repetition-quantifier parsing.
boundaryKindAhead :: P Bool
boundaryKindAhead = do
  st <- getState
  let rest = BS.drop (psPos st) (psInput st)
      forms =
        [ "{start-half}"
        , "{end-half}"
        , "{start}"
        , "{end}"
        , "{g}"
        , "{w}"
        , "{s}"
        ]
  pure (any (`BS.isPrefixOf` rest) forms)

parseBoundaryKind :: Int -> Bool -> P (Bool -> AssertKind)
parseBoundaryKind start negated = do
  void advance
  name <- readUntilCloseBrace start
  case (name, negated) of
    ("g", False) -> pure (const AGraphemeBoundary)
    ("g", True) -> pure (const ANotGraphemeBoundary)
    ("w", False) -> pure (const AWordBoundaryUax)
    ("w", True) -> pure (const ANotWordBoundaryUax)
    ("s", False) -> pure (const ASentenceBoundary)
    ("s", True) -> pure (const ANotSentenceBoundary)
    ("start", False) -> pure AWordStart
    ("end", False) -> pure AWordEnd
    ("start-half", False) -> pure AWordStartHalf
    ("end-half", False) -> pure AWordEndHalf
    _ ->
      errAt
        (Span start (start + 2))
        (BadEscape ("unrecognized word boundary: \\b{" <> name <> "}"))

-- | Parse @\\N{...}@: a named character or named sequence
-- (UTS #18 RL2.5). A sequence becomes a non-capturing group
-- so it behaves as a single element for quantifiers.
parseNamedChar :: Int -> Flags -> P Ast
parseNamedChar start flags = do
  void advance
  mc <- peekCp
  case mc of
    Just 123 -> do
      void advance
      name <- readUntilCloseBrace start
      case lookupName name of
        [cp] ->
          pure (ALit cp (fCaseInsensitive flags) (fUnicode flags))
        [] -> case lookupNamedSequence name of
          Just cps ->
            pure
              ( AGroup
                  ( AConcat
                      [ ALit cp (fCaseInsensitive flags) (fUnicode flags)
                      | cp <- cps
                      ]
                  )
              )
          Nothing -> do
            sp <- spanFrom start
            errAt
              sp
              (BadProperty ("unrecognized character name: " <> name))
        _ -> do
          sp <- spanFrom start
          errAt sp (BadProperty ("ambiguous character name: " <> name))
    _ ->
      errAt
        (Span start (start + 2))
        (BadEscape "expected { after \\N")

readUntilCloseBrace :: Int -> P T.Text
readUntilCloseBrace start = go []
  where
    go acc = do
      mc <- peekCp
      case mc of
        Just 125 -> advance >> pure (T.pack (reverse acc))
        Just c -> advance >> go (cpChar c : acc)
        Nothing ->
          errAt
            (Span start (start + 1))
            (BadEscape "unclosed escape sequence")

parseProperty :: Int -> Bool -> P ClassExpr
parseProperty start negated = do
  flags <- getFlags
  void advance
  if not (fUnicode flags)
    then errAt (Span start (start + 2)) UnicodeNotAllowed
    else do
      mc <- peekCp
      name <- case mc of
        Just 123 -> do
          void advance
          readPropertyContent start
        Just c -> advance >> pure (T.singleton (cpChar c))
        Nothing ->
          errAt (Span start (start + 1)) (BadEscape "incomplete escape sequence")
      sp <- spanFrom start
      if propertySpecKnown name
        then
          pure
            ( if negated
                then CENeg (CEProperty name sp)
                else CEProperty name sp
            )
        else errAt sp (BadProperty name)

-- Read a @\\p{...}@ body. A @/regex/@ value may contain
-- braces, so the closing brace is recognized only outside
-- a regex value (and outside its character classes).
readPropertyContent :: Int -> P T.Text
readPropertyContent start = go [] False False False False False
  where
    -- acc, seenEq, valueStarted, inRegex, inClass, escaped
    go acc seenEq valueStarted inRegex inClass escaped = do
      mc <- peekCp
      case mc of
        Nothing ->
          errAt (Span start (start + 1)) (BadEscape "unclosed escape sequence")
        Just c
          | escaped -> advance >> go (cpChar c : acc) seenEq True inRegex inClass False
          | inRegex && c == 92 ->
              advance >> go (cpChar c : acc) seenEq True inRegex inClass True
          | inRegex && c == 91 ->
              advance >> go (cpChar c : acc) seenEq True inRegex True False
          | inRegex && c == 93 && inClass ->
              advance >> go (cpChar c : acc) seenEq True inRegex False False
          | inRegex && c == 47 && not inClass ->
              advance >> go (cpChar c : acc) seenEq True False inClass False
          | c == 125 && not inRegex ->
              advance >> pure (T.pack (reverse acc))
          | otherwise -> do
              void advance
              let seenEq' = seenEq || c == 61
                  valueStarted' = valueStarted || (seenEq && c /= 61)
                  inRegex' =
                    inRegex
                      || (seenEq && not valueStarted && c == 47)
              go (cpChar c : acc) seenEq' valueStarted' inRegex' inClass False

parseHexEscape :: Int -> Word32 -> P Word32
parseHexEscape start kind = do
  void advance
  mc <- peekCp
  value <- case mc of
    Just 123 -> do
      void advance
      v <- hexDigits start (0 :: Word32) (0 :: Int)
      mc2 <- peekCp
      case mc2 of
        Just 125 -> advance >> pure v
        _ ->
          errAt
            (Span start (start + 2))
            (BadEscape "unclosed hexadecimal literal")
    _ -> do
      let count = case kind of
            120 -> 2 :: Int
            117 -> 4
            _ -> 8
      fixedHex start count (0 :: Word32)
  if value > 0x10FFFF || (value >= 0xD800 && value <= 0xDFFF)
    then do
      sp <- spanFrom start
      errAt sp (BadEscape "hexadecimal literal is not a Unicode scalar value")
    else pure value
  where
    hexDigits s acc n = do
      mc <- peekCp
      case mc of
        Just c
          | isHex c -> advance >> hexDigits s (acc * 16 + hexVal c) (n + 1)
        _
          | n == 0 ->
              errAt
                (Span s (s + 2))
                (BadEscape "hexadecimal literal is incomplete")
          | otherwise -> pure acc
    fixedHex _s 0 acc = pure acc
    fixedHex s k acc = do
      mc <- peekCp
      case mc of
        Just c
          | isHex c -> advance >> fixedHex s (k - 1) (acc * 16 + hexVal c)
        _ ->
          errAt
            (Span s (s + 2))
            (BadEscape "hexadecimal literal is incomplete")

isHex :: Word32 -> Bool
isHex c =
  (c >= 48 && c <= 57) || (c >= 65 && c <= 70) || (c >= 97 && c <= 102)

hexVal :: Word32 -> Word32
hexVal c
  | c >= 48 && c <= 57 = c - 48
  | c >= 65 && c <= 70 = c - 55
  | otherwise = c - 87

parseQuoted :: Int -> Flags -> P Ast
parseQuoted _start flags = do
  void advance
  lits <- go
  pure $ case lits of
    [] -> AEmpty
    [x] -> x
    xs -> AConcat xs
  where
    go = do
      mc <- peekCp
      case mc of
        Nothing -> pure []
        Just 92 -> do
          mc2 <- peekCpAt 1
          if mc2 == Just 69
            then advance >> advance >> pure []
            else do
              void advance
              mc3 <- peekCp
              case mc3 of
                Just c -> do
                  void advance
                  rest <- go
                  pure (lit c : rest)
                Nothing -> pure [lit 92]
        Just c -> do
          void advance
          rest <- go
          pure (lit c : rest)
    lit c = ALit c (fCaseInsensitive flags) (fUnicode flags)

-- Character classes

parseClassAtom :: P Ast
parseClassAtom = do
  expr <- parseClass
  flags <- getFlags
  pure (AClass expr (fCaseInsensitive flags) (fUnicode flags))

parseClass :: P ClassExpr
parseClass = do
  start <- getPos
  void advance
  enterDepth
  negated <- advanceIf 94
  expr <- parseClassExpr True
  mc <- peekCp
  case mc of
    Just 93 -> void advance
    _ -> errAt (Span start (start + 1)) UnclosedClass
  exitDepth
  pure (if negated then CENeg expr else expr)

parseClassExpr :: Bool -> P ClassExpr
parseClassExpr isFirst = do
  left <- parseClassUnion isFirst
  go left
  where
    go left = do
      mop <- peekClassOp
      case mop of
        Nothing -> pure left
        Just op -> do
          void advance
          void advance
          right <- parseClassUnion False
          go (applyOp op left right)
    applyOp OpInter = CEInter
    applyOp OpDiff = CEDiff
    applyOp OpSymDiff = CESymDiff

data ClassOp = OpInter | OpDiff | OpSymDiff

peekClassOp :: P (Maybe ClassOp)
peekClassOp = do
  mc <- peekCp
  mc2 <- peekCpAt 1
  pure $ case (mc, mc2) of
    (Just 38, Just 38) -> Just OpInter
    (Just 45, Just 45) -> Just OpDiff
    (Just 126, Just 126) -> Just OpSymDiff
    _ -> Nothing

data ClassItem
  = CISingle !Word32
  | CIExpr !ClassExpr

parseClassUnion :: Bool -> P ClassExpr
parseClassUnion isFirstUnion = do
  items <- go True
  pure $ case items of
    [] -> CERanges emptyRanges
    [x] -> x
    xs -> CEUnion xs
  where
    go isFirstItem = do
      mc <- peekCp
      mop <- peekClassOp
      case mc of
        Nothing -> errHere UnclosedClass
        Just 93
          | isFirstUnion && isFirstItem -> do
              item <- parseClassItem isFirstItem
              rest <- go False
              pure (item : rest)
          | otherwise -> pure []
        Just _
          | not isFirstItem, Just _ <- mop -> pure []
          | otherwise -> do
              item <- parseClassItem isFirstItem
              rest <- go False
              pure (item : rest)

parseClassItem :: Bool -> P ClassExpr
parseClassItem isFirstItem = do
  start <- getPos
  item <- parseClassItemAtom isFirstItem
  case item of
    CISingle lo -> do
      isRange <- peekRangeDash
      if isRange
        then do
          void advance
          hiItem <- parseClassItemAtom False
          case hiItem of
            CISingle hi
              | hi < lo ->
                  errAt
                    (Span start (start + 1))
                    ( InvalidRange
                        "invalid character class range, the start must be <= the end"
                    )
              | otherwise -> pure (CERanges (mkRanges [(lo, hi)]))
            CIExpr _ ->
              errAt
                (Span start (start + 1))
                (InvalidRange "invalid range boundary, must be a literal")
        else pure (CERanges (mkRanges [(lo, lo)]))
    CIExpr expr -> do
      isRange <- peekRangeDash
      if isRange
        then
          errAt
            (Span start (start + 1))
            (InvalidRange "invalid range boundary, must be a literal")
        else pure expr

peekRangeDash :: P Bool
peekRangeDash = do
  mc <- peekCp
  mc2 <- peekCpAt 1
  pure $ case (mc, mc2) of
    (Just 45, Just c) -> c /= 93 && c /= 45
    _ -> False

parseClassItemAtom :: Bool -> P ClassItem
parseClassItemAtom _isFirstItem = do
  mc <- peekCp
  case mc of
    Nothing -> errHere UnclosedClass
    Just 91 -> parseNestedOrPosix
    Just 92 -> parseClassEscape
    Just c -> advance >> pure (CISingle c)

parseNestedOrPosix :: P ClassItem
parseNestedOrPosix = do
  mc2 <- peekCpAt 1
  if mc2 == Just 58
    then parsePosix
    else CIExpr <$> parseClass

parsePosix :: P ClassItem
parsePosix = do
  start <- getPos
  void advance
  void advance
  negated <- advanceIf 94
  name <- go []
  case posixClass name of
    Nothing ->
      errAt
        (Span start (start + 2))
        (BadProperty ("unrecognized POSIX character class: " <> name))
    Just _ -> pure (CIExpr (CEPosix name negated))
  where
    go acc = do
      mc <- peekCp
      mc2 <- peekCpAt 1
      case (mc, mc2) of
        (Just 58, Just 93) -> advance >> advance >> pure (T.pack (reverse acc))
        (Just c, _)
          | isLetter (cpChar c) -> advance >> go (cpChar c : acc)
        _ -> errHere UnclosedClass

parseClassEscape :: P ClassItem
parseClassEscape = do
  start <- getPos
  void advance
  flags <- getFlags
  mc <- peekCp
  case mc of
    Nothing ->
      errAt (Span start (start + 1)) (BadEscape "incomplete escape sequence")
    Just c
      | c `elem` [100, 68, 115, 83, 119, 87] -> do
          void advance
          let kind = cpChar (lowerCp c)
              neg = c `elem` [68, 83, 87]
              expr0 = CERanges (perlRanges kind (fUnicode flags))
          pure (CIExpr (if neg then CENeg expr0 else expr0))
      | c == 112 || c == 80 -> CIExpr <$> parseProperty start (c == 80)
      | c == 78 -> parseNamedCharClass start
      | c == 113 -> parseQuotedStringClass start
      | c == 98 || c == 88 ->
          errAt
            (Span start (start + 2))
            (BadEscape "invalid escape sequence found in character class")
      | c >= 48 && c <= 57 -> do
          void advance
          sp <- spanFrom start
          unsupportedAt
            sp
            ("backreference \\" <> T.singleton (cpChar c))
            "backreferences are not supported: linear-time engines cannot express them"
      | c `elem` [110, 114, 116, 102, 118, 97] ->
          advance >> pure (CISingle (controlCp c))
      | c == 120 || c == 117 || c == 85 ->
          CISingle <$> parseHexEscape start c
      | isAsciiAlnum c -> do
          void advance
          sp <- spanFrom start
          errAt
            sp
            (BadEscape ("unrecognized escape sequence: \\" <> T.singleton (cpChar c)))
      | otherwise -> advance >> pure (CISingle c)

-- | Parse @\\N{...}@ inside a character class: a named
-- character is a single class item; a named sequence is a
-- string alternative.
parseNamedCharClass :: Int -> P ClassItem
parseNamedCharClass start = do
  void advance
  mc <- peekCp
  case mc of
    Just 123 -> do
      void advance
      name <- readUntilCloseBrace start
      case lookupName name of
        [cp] -> pure (CISingle cp)
        [] -> case lookupNamedSequence name of
          Just cps -> do
            sp <- spanFrom start
            pure (CIExpr (CEString cps sp))
          Nothing -> do
            sp <- spanFrom start
            errAt
              sp
              (BadProperty ("unrecognized character name: " <> name))
        _ -> do
          sp <- spanFrom start
          errAt sp (BadProperty ("ambiguous character name: " <> name))
    _ ->
      errAt
        (Span start (start + 2))
        (BadEscape "expected { after \\N")

-- | Parse @\\q{...}@ inside a character class: a literal
-- string alternative (UTS #18 RL2.2). Backslash escapes the
-- next code point literally; hexadecimal escapes are also
-- accepted.
parseQuotedStringClass :: Int -> P ClassItem
parseQuotedStringClass start = do
  void advance
  mc <- peekCp
  case mc of
    Just 123 -> do
      void advance
      cps <- go []
      if null cps
        then
          errAt
            (Span start (start + 2))
            (BadEscape "empty string in \\q{...}")
        else do
          sp <- spanFrom start
          pure (CIExpr (CEString cps sp))
    _ ->
      errAt
        (Span start (start + 2))
        (BadEscape "expected { after \\q")
  where
    go acc = do
      mc <- peekCp
      case mc of
        Nothing ->
          errAt
            (Span start (start + 1))
            (BadEscape "unclosed escape sequence")
        Just 125 -> advance >> pure (reverse acc)
        Just 92 -> do
          void advance
          mc2 <- peekCp
          case mc2 of
            Just c
              | c == 120 || c == 117 || c == 85 -> do
                  cp <- parseHexEscape start c
                  go (cp : acc)
              | otherwise -> advance >> go (c : acc)
            Nothing ->
              errAt
                (Span start (start + 1))
                (BadEscape "unclosed escape sequence")
        Just c -> advance >> go (c : acc)
