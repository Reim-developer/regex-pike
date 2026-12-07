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
  , normalizeRepetitions
  , astSize
  , largestRepeatSpan
  , nullable
  , anchoredAst
  , exactLiteral
  , literalPrefixes
  , firstBytes
  ) where

import qualified Data.ByteString as BS
import qualified Data.Text as T
import Data.Word (Word32, Word8)

import Text.Regex.Pike.Error (Span (..))
import Text.Regex.Pike.Unicode
  ( Ranges
  , foldClose
  , foldCloseAscii
  , foldOrbit
  , intersectRanges
  )
import Text.Regex.Pike.Utf8 (encodeCp)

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

data Greed = Greedy | Lazy
  deriving (Eq, Show)

-- | Zero-width assertions. The boolean payloads are the CRLF mode
-- for line assertions and the Unicode mode for word assertions.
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
  deriving (Eq, Show)

-- | Character-class expressions. Set operations are resolved to
-- ranges by the compiler.
data ClassExpr
  = CERanges !Ranges
  | CEUnion ![ClassExpr]
  | CEInter !ClassExpr !ClassExpr
  | CEDiff !ClassExpr !ClassExpr
  | CESymDiff !ClassExpr !ClassExpr
  | CENeg !ClassExpr
  | CEProperty !T.Text
  | CEPosix !T.Text !Bool
  deriving (Eq, Ord, Show)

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

-- | Estimated instruction count, saturated at @cap + 1@.
astSize :: Int -> Ast -> Int
astSize cap = go
  where
    sat = cap + 1
    add a b = min sat (a + b)
    mul a b
      | a == 0 || b == 0 = 0
      | a > sat `div` b = sat
      | otherwise = min sat (a * b)
    go AEmpty = 0
    go (ALit _ _ _) = 1
    go (AAny _ _) = 1
    go (AClass _ _ _) = 1
    go (AAssert _) = 1
    go (ACapture _ _ e) = add 2 (go e)
    go (AConcat es) = foldl add 0 (map go es)
    go (AAlt es) =
      add (foldl add 0 (map go es)) (2 * max 0 (length es - 1))
    go (ARepeat e n mx _ _) =
      let s = go e
       in case mx of
            Nothing -> add (mul s n) (add s 1)
            Just m -> add (mul s n) (mul (add s 1) (m - n))

-- | Span of the repetition contributing the largest estimated size.
largestRepeatSpan :: Int -> Ast -> Maybe Span
largestRepeatSpan cap ast =
  case candidates of
    [] -> Nothing
    _ -> Just (snd (maximum candidates))
  where
    candidates = collect ast
    collect (ARepeat e _ _ _ sp) =
      (astSize cap (ARepeat e 0 Nothing Greedy sp), sp) : collect e
    collect (AConcat es) = concatMap collect es
    collect (AAlt es) = concatMap collect es
    collect (ACapture _ _ e) = collect e
    collect _ = []

-- | Whether the pattern can match the empty string.
nullable :: Ast -> Bool
nullable AEmpty = True
nullable (ALit _ _ _) = False
nullable (AAny _ _) = False
nullable (AClass _ _ _) = False
nullable (AAssert _) = True
nullable (ACapture _ _ e) = nullable e
nullable (AConcat es) = all nullable es
nullable (AAlt es) = any nullable es
nullable (ARepeat e n _ _ _) = n == 0 || nullable e

-- | Whether every match must start at the beginning of the text.
anchoredAst :: Ast -> Bool
anchoredAst (AAssert AStartText) = True
anchoredAst (ACapture _ _ e) = anchoredAst e
anchoredAst (AConcat (e : _)) = anchoredAst e
anchoredAst (AConcat []) = False
anchoredAst (AAlt es) = not (null es) && all anchoredAst es
anchoredAst (ARepeat e n _ _ _) = n >= 1 && anchoredAst e
anchoredAst _ = False

-- | The single string matched by the pattern, when there is one.
exactLiteral :: Ast -> Maybe BS.ByteString
exactLiteral AEmpty = Just BS.empty
exactLiteral (ALit c False _) = Just (encodeCp c)
exactLiteral (ALit _ True _) = Nothing
exactLiteral (AAssert _) = Just BS.empty
exactLiteral (ACapture _ _ e) = exactLiteral e
exactLiteral (AConcat es) = BS.concat <$> traverse exactLiteral es
exactLiteral (AAlt [e]) = exactLiteral e
exactLiteral (AAlt es) =
  case traverse exactLiteral es of
    Just (x : xs) | all (== x) xs -> Just x
    _ -> Nothing
exactLiteral (ARepeat e n (Just m) _ _)
  | n == m = BS.concat . replicate n <$> exactLiteral e
exactLiteral _ = Nothing

-- | Exact literal prefixes: every match begins with one of the
-- returned byte strings. 'Nothing' when no usable prefix exists.
-- Prefixes are truncated to 32 bytes; truncation preserves the
-- prefix property.
literalPrefixes :: Ast -> Maybe [BS.ByteString]
literalPrefixes ast
  | nullable ast = Nothing
  | otherwise =
      case prefixesOf ast of
        Just ps ->
          let ps' = filter (not . BS.null) (map (BS.take 32) ps)
           in if null ps' || length ps' > 64 then Nothing else Just ps'
        Nothing -> Nothing

prefixesOf :: Ast -> Maybe [BS.ByteString]
prefixesOf (ALit c ci uni)
  | ci && uni = Just (map encodeCp (foldOrbit c))
  | ci = Just (map encodeCp (asciiOrbit c))
  | otherwise = Just [encodeCp c]
prefixesOf (ACapture _ _ e) = prefixesOf e
prefixesOf (AAssert _) = Just [BS.empty]
prefixesOf AEmpty = Just [BS.empty]
prefixesOf (AConcat es) = concatPrefixes [BS.empty] es
prefixesOf (AAlt es) = do
  pss <- traverse prefixesOf es
  let ps = concat pss
  if length ps > 64
    then case commonPrefix ps of
      Just p | not (BS.null p) -> Just [p]
      _ -> Nothing
    else Just ps
prefixesOf (ARepeat e n _ _ _)
  | n >= 1 = prefixesOf e
  | otherwise = Nothing
prefixesOf _ = Nothing

concatPrefixes :: [BS.ByteString] -> [Ast] -> Maybe [BS.ByteString]
concatPrefixes acc [] = Just acc
concatPrefixes acc (e : es) =
  case exactLiteral e of
    Just bs -> concatPrefixes (map (<> bs) acc) es
    Nothing ->
      case prefixesOf e of
        Just ps ->
          let extended = [a <> p | a <- acc, p <- ps]
           in if nullable e
                then do
                  rest <- concatPrefixes acc es
                  Just (extended ++ rest)
                else Just extended
        Nothing -> Nothing

commonPrefix :: [BS.ByteString] -> Maybe BS.ByteString
commonPrefix [] = Nothing
commonPrefix (p : ps) = Just (foldl common p ps)
  where
    common a b =
      BS.pack (map fst (takeWhile (uncurry (==)) (BS.zip a b)))

asciiOrbit :: Word32 -> [Word32]
asciiOrbit c
  | c >= 65 && c <= 90 = [c, c + 32]
  | c >= 97 && c <= 122 = [c, c - 32]
  | otherwise = [c]

-- | First bytes of a match: every match begins with a byte in the
-- returned set. Empty when no usable set exists (including
-- nullable patterns). Sets larger than 24 bytes are not usable.
firstBytes :: Ast -> [Word8]
firstBytes ast
  | nullable ast = []
  | otherwise = case firstByteSet ast of
      Just bs | length bs <= 24 && not (null bs) -> bs
      _ -> []

firstByteSet :: Ast -> Maybe [Word8]
firstByteSet (ALit c ci uni)
  | ci && uni = Just (firstBytesOfCps (foldOrbit c))
  | ci = Just (firstBytesOfCps (asciiOrbit c))
  | otherwise = Just (firstBytesOfCps [c])
firstByteSet (ACapture _ _ e) = firstByteSet e
firstByteSet (AAssert _) = Just []
firstByteSet AEmpty = Just []
firstByteSet (AConcat es) = go es
  where
    go [] = Just []
    go (e : rest) = do
      bs <- firstByteSet e
      if nullable e
        then do
          bs' <- go rest
          Just (unionBytes bs bs')
        else Just bs
firstByteSet (AAlt es) = do
  bss <- traverse firstByteSet es
  Just (foldl unionBytes [] bss)
firstByteSet (ARepeat e _ _ _ _) =
  -- A match through a repetition may begin with the body's
  -- first byte at any minimum count; when the minimum is 0
  -- the repetition is nullable and the enclosing concat
  -- unions in what follows.
  firstByteSet e
firstByteSet (AClass expr ci uni) =
  case classRangesApprox expr uni of
    Just rs ->
      Just
        ( firstBytesOfRanges
            ( if ci
                then if uni then foldClose rs else foldCloseAscii rs
                else rs
            )
        )
    Nothing -> Nothing
firstByteSet (AAny _ _) = Nothing

unionBytes :: [Word8] -> [Word8] -> [Word8]
unionBytes a b = a ++ [x | x <- b, x `notElem` a]

firstBytesOfCps :: [Word32] -> [Word8]
firstBytesOfCps = foldl unionBytes [] . map firstByteOfCp
  where
    firstByteOfCp c =
      maybe [] (\(b, _) -> [b]) (BS.uncons (encodeCp c))

firstBytesOfRanges :: Ranges -> [Word8]
firstBytesOfRanges rs =
  [ b
  | b <- [0 .. 255]
  , not (null (intersectRanges rs (cpIntervalForFirstByte b)))
  ]

-- | Code-point interval whose UTF-8 encodings begin with the byte.
cpIntervalForFirstByte :: Word8 -> Ranges
cpIntervalForFirstByte b
  | b < 0x80 = [(fromIntegral b, fromIntegral b)]
  | b < 0xC0 = []
  | b < 0xE0 =
      let lo = (fromIntegral (b - 0xC0) :: Word32) * 64
       in [(max 0x80 lo, lo + 63)]
  | b < 0xF0 =
      let lo = (fromIntegral (b - 0xE0) :: Word32) * 4096
       in [(max 0x800 lo, lo + 4095)]
  | b < 0xF5 =
      let lo = (fromIntegral (b - 0xF0) :: Word32) * 262144
       in [(max 0x10000 lo, min 0x10FFFF (lo + 262143))]
  | otherwise = []

-- | Range approximation for first-byte computation: properties are
-- resolved exactly; this is exact resolution, named for its use.
classRangesApprox :: ClassExpr -> Bool -> Maybe Ranges
classRangesApprox (CERanges rs) _ = Just rs
classRangesApprox (CEUnion es) uni =
  concat <$> traverse (\e -> classRangesApprox e uni) es
classRangesApprox _ _ = Nothing
