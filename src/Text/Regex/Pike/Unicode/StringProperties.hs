-- | String-valued Unicode properties (UTS #18 RL2.7).
--
-- Several UCD properties map a code point to a string rather
-- than a category: case mappings, decomposition mappings,
-- numeric values, and names. This module evaluates those
-- mappings from the generated tables and provides the
-- pattern-matching helpers (globs, name patterns) that
-- property-value matching builds on.
module Text.Regex.Pike.Unicode.StringProperties
  ( stringProperties
  , propStringCps
  , cpsToText
  , textToCps
  , globMatch
  , globMatchLoose
  , namePatternRanges
  , numericValueRanges
  ) where

import Data.Char (toUpper)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Data.Word (Word32)

import Text.Regex.Pike.Unicode.Folding
  ( foldChar
  , fullFold
  , fullLower
  , fullTitle
  , fullUpper
  , simpleLower
  , simpleTitle
  , simpleUpper
  )
import Text.Regex.Pike.Unicode.Names
  ( allExplicitNames
  , allNameAliases
  , hangulNameOf
  )
import Text.Regex.Pike.Unicode.Normalization
  ( decomposeCp
  , normalizeNFC
  , normalizeNFD
  , normalizeNFKC
  , normalizeNFKD
  )
import Text.Regex.Pike.Unicode.Ranges (Ranges, mkRanges, nullRanges)
import Text.Regex.Pike.Unicode.Tables.Decomposition
  ( compatDecompList
  , decompList
  )
import Text.Regex.Pike.Unicode.Tables.Mappings
  ( bidiMirroringGlyphList
  , bidiPairedBracketList
  , numericValueList
  )
import Text.Regex.Pike.Unicode.Tables.Names (computedNameRanges)

-- | Canonical names of the string-valued properties.
stringProperties :: [T.Text]
stringProperties =
  [ "Name"
  , "Name_Alias"
  , "Case_Folding"
  , "Simple_Case_Folding"
  , "Lowercase_Mapping"
  , "Uppercase_Mapping"
  , "Titlecase_Mapping"
  , "Simple_Lowercase_Mapping"
  , "Simple_Uppercase_Mapping"
  , "Simple_Titlecase_Mapping"
  , "Decomposition_Mapping"
  , "Bidi_Mirroring_Glyph"
  , "Bidi_Paired_Bracket"
  , "Numeric_Value"
  , "toNFD"
  , "toNFC"
  , "toNFKD"
  , "toNFKC"
  , "toCasefold"
  , "toLowercase"
  , "toUppercase"
  , "toTitlecase"
  , "toNFKC_Casefold"
  ]

decompImmediate :: Map.Map Word32 [Word32]
decompImmediate = Map.fromList (decompList ++ compatDecompList)

glyphTable :: Map.Map Word32 Word32
glyphTable = Map.fromList bidiMirroringGlyphList

bracketTable :: Map.Map Word32 Word32
bracketTable = Map.fromList bidiPairedBracketList

numericTable :: Map.Map Word32 (Integer, Integer)
numericTable =
  Map.fromList [(cp, (num, den)) | (cp, num, den) <- numericValueList]

-- | The string value of a mapping property for one code
-- point, as a code-point sequence. Properties without a
-- mapping value map the code point to itself.
propStringCps :: T.Text -> Word32 -> [Word32]
propStringCps prop cp = case prop of
  "Case_Folding" -> fullFold cp
  "Simple_Case_Folding" -> [foldChar cp]
  "Lowercase_Mapping" -> fullLower cp
  "Uppercase_Mapping" -> fullUpper cp
  "Titlecase_Mapping" -> fullTitle cp
  "Simple_Lowercase_Mapping" -> [simpleLower cp]
  "Simple_Uppercase_Mapping" -> [simpleUpper cp]
  "Simple_Titlecase_Mapping" -> [simpleTitle cp]
  "Decomposition_Mapping" -> decompositionMappingOf cp
  "Bidi_Mirroring_Glyph" -> [Map.findWithDefault cp cp glyphTable]
  "Bidi_Paired_Bracket" -> [Map.findWithDefault cp cp bracketTable]
  "toNFD" -> normalizeNFD [cp]
  "toNFC" -> normalizeNFC [cp]
  "toNFKD" -> normalizeNFKD [cp]
  "toNFKC" -> normalizeNFKC [cp]
  "toCasefold" -> fullFold cp
  "toLowercase" -> fullLower cp
  "toUppercase" -> fullUpper cp
  "toTitlecase" -> fullTitle cp
  "toNFKC_Casefold" ->
    normalizeNFKC (concatMap fullFold (normalizeNFKC [cp]))
  _ -> [cp]

decompositionMappingOf :: Word32 -> [Word32]
decompositionMappingOf cp = case Map.lookup cp decompImmediate of
  Just parts -> parts
  Nothing -> decomposeCp cp

-- | Code points as text.
cpsToText :: [Word32] -> T.Text
cpsToText = T.pack . map (toEnum . fromIntegral)

-- | Text as code points.
textToCps :: T.Text -> [Word32]
textToCps = map (fromIntegral . fromEnum) . T.unpack

-- | Glob matching with @*@ as the only wildcard. Matching is
-- case-, space-, hyphen-, and underscore-significant; use
-- 'globMatchLoose' for UAX #44 loose matching.
globMatch :: T.Text -> T.Text -> Bool
globMatch pat text = go (T.unpack pat) (T.unpack text)
  where
    go [] [] = True
    go ('*' : ps) ts = any (\k -> go ps (drop k ts)) [0 .. length ts]
    go (p : ps) (t : ts) = p == t && go ps ts
    go _ _ = False

-- | Glob matching under loose normalization (case, '-',
-- '_', and spaces ignored on both sides).
globMatchLoose :: T.Text -> T.Text -> Bool
globMatchLoose g name = globMatch (looseNormalize g) (looseNormalize name)
  where
    looseNormalize =
      T.map toLower' . T.filter (\c -> c /= '-' && c /= '_' && c /= ' ')
    toLower' c
      | c >= 'A' && c <= 'Z' = toEnum (fromEnum c + 32)
      | otherwise = c

-- | Code points whose name or alias satisfies the predicate.
-- Computed names (Hangul syllables, ideographs) are
-- generated on demand. 'Nothing' when nothing matches.
namePatternRanges :: (T.Text -> Bool) -> Maybe Ranges
namePatternRanges predicate =
  let explicit = [cp | (cp, name) <- allExplicitNames, predicate name]
      aliases = [cp | (cp, name) <- allNameAliases, predicate name]
      hangul =
        [ cp
        | cp <- [0xAC00 .. 0xAC00 + 19 * 21 * 28 - 1]
        , Just name <- [hangulNameOf cp]
        , predicate name
        ]
      computed =
        [ cp
        | (lo, hi, prefix) <- computedNameRanges
        , cp <- [lo .. hi]
        , predicate (prefix <> hexText cp)
        ]
      matched =
        mkRanges [(cp, cp) | cp <- explicit ++ aliases ++ hangul ++ computed]
   in if nullRanges matched then Nothing else Just matched
  where
    hexText c =
      let h = map toUpper (showHex' c)
       in T.pack (replicate (max 0 (4 - length h)) '0' ++ h)
    showHex' c = go c []
      where
        go 0 acc = if null acc then "0" else acc
        go x acc = go (x `div` 16) (digit (x `mod` 16) : acc)
        digit d
          | d < 10 = toEnum (fromEnum '0' + fromIntegral d)
          | otherwise = toEnum (fromEnum 'a' + fromIntegral d - 10)

-- | Code points with the given numeric value, written as an
-- integer, decimal, or fraction (@1/2@). 'Nothing' when the
-- value does not parse or no code point has it.
numericValueRanges :: T.Text -> Maybe Ranges
numericValueRanges v = do
  (num, den) <- parseRational (T.strip v)
  let matched =
        [ (cp, cp)
        | (cp, (n, d)) <- Map.toList numericTable
        , n * den == num * d
        ]
  if null matched then Nothing else Just (mkRanges matched)

parseRational :: T.Text -> Maybe (Integer, Integer)
parseRational t =
  case T.splitOn "/" t of
    [a, b] -> do
      x <- parseIntText a
      y <- parseIntText b
      if y == 0 then Nothing else Just (x, y)
    [a] -> case T.splitOn "." a of
      [whole] -> do
        x <- parseIntText whole
        Just (x, 1)
      [whole, frac]
        | not (T.null frac) && T.all isDigit frac -> do
            x <- parseIntText whole
            let scale = 10 ^ T.length frac
                f = read (T.unpack frac) :: Integer
            Just (x * scale + (if x < 0 then negate f else f), scale)
      _ -> Nothing
    _ -> Nothing
  where
    isDigit c = c >= '0' && c <= '9'

parseIntText :: T.Text -> Maybe Integer
parseIntText t = case reads (T.unpack t) of
  [(n, "")] -> Just n
  _ -> Nothing
