-- | Unicode property resolution for @\\p{...}@ (UTS #18
-- RL1.2, RL2.5, RL2.6, RL2.7).
--
-- A property specification is either a bare value (general
-- category, script, binary property, block, or compatibility
-- name) or @key=value@ \/ @key!=value@ \/ @key:value@ with any
-- UCD property alias as key. Values match loosely (case, '-',
-- '_', and spaces ignored) and may be a plain value, a glob
-- with @*@ wildcards, a @/regex/@ pattern matched against
-- property value strings, or an @@property@@ comparison.
-- Plain @Age@ values keep the Rust-compatible "assigned at or
-- before" reading; pattern values match the exact age.
--
-- String-valued properties (case mappings, names, numeric
-- values) are evaluated in
-- "Text.Regex.Pike.Unicode.StringProperties"; POSIX and Perl
-- classes live in "Text.Regex.Pike.Unicode.Posix".
module Text.Regex.Pike.Unicode.Properties
  ( lookupProperty
  , lookupPropertyWith
  , propertySpecKnown
  , propertyRegexValues
  , looseNormalize
  , cccValueRanges
  ) where

import Data.Char (toLower)
import Data.List (find)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Data.Word (Word32)

import Text.Regex.Pike.Unicode.Names (lookupName, nameOfCp)
import Text.Regex.Pike.Unicode.Tables.Decomposition (cccList)
import Text.Regex.Pike.Unicode.Posix (posixClassUnicode)
import Text.Regex.Pike.Unicode.Ranges
  ( Ranges
  , complementRanges
  , maxCp
  , memberRanges
  , emptyRanges
  , mkRanges
  )
import Text.Regex.Pike.Unicode.StringProperties
  ( cpsToText
  , globMatch
  , globMatchLoose
  , namePatternRanges
  , numericValueRanges
  , propStringCps
  , stringProperties
  , textToCps
  )
import Text.Regex.Pike.Unicode.Tables.Core (gcTables)
import Text.Regex.Pike.Unicode.Tables.Mappings (numericValueStringList)
import Text.Regex.Pike.Unicode.Tables.Properties
  ( binaryProperties
  , enumeratedProperties
  , propertyAliases
  , propertyValueAliases
  )

-- | Loose-matching normalization: lowercase, with '-', '_',
-- and spaces removed.
looseNormalize :: T.Text -> T.Text
looseNormalize =
  T.map toLower . T.filter (\c -> c /= '-' && c /= '_' && c /= ' ')

-- ---------------------------------------------------------------- tables

enumMap :: Map.Map T.Text [(T.Text, Ranges)]
enumMap =
  Map.fromList
    [ (prop, [(v, mkRanges rs) | (v, rs) <- vals])
    | (prop, vals) <- enumeratedProperties
    ]

binaryMap :: Map.Map T.Text Ranges
binaryMap =
  Map.fromList [(k, mkRanges rs) | (k, rs) <- binaryProperties]

-- Loose property alias -> canonical property name.
propAliasMap :: Map.Map T.Text T.Text
propAliasMap =
  Map.fromList
    ( [(looseNormalize k, v) | (k, v) <- propertyAliases]
        ++ [ ("name", "Name")
           , ("na", "Name")
           , ("namealias", "Name_Alias")
           , ("casefolding", "Case_Folding")
           , ("simplecasefolding", "Simple_Case_Folding")
           , ("lowercasemapping", "Lowercase_Mapping")
           , ("uppercasemapping", "Uppercase_Mapping")
           , ("titlecasemapping", "Titlecase_Mapping")
           , ("simplelowercasemapping", "Simple_Lowercase_Mapping")
           , ("simpleuppercasemapping", "Simple_Uppercase_Mapping")
           , ("simpletitlecasemapping", "Simple_Titlecase_Mapping")
           , ("decompositionmapping", "Decomposition_Mapping")
           , ("bidimirroringglyph", "Bidi_Mirroring_Glyph")
           , ("bidipairedBracket", "Bidi_Paired_Bracket")
           , ("numericvalue", "Numeric_Value")
           , ("tonfd", "toNFD")
           , ("tonfc", "toNFC")
           , ("tonfkd", "toNFKD")
           , ("tonfkc", "toNFKC")
           , ("tocasefold", "toCasefold")
           , ("tolowercase", "toLowercase")
           , ("touppercase", "toUppercase")
           , ("totitlecase", "toTitlecase")
           , ("tonfkccasefold", "toNFKC_Casefold")
           ]
    )

-- Loose value alias -> canonical value, per canonical property.
valueAliasMap :: Map.Map T.Text (Map.Map T.Text T.Text)
valueAliasMap =
  Map.fromList
    [ ( prop
      , Map.fromList
          ( [(looseNormalize k, v) | (k, v) <- m]
              ++ [(looseNormalize v, v) | (_, v) <- m]
          )
      )
    | (prop, m) <- propertyValueAliases
    ]

numericStringTable :: Map.Map Word32 T.Text
numericStringTable = Map.fromList numericValueStringList

-- ---------------------------------------------------------------- spec parsing

data ValueForm
  = PlainValue !T.Text
  | GlobValue !T.Text
  | RegexValue !T.Text
  | CompareValue !T.Text

data Spec = Spec
  { specKey :: !(Maybe T.Text)
  , specNegated :: !Bool
  , specValue :: !ValueForm
  }

parseSpec :: T.Text -> Spec
parseSpec raw =
  case findOperator raw of
    Just (key, negated, value) ->
      Spec (Just key) negated (valueForm value)
    Nothing -> Spec Nothing False (valueForm raw)
  where
    valueForm v
      | T.length v >= 2 && T.head v == '/' && T.last v == '/' =
          RegexValue (T.init (T.tail v))
      | T.length v >= 2 && T.head v == '@' && T.last v == '@' =
          CompareValue (T.init (T.tail v))
      | T.any (== '*') v = GlobValue v
      | otherwise = PlainValue v

-- Find the first '=', '!=', or ':' operator. The ':' form is
-- only an operator when no '=' appears (Rust compatibility).
findOperator :: T.Text -> Maybe (T.Text, Bool, T.Text)
findOperator raw =
  case T.breakOn "!=" raw of
    (k, rest)
      | not (T.null rest) && not (T.null k) ->
          Just (k, True, T.drop 2 rest)
    _ -> case T.break (== '=') raw of
      (k, rest)
        | not (T.null rest) && not (T.null k) ->
            Just (k, False, T.drop 1 rest)
      _ -> case T.break (== ':') raw of
        (k, rest)
          | not (T.null rest) && not (T.null k) ->
              Just (k, False, T.drop 1 rest)
        _ -> Nothing

-- | The regex patterns appearing as values in a property
-- specification (at most one). The compiler compiles these
-- before resolving the property, so that invalid value
-- regexes are reported at the property's span.
propertyRegexValues :: T.Text -> [T.Text]
propertyRegexValues raw = case specValue (parseSpec raw) of
  RegexValue r -> [r]
  _ -> []

-- | Whether a property specification names a known property
-- and value, ignoring whether any value regex compiles or
-- matches. The parser uses this to reject misspelled
-- properties early; value-regex validity is checked by the
-- compiler, which owns regex compilation.
propertySpecKnown :: T.Text -> Bool
propertySpecKnown raw =
  case lookupPropertyWith (\_ _ -> True) raw of
    Just _ -> True
    Nothing -> False

-- ---------------------------------------------------------------- lookup

-- | Resolve a property specification without regex-value
-- support (regex values resolve to 'Nothing').
lookupProperty :: T.Text -> Maybe Ranges
lookupProperty = lookupPropertyWith (\_ _ -> False)

-- | Resolve a property specification. The matcher compiles a
-- value regex and tests it against a value string with search
-- semantics; it returns 'False' for invalid regexes.
lookupPropertyWith
  :: (T.Text -> T.Text -> Bool) -> T.Text -> Maybe Ranges
lookupPropertyWith matchRegex raw = do
  let spec = parseSpec raw
  ranges <- case specKey spec of
    Nothing -> bareLookup matchRegex (specValue spec)
    Just key -> keyLookup matchRegex key (specValue spec)
  pure (if specNegated spec then complementRanges ranges else ranges)

bareLookup :: (T.Text -> T.Text -> Bool) -> ValueForm -> Maybe Ranges
bareLookup _matchRegex form = case form of
  PlainValue v -> barePlain v
  GlobValue g ->
    -- A bare glob matches general-category, script, and block
    -- value names.
    let matched =
          [ rs
          | prop <- ["General_Category", "Script", "Block"]
          , (value, rs) <- enumValues prop
          , globMatch (looseNormalize g) (looseNormalize value)
          ]
     in if null matched then Nothing else Just (mconcat matched)
  RegexValue _ -> Nothing
  CompareValue _ -> Nothing

barePlain :: T.Text -> Maybe Ranges
barePlain v =
  let n = looseNormalize v
   in case n of
        "any" -> Just (mkRanges [(0, 0xD7FF), (0xE000, maxCp)])
        "ascii" -> Just (mkRanges [(0, 127)])
        "assigned" -> complementRanges <$> gcValueRanges "Cn"
        _ ->
          gcGroupRanges n
            `orElse` enumValueRanges "General_Category" v
            `orElse` enumValueRanges "Script" v
            `orElse` Map.lookup (canonicalBinaryName n) binaryMap
            `orElse` enumValueRanges "Block" v
            `orElse` inBlockRanges v
            `orElse` posixClassUnicode v
  where
    orElse (Just x) _ = Just x
    orElse Nothing y = y

-- The @In@ prefix names a block: @\\p{InBasic_Latin}@.
inBlockRanges :: T.Text -> Maybe Ranges
inBlockRanges v =
  let n = looseNormalize v
   in if "in" `T.isPrefixOf` n && T.length n > 2
        then enumValueRanges "Block" (T.drop 2 n)
        else Nothing

canonicalBinaryName :: T.Text -> T.Text
canonicalBinaryName n =
  case find (\name -> looseNormalize name == n) (Map.keys binaryMap) of
    Just name -> name
    Nothing -> n

gcValueRanges :: T.Text -> Maybe Ranges
gcValueRanges short = mkRanges <$> lookup short gcTables

-- One-letter general category groups (L, M, N, P, S, Z, C) and
-- their long names (Letter, Mark, ...).
gcGroupRanges :: T.Text -> Maybe Ranges
gcGroupRanges n =
  case find (\(letter, long) -> n == letter || n == long) groups of
    Just (letter, _) ->
      Just
        ( mkRanges
            ( concat
                [ rs
                | (code, rs) <- gcTables
                , T.take 1 (looseNormalize code) == letter
                ]
            )
        )
    Nothing -> Nothing
  where
    groups =
      [ ("l", "letter")
      , ("m", "mark")
      , ("n", "number")
      , ("p", "punctuation")
      , ("s", "symbol")
      , ("z", "separator")
      , ("c", "other")
      ]

enumValues :: T.Text -> [(T.Text, Ranges)]
enumValues prop = Map.findWithDefault [] prop enumMap

enumValueRanges :: T.Text -> T.Text -> Maybe Ranges
enumValueRanges prop v =
  snd
    <$> find
      (\(name, _) -> looseNormalize name == target)
      (enumValues prop)
  where
    -- The alias map resolves short forms (Grek, ASCII); the
    -- final match is loose, so value spellings that differ
    -- only in separators (Basic_Latin vs Basic Latin) and
    -- properties whose alias table is empty
    -- (Script_Extensions reuses the Script values) still
    -- resolve.
    target = case Map.lookup prop valueAliasMap >>= Map.lookup (looseNormalize v) of
      Just canonical -> looseNormalize canonical
      Nothing -> looseNormalize v

keyLookup
  :: (T.Text -> T.Text -> Bool) -> T.Text -> ValueForm -> Maybe Ranges
keyLookup matchRegex key form = do
  prop <- Map.lookup (looseNormalize key) propAliasMap
  if prop `elem` stringProperties
    then stringPropertyLookup matchRegex prop form
    else
      if Map.member prop enumMap
        then enumPropertyLookup matchRegex prop form
        else binaryPropertyLookup prop form

enumPropertyLookup
  :: (T.Text -> T.Text -> Bool) -> T.Text -> ValueForm -> Maybe Ranges
enumPropertyLookup matchRegex prop form = case form of
  PlainValue v
    | prop == "Age" -> ageAtMost v
    | prop == "Canonical_Combining_Class" ->
        case parseInt v of
          Just n -> cccValueRanges n
          Nothing -> enumValueRanges prop v
    | prop == "General_Category" ->
        gcGroupRanges (looseNormalize v) `orElse` enumValueRanges prop v
    | otherwise -> enumValueRanges prop v
  GlobValue g ->
    let matched =
          [ rs
          | (value, rs) <- enumValues prop
          , globMatch (looseNormalize g) (looseNormalize value)
          ]
     in if null matched then Nothing else Just (mconcat matched)
  RegexValue r ->
    let matched =
          [ rs
          | (value, rs) <- enumValues prop
          , matchRegex r value
          ]
     in if null matched then Nothing else Just (mconcat matched)
  CompareValue other -> compareLookup matchRegex prop other
  where
    orElse (Just x) _ = Just x
    orElse Nothing y = y

-- Ranges of the code points whose canonical combining
-- class is the given value, derived from the CCC table
-- entries (ascending) rather than by testing every code
-- point: the zero class is the gaps between the nonzero
-- entries.
cccValueRanges :: Int -> Maybe Ranges
cccValueRanges n
  | n < 0 = Nothing
  | n == 0 = Just (mkRanges (gaps 0 cccList))
  | otherwise =
      case [(cp, cp) | (cp, v) <- cccList, v == fromIntegral n] of
        [] -> Nothing
        matched -> Just (mkRanges matched)
  where
    gaps nxt [] = [(nxt, maxCp) | nxt <= maxCp]
    gaps nxt ((cp, _) : rest)
      | cp > nxt = (nxt, cp - 1) : gaps (cp + 1) rest
      | otherwise = gaps (max nxt (cp + 1)) rest

ageAtMost :: T.Text -> Maybe Ranges
ageAtMost v =
  let versions = map fst (enumValues "Age")
   in if looseNormalize v `elem` map looseNormalize versions
        then
          Just
            ( mconcat
                [ rs
                | (ver, rs) <- enumValues "Age"
                , versionLe (T.unpack ver) (T.unpack (T.strip v))
                ]
            )
        else Nothing

versionLe :: String -> String -> Bool
versionLe a b = parseVer a <= parseVer b
  where
    parseVer s = map readInt (splitOn '.' s)
    readInt x = case reads x of
      [(n, "")] -> n :: Int
      _ -> 0
    splitOn c s = case break (== c) s of
      (x, _ : rest) -> x : splitOn c rest
      (x, []) -> [x]

binaryPropertyLookup :: T.Text -> ValueForm -> Maybe Ranges
binaryPropertyLookup prop form = do
  rs <- Map.lookup prop binaryMap
  case form of
    PlainValue v -> case looseNormalize v of
      "y" -> Just rs
      "yes" -> Just rs
      "true" -> Just rs
      "t" -> Just rs
      "n" -> Just (complementRanges rs)
      "no" -> Just (complementRanges rs)
      "false" -> Just (complementRanges rs)
      "f" -> Just (complementRanges rs)
      _ -> Nothing
    _ -> Nothing

parseInt :: T.Text -> Maybe Int
parseInt t = case reads (T.unpack (T.strip t)) of
  [(n, "")] -> Just n
  _ -> Nothing

-- ---------------------------------------------------------------- string properties

-- The string value of a property for one code point, for
-- regex and comparison matching. Enumerated and binary
-- properties report their canonical value names.
propStringText :: T.Text -> Word32 -> T.Text
propStringText prop cp
  | prop == "Name" = maybe "" id (nameOfCp cp)
  | prop == "Numeric_Value" = Map.findWithDefault "" cp numericStringTable
  | Map.member prop enumMap = enumStringValue prop cp
  | Map.member prop binaryMap =
      if memberRanges (Map.findWithDefault emptyRanges prop binaryMap) cp
        then "Y"
        else "N"
  | otherwise = cpsToText (propStringCps prop cp)

enumStringValue :: T.Text -> Word32 -> T.Text
enumStringValue prop cp =
  case [value | (value, rs) <- enumValues prop, memberRanges rs cp] of
    (v : _) -> v
    [] -> ""

stringPropertyLookup
  :: (T.Text -> T.Text -> Bool) -> T.Text -> ValueForm -> Maybe Ranges
stringPropertyLookup matchRegex prop form = case form of
  PlainValue v
    | prop == "Name" || prop == "Name_Alias" ->
        case lookupName v of
          [] -> Nothing
          cps -> Just (mkRanges [(cp, cp) | cp <- cps])
    | prop == "Numeric_Value" -> numericValueRanges v
    | otherwise ->
        let target = textToCps v
            matched =
              [ (cp, cp)
              | cp <- [0 .. maxCp]
              , propStringCps prop cp == target
              ]
         in if null matched then Nothing else Just (mkRanges matched)
  GlobValue g
    | prop == "Name" || prop == "Name_Alias" ->
        namePatternRanges (globMatchLoose g)
    | otherwise ->
        let matched =
              [ (cp, cp)
              | cp <- [0 .. maxCp]
              , globMatch g (propStringText prop cp)
              ]
         in if null matched then Nothing else Just (mkRanges matched)
  RegexValue r
    | prop == "Name" || prop == "Name_Alias" ->
        namePatternRanges (matchRegex r)
    | otherwise ->
        let matched =
              [ (cp, cp)
              | cp <- [0 .. maxCp]
              , matchRegex r (propStringText prop cp)
              ]
         in if null matched then Nothing else Just (mkRanges matched)
  CompareValue other -> compareLookup matchRegex prop other

compareLookup
  :: (T.Text -> T.Text -> Bool) -> T.Text -> T.Text -> Maybe Ranges
compareLookup _matchRegex prop other =
  let otherKey = looseNormalize other
   in if otherKey == "identity" || otherKey == "cp"
        then
          Just
            ( mkRanges
                [ (cp, cp)
                | cp <- [0 .. maxCp]
                , propStringText prop cp == cpsToText [cp]
                ]
            )
        else do
          otherProp <- Map.lookup otherKey propAliasMap
          Just
            ( mkRanges
                [ (cp, cp)
                | cp <- [0 .. maxCp]
                , propStringText prop cp == propStringText otherProp cp
                ]
            )
