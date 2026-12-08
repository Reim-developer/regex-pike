-- | Character name lookup (UTS #18 RL2.5).
--
-- Names come from the UCD Name and Name_Alias properties, from
-- algorithmic name computation (Hangul syllables, CJK and
-- Tangut ideographs), and from UAX #44 code point label tags
-- (@control-0007@, @private-use-E000@, @noncharacter-FDD0@).
-- Matching follows the UAX #44 loose rules: case, spaces, and
-- hyphens are ignored, except that hyphen placement decides
-- the six name pairs that differ only by a hyphen (for example
-- TIBETAN LETTER A vs TIBETAN LETTER -A).
module Text.Regex.Pike.Unicode.Names
  ( lookupName
  , lookupNamedSequence
  , nameOfCp
  , hangulNameOf
  , looseNameKey
  , allExplicitNames
  , allNameAliases
  ) where

import Data.Char (toUpper)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Data.Word (Word32)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as VU
import Numeric (showHex)

import Text.Regex.Pike.Unicode.Tables.Names
  ( computedNameRanges
  , cpNameBlob
  , cpNameCps
  , cpNameOffsets
  , hyphenKeyBlob
  , hyphenKeyCps
  , hyphenKeyOffsets
  , nameAliasList
  , nameKeyBlob
  , nameKeyCps
  , nameKeyOffsets
  , namedSequences
  )

-- | The UAX #44 loose-matching key of a name: uppercased, with
-- spaces, hyphens, and underscores removed.
looseNameKey :: T.Text -> T.Text
looseNameKey =
  T.filter (\c -> c /= ' ' && c /= '-' && c /= '_') . T.map toUpper

-- Key retaining hyphens, for the hyphen-sensitive pairs.
hyphenNameKey :: T.Text -> T.Text
hyphenNameKey =
  T.filter (\c -> c /= ' ' && c /= '_') . T.map toUpper

-- Packed sorted-key index: binary search over the offsets.
data KeyIndex = KeyIndex
  { kiBlob :: !T.Text
  , kiOffsets :: !(VU.Vector Int)
  , kiCps :: !(VU.Vector Word32)
  }

keyAt :: KeyIndex -> Int -> T.Text
keyAt ki i =
  let start = VU.unsafeIndex (kiOffsets ki) i
      end = VU.unsafeIndex (kiOffsets ki) (i + 1)
   in T.take (end - start) (T.drop start (kiBlob ki))

lookupKey :: KeyIndex -> T.Text -> [Word32]
lookupKey ki key = collect (lowerBound 0 (VU.length (kiCps ki)))
  where
    lowerBound lo hi
      | lo >= hi = lo
      | otherwise =
          let mid = (lo + hi) `div` 2
           in if keyAt ki mid < key
                then lowerBound (mid + 1) hi
                else lowerBound lo mid
    collect i
      | i < VU.length (kiCps ki) && keyAt ki i == key =
          VU.unsafeIndex (kiCps ki) i : collect (i + 1)
      | otherwise = []

nameIndex :: KeyIndex
nameIndex =
  KeyIndex
    nameKeyBlob
    (VU.fromList nameKeyOffsets)
    (VU.fromList nameKeyCps)

hyphenIndex :: KeyIndex
hyphenIndex =
  KeyIndex
    hyphenKeyBlob
    (VU.fromList hyphenKeyOffsets)
    (VU.fromList hyphenKeyCps)

-- | Code points whose Name or Name_Alias matches the argument
-- under UAX #44 loose matching, including computed names and
-- label tags. The result is empty when nothing matches.
lookupName :: T.Text -> [Word32]
lookupName raw =
  case lookupKey nameIndex (looseNameKey raw) of
    [cp] -> [cp]
    [] -> computedLookup raw
    _ ->
      -- Loose key is ambiguous: only the hyphen-sensitive pairs
      -- collide, and the hyphen key decides between them.
      case lookupKey hyphenIndex (hyphenNameKey raw) of
        [cp] -> [cp]
        _ -> lookupKey nameIndex (looseNameKey raw)

computedLookup :: T.Text -> [Word32]
computedLookup raw =
  hangulLookup raw
    ++ [ cp
       | (lo, hi, prefix) <- computedNameRanges
       , Just cp <- [parseComputed prefix lo hi raw]
       ]
    ++ labelLookup raw

parseComputed :: T.Text -> Word32 -> Word32 -> T.Text -> Maybe Word32
parseComputed prefix lo hi raw =
  let key = looseNameKey raw
      pkey = looseNameKey prefix
   in if pkey `T.isPrefixOf` key
        then case readHex (T.unpack (T.drop (T.length pkey) key)) of
          Just cp
            | cp >= lo && cp <= hi -> Just cp
          _ -> Nothing
        else Nothing
  where
    readHex s = case reads ("0x" ++ s) of
      [(n, "")] -> Just (fromIntegral (n :: Integer))
      _ -> Nothing

labelLookup :: T.Text -> [Word32]
labelLookup raw =
  let key = looseNameKey raw
   in concat
        [ parseLabel tag lo hi key
        | (tag, lo, hi) <-
            [ ("CONTROL", 0x00, 0x1F)
            , ("CONTROL", 0x7F, 0x9F)
            , ("PRIVATEUSE", 0xE000, 0xF8FF)
            , ("PRIVATEUSE", 0xF0000, 0xFFFFD)
            , ("PRIVATEUSE", 0x100000, 0x10FFFD)
            , ("NONCHARACTER", 0xFDD0, 0xFDEF)
            ]
        ]
        ++ [ cp
           | Just cp <- [parseLabelSuffix "NONCHARACTER" key]
           , cp >= 0xFFFE
           , cp `mod` 0x10000 >= 0xFFFE
           ]
  where
    parseLabel tag lo hi key = case parseLabelSuffix tag key of
      Just cp | cp >= lo && cp <= hi -> [cp]
      _ -> []
    parseLabelSuffix tag key =
      if tag `T.isPrefixOf` key
        then case reads ("0x" ++ T.unpack (T.drop (T.length tag) key)) of
          [(n, "")] -> Just (fromIntegral (n :: Integer))
          _ -> Nothing
        else Nothing

-- Hangul syllable names (UAX #44): "HANGUL SYLLABLE " followed
-- by the Jamo short names of the leading, vowel, and trailing
-- jamo.
jamoL, jamoV, jamoT :: [T.Text]
jamoL =
  [ "G", "GG", "N", "D", "DD", "R", "M", "B", "BB", "S", "SS"
  , "", "J", "JJ", "C", "K", "T", "P", "H"
  ]
jamoV =
  [ "A", "AE", "YA", "YAE", "EO", "E", "YEO", "YE", "O", "WA"
  , "WAE", "OE", "YO", "U", "WEO", "WE", "WI", "YU", "EU"
  , "YI", "I"
  ]
jamoT =
  [ "", "G", "GG", "GS", "N", "NJ", "NH", "D", "L", "LG", "LM"
  , "LB", "LS", "LT", "LP", "LH", "M", "B", "BS", "S", "SS"
  , "NG", "J", "C", "K", "T", "P", "H"
  ]

hangulSBase :: Word32
hangulSBase = 0xAC00

-- | The computed name of a Hangul syllable code point.
hangulNameOf :: Word32 -> Maybe T.Text
hangulNameOf cp
  | cp >= hangulSBase && cp < hangulSBase + 19 * 21 * 28 =
      let sIndex = fromIntegral (cp - hangulSBase) :: Int
          l = sIndex `div` (21 * 28)
          v = (sIndex `mod` (21 * 28)) `div` 28
          t = sIndex `mod` 28
       in Just
            ( "HANGUL SYLLABLE "
                <> (jamoL !! l)
                <> (jamoV !! v)
                <> (jamoT !! t)
            )
  | otherwise = Nothing

hangulNameMap :: Map.Map T.Text Word32
hangulNameMap =
  Map.fromList
    [ (looseNameKey name, cp)
    | cp <- [hangulSBase .. hangulSBase + 19 * 21 * 28 - 1]
    , Just name <- [hangulNameOf cp]
    ]

hangulLookup :: T.Text -> [Word32]
hangulLookup raw = case Map.lookup (looseNameKey raw) hangulNameMap of
  Just cp -> [cp]
  Nothing -> []

-- | The code-point sequence of a named sequence (UCD
-- NamedSequences.txt), by loose name.
lookupNamedSequence :: T.Text -> Maybe [Word32]
lookupNamedSequence raw =
  Map.lookup (looseNameKey raw) (Map.fromList namedSequences)

cpNameIndex :: V.Vector Word32
cpNameIndex = V.fromList cpNameCps

-- | The Name property of a code point: its explicit UCD name,
-- or its computed name for Hangul syllables and ideographs.
-- 'Nothing' for code points without a name (controls,
-- unassigned, private use).
nameOfCp :: Word32 -> Maybe T.Text
nameOfCp cp = case hangulNameOf cp of
  Just name -> Just name
  Nothing -> case computedNameOf cp of
    Just name -> Just name
    Nothing -> explicitNameOf cp

computedNameOf :: Word32 -> Maybe T.Text
computedNameOf cp =
  case [prefix | (lo, hi, prefix) <- computedNameRanges, cp >= lo && cp <= hi] of
    (prefix : _) -> Just (prefix <> hexText cp)
    [] -> Nothing
  where
    hexText c =
      let h = map toUpper (showHex c "")
       in T.pack (replicate (max 0 (4 - length h)) '0' ++ h)

explicitNameOf :: Word32 -> Maybe T.Text
explicitNameOf cp = search 0 (V.length cpNameIndex - 1)
  where
    offsets = VU.fromList cpNameOffsets
    search lo hi
      | lo > hi = Nothing
      | otherwise =
          let mid = (lo + hi) `div` 2
              found = V.unsafeIndex cpNameIndex mid
           in if cp < found
                then search lo (mid - 1)
                else
                  if cp > found
                    then search (mid + 1) hi
                    else
                      let start = VU.unsafeIndex offsets mid
                          end = VU.unsafeIndex offsets (mid + 1)
                       in Just (T.take (end - start) (T.drop start cpNameBlob))

-- | Every explicit UCD name, as (code point, name) pairs in
-- code-point order. Used by name-pattern matching.
allExplicitNames :: [(Word32, T.Text)]
allExplicitNames =
  [ (cp, name)
  | (cp, start, end) <-
      zip3
        cpNameCps
        cpNameOffsets
        (drop 1 cpNameOffsets)
  , let name = T.take (end - start) (T.drop start cpNameBlob)
  ]

-- | Every Name_Alias value, as (code point, alias) pairs.
allNameAliases :: [(Word32, T.Text)]
allNameAliases = nameAliasList
