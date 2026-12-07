-- | Unicode property lookup over the generated tables.
--
-- Property names follow the UTS #18 loose-matching convention:
-- case, '-', '_' and ' ' are ignored. Supported forms are a bare
-- name (general category, script, or boolean property), and
-- @key=value@ or @key:value@ with key @gc@, @sc@, @scx@, or @age@.
-- The Unicode version is 16.0.0; see
-- "Text.Regex.Pike.Unicode.Tables".
module Text.Regex.Pike.Unicode
  ( Ranges
  , mergeRanges
  , unionRanges
  , intersectRanges
  , diffRanges
  , symDiffRanges
  , complementRanges
  , memberRanges
  , lookupProperty
  , posixClass
  , perlRanges
  , isWordChar
  , isWordCharAscii
  , foldChar
  , foldOrbit
  , foldClose
  , foldCloseAscii
  , unicodeVersion
  ) where

import Data.Char (isAscii)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Data.Word (Word32)
import qualified Data.Vector.Unboxed as VU

import Text.Regex.Pike.Unicode.Tables

-- | Sorted, disjoint, merged code-point ranges.
type Ranges = [(Word32, Word32)]

maxCp :: Word32
maxCp = 0x10FFFF

mergeRanges :: Ranges -> Ranges
mergeRanges rs = go (sortRanges rs)
  where
    go [] = []
    go ((lo, hi) : rest) = extend lo hi rest
    extend lo hi ((lo2, hi2) : rest)
      | lo2 <= hi + 1 = extend lo (max hi hi2) rest
      | otherwise = (lo, hi) : extend lo2 hi2 rest
    extend lo hi [] = [(lo, hi)]

sortRanges :: Ranges -> Ranges
sortRanges [] = []
sortRanges (x : xs) =
  sortRanges [y | y <- xs, y < x] ++ [x] ++ sortRanges [y | y <- xs, y >= x]

unionRanges :: Ranges -> Ranges -> Ranges
unionRanges a b = mergeRanges (a ++ b)

intersectRanges :: Ranges -> Ranges -> Ranges
intersectRanges [] _ = []
intersectRanges _ [] = []
intersectRanges ((alo, ahi) : as) ((blo, bhi) : bs)
  | ahi < blo = intersectRanges as ((blo, bhi) : bs)
  | bhi < alo = intersectRanges ((alo, ahi) : as) bs
  | otherwise =
      (max alo blo, min ahi bhi)
        : if ahi < bhi
            then intersectRanges as ((blo, bhi) : bs)
            else intersectRanges ((alo, ahi) : as) bs

diffRanges :: Ranges -> Ranges -> Ranges
diffRanges a b = intersectRanges a (complementRanges b)

symDiffRanges :: Ranges -> Ranges -> Ranges
symDiffRanges a b = unionRanges (diffRanges a b) (diffRanges b a)

-- | Complement over the Unicode scalar values.
complementRanges :: Ranges -> Ranges
complementRanges rs = excludeSurrogates (go 0 (mergeRanges rs))
  where
    go nxt []
      | nxt <= maxCp = [(nxt, maxCp)]
      | otherwise = []
    go nxt ((lo, hi) : rest)
      | lo > nxt = (nxt, lo - 1) : go (hi + 1) rest
      | otherwise = go (max nxt (hi + 1)) rest
    excludeSurrogates =
      concatMap
        ( \(lo, hi) ->
            if hi < 0xD800 || lo > 0xDFFF
              then [(lo, hi)]
              else
                [(lo, 0xD7FF) | lo < 0xD800]
                  ++ [(0xE000, hi) | hi > 0xDFFF]
        )

memberRanges :: Ranges -> Word32 -> Bool
memberRanges rs cp = any (\(lo, hi) -> cp >= lo && cp <= hi) rs

normalize :: T.Text -> String
normalize =
  T.unpack . T.toLower . T.filter (\c -> c /= '-' && c /= '_' && c /= ' ')

gcMap :: Map.Map String Ranges
gcMap = Map.fromList gcTable

scriptMap :: Map.Map String Ranges
scriptMap = Map.fromList scriptTable

scriptExtMap :: Map.Map String Ranges
scriptExtMap = Map.fromList scriptExtTable

propMap :: Map.Map String Ranges
propMap = Map.fromList propTable

-- | Resolve a Unicode property name to ranges.
lookupProperty :: T.Text -> Maybe Ranges
lookupProperty name =
  case splitKey name of
    Just (key, value) ->
      case normalize key of
        "gc" -> Map.lookup (normalize value) gcMap
        "generalcategory" -> Map.lookup (normalize value) gcMap
        "sc" -> Map.lookup (normalize value) scriptMap
        "script" -> Map.lookup (normalize value) scriptMap
        "scx" -> Map.lookup (normalize value) scriptExtMap
        "scriptextensions" -> Map.lookup (normalize value) scriptExtMap
        "age" -> ageRanges value
        _ -> Nothing
    Nothing ->
      let n = normalize name
       in case n of
            "any" -> Just [(0, 0xD7FF), (0xE000, maxCp)]
            "ascii" -> Just [(0, 127)]
            "assigned" ->
              complementRanges <$> Map.lookup "cn" gcMap
            _ ->
              Map.lookup n gcMap
                `orElse` Map.lookup n scriptMap
                `orElse` Map.lookup n propMap
  where
    orElse (Just x) _ = Just x
    orElse Nothing y = y

splitKey :: T.Text -> Maybe (T.Text, T.Text)
splitKey t =
  case T.break (\c -> c == '=' || c == ':') t of
    (k, rest)
      | not (T.null rest) && not (T.null k) -> Just (k, T.drop 1 rest)
      | otherwise -> Nothing

-- | Code points assigned at or before the given Unicode version.
ageRanges :: T.Text -> Maybe Ranges
ageRanges value =
  let v = T.unpack (T.strip value)
   in if v `elem` map fst ageTable
        then
          Just
            ( mergeRanges
                ( concat
                    [ rs
                    | (ver, rs) <- ageTable
                    , versionLe ver v
                    ]
                )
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

-- | ASCII POSIX classes, by name (e.g. @alpha@).
posixClass :: T.Text -> Maybe Ranges
posixClass name = case normalize name of
  "alnum" -> Just [(48, 57), (65, 90), (97, 122)]
  "alpha" -> Just [(65, 90), (97, 122)]
  "ascii" -> Just [(0, 127)]
  "blank" -> Just [(9, 9), (32, 32)]
  "cntrl" -> Just [(0, 31), (127, 127)]
  "digit" -> Just [(48, 57)]
  "graph" -> Just [(33, 126)]
  "lower" -> Just [(97, 122)]
  "print" -> Just [(32, 126)]
  "punct" -> Just [(33, 47), (58, 64), (91, 96), (123, 126)]
  "space" -> Just [(9, 13), (32, 32)]
  "upper" -> Just [(65, 90)]
  "word" -> Just [(48, 57), (65, 90), (95, 95), (97, 122)]
  "xdigit" -> Just [(48, 57), (65, 70), (97, 102)]
  _ -> Nothing

-- | Ranges for the Perl classes @\\d@, @\\s@, @\\w@. The boolean
-- selects Unicode definitions; otherwise ASCII definitions apply.
perlRanges :: Char -> Bool -> Ranges
perlRanges 'd' True = digitRanges
perlRanges 'd' False = [(48, 57)]
perlRanges 's' True = spaceRanges
perlRanges 's' False = [(9, 13), (32, 32)]
perlRanges 'w' True = wordRanges
perlRanges 'w' False = [(48, 57), (65, 90), (95, 95), (97, 122)]
perlRanges _ _ = []

wordStarts :: VU.Vector Word32
wordStarts = VU.fromList (map fst wordRanges)

wordEnds :: VU.Vector Word32
wordEnds = VU.fromList (map snd wordRanges)

-- | Unicode word character: Alphabetic, M, Nd, Pc, and Join_Control.
isWordChar :: Word32 -> Bool
isWordChar cp = search 0 (VU.length wordStarts - 1)
  where
    search lo hi
      | lo > hi = False
      | otherwise =
          let mid = (lo + hi) `div` 2
           in if cp < VU.unsafeIndex wordStarts mid
                then search lo (mid - 1)
                else
                  if cp > VU.unsafeIndex wordEnds mid
                    then search (mid + 1) hi
                    else True
{-# INLINE isWordChar #-}

-- | ASCII word character: @[0-9A-Za-z_]@.
isWordCharAscii :: Word32 -> Bool
isWordCharAscii cp =
  (cp >= 48 && cp <= 57)
    || (cp >= 65 && cp <= 90)
    || cp == 95
    || (cp >= 97 && cp <= 122)
{-# INLINE isWordCharAscii #-}

foldTable :: Map.Map Word32 Word32
foldTable = Map.fromList foldPairs

-- | Unicode simple case folding (status C and S mappings).
foldChar :: Word32 -> Word32
foldChar cp = Map.findWithDefault cp cp foldTable

-- | All code points equivalent to the argument under simple case
-- folding, including the argument itself.
foldOrbit :: Word32 -> [Word32]
foldOrbit cp =
  let f = foldChar cp
   in Map.findWithDefault [cp] f orbitMap

orbitMap :: Map.Map Word32 [Word32]
orbitMap =
  Map.fromListWith
    (++)
    ( [(foldChar cp, [cp]) | cp <- Map.keys foldTable]
        ++ [(f, [f]) | f <- Map.elems foldTable]
    )

-- | Close a range set under simple case folding: every member's
-- fold orbit is included. Membership is tested by binary search
-- over the merged ranges.
foldClose :: Ranges -> Ranges
foldClose rs =
  mergeRanges
    ( rs
        ++ [ (c, c)
           | orbit <- Map.elems orbitMap
           , any member orbit
           , c <- orbit
           ]
    )
  where
    merged = mergeRanges rs
    starts = VU.fromList (map fst merged)
    ends = VU.fromList (map snd merged)
    member cp = search 0 (VU.length starts - 1)
      where
        search lo hi
          | lo > hi = False
          | otherwise =
              let mid = (lo + hi) `div` 2
               in if cp < VU.unsafeIndex starts mid
                    then search lo (mid - 1)
                    else
                      if cp > VU.unsafeIndex ends mid
                        then search (mid + 1) hi
                        else True

-- | Close a range set under ASCII case folding only.
foldCloseAscii :: Ranges -> Ranges
foldCloseAscii rs =
  mergeRanges
    ( rs
        ++ [ (c', c')
           | (lo, hi) <- intersectRanges rs [(0, 127)]
           , c <- [lo .. hi]
           , isAscii (toEnum (fromIntegral c))
           , c' <- asciiFoldPair c
           ]
    )
  where
    asciiFoldPair c
      | c >= 65 && c <= 90 = [c + 32]
      | c >= 97 && c <= 122 = [c - 32]
      | otherwise = []
