-- | Case folding and case mappings over the generated tables.
--
-- Simple folding (CaseFolding.txt status C and S) maps each code
-- point to at most one code point and drives the Level 1 loose
-- matching path. Full folding (status C and F) maps a code point
-- to a short sequence (at most three code points in Unicode
-- 16.0.0) and drives the UAX #21 caseless pipeline.
module Text.Regex.Pike.Unicode.Folding
  ( foldChar
  , foldOrbit
  , foldClose
  , foldCloseAscii
  , fullFold
  , fullFoldClose
  , fullFoldText
  , lowerText
  , upperText
  , titleText
  , simpleLower
  , simpleUpper
  , simpleTitle
  , fullLower
  , fullUpper
  , fullTitle
  ) where

import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Data.Word (Word32)

import Text.Regex.Pike.Unicode.Ranges
  ( Ranges
  , memberRanges
  , mkRanges
  , rangesPairs
  )
import Text.Regex.Pike.Unicode.Tables.Folding (foldPairs, fullFoldList)
import Text.Regex.Pike.Unicode.Tables.Mappings
  ( lowerFullList
  , simpleLowerList
  , simpleTitleList
  , simpleUpperList
  , titleFullList
  , upperFullList
  )

foldTable :: Map.Map Word32 Word32
foldTable = Map.fromList foldPairs

fullFoldTable :: Map.Map Word32 [Word32]
fullFoldTable = Map.fromList fullFoldList

-- | Unicode simple case folding (status C and S mappings).
--
-- Laws: folding is idempotent (@foldChar (foldChar c) ==
-- foldChar c@) and its fibers are exactly the simple
-- caseless equivalence classes: @foldChar a == foldChar b@
-- iff @a@ and @b@ are caselessly equal under simple folding.
-- Both are property-tested.
foldChar :: Word32 -> Word32
foldChar cp = Map.findWithDefault cp cp foldTable

orbitMap :: Map.Map Word32 [Word32]
orbitMap =
  Map.fromListWith
    (++)
    ( [(foldChar cp, [cp]) | cp <- Map.keys foldTable]
        ++ [(f, [f]) | f <- Map.elems foldTable]
    )

-- | All code points equivalent to the argument under simple case
-- folding, including the argument itself.
foldOrbit :: Word32 -> [Word32]
foldOrbit cp = Map.findWithDefault [cp] (foldChar cp) orbitMap

-- | Close a range set under simple case folding: every member's
-- fold orbit is included.
foldClose :: Ranges -> Ranges
foldClose rs =
  mkRanges
    ( rangesPairs rs
        ++ [ (c, c)
           | orbit <- Map.elems orbitMap
           , any (memberRanges rs) orbit
           , c <- orbit
           ]
    )

-- | Close a range set under ASCII case folding.
foldCloseAscii :: Ranges -> Ranges
foldCloseAscii rs =
  mkRanges
    ( rangesPairs rs
        ++ [ (c, c)
           | c <- [65 .. 90] ++ [97 .. 122]
           , memberRanges rs (asciiSwap c)
           ]
    )
  where
    asciiSwap c
      | c >= 65 && c <= 90 = c + 32
      | otherwise = c - 32

-- | Full case folding of one code point (status C and F
-- mappings).
--
-- Laws: full folding is idempotent as a text function
-- (@fullFoldText (fullFoldText t) == fullFoldText t@), and
-- two code points are caselessly equal under UAX #21 iff
-- their full foldings are canonically equivalent. The
-- expansion is at most three code points.
fullFold :: Word32 -> [Word32]
fullFold cp = Map.findWithDefault [cp] cp fullFoldTable

-- Code points grouped by full-fold value. A group lists every
-- code point whose full fold is the key sequence; singleton
-- keys also list the key code point itself.
fullFoldGroups :: Map.Map [Word32] [Word32]
fullFoldGroups =
  Map.fromListWith
    (++)
    ( [(seq', [cp]) | (cp, seq') <- fullFoldList]
        ++ [([z], [z]) | (_, [z]) <- fullFoldList]
    )

-- | Close a range set under full case folding: every code
-- point whose full fold equals the full fold of a member is
-- included. For example, closing @{ß}@ adds U+1E9E, whose
-- full fold is also @ss@.
fullFoldClose :: Ranges -> Ranges
fullFoldClose rs =
  mkRanges
    ( rangesPairs rs
        ++ [ (y, y)
           | members <- Map.elems fullFoldGroups
           , any (memberRanges rs) members
           , y <- members
           ]
    )

-- | Full case folding of a text: the UAX #21 caseless form used
-- for case conversion (UTS #18 RL2.4).
fullFoldText :: T.Text -> T.Text
fullFoldText = T.pack . concatMap (map toChar . fullFold . fromChar) . T.unpack
  where
    fromChar = fromIntegral . fromEnum
    toChar = toEnum . fromIntegral

simpleLowerTable :: Map.Map Word32 Word32
simpleLowerTable = Map.fromList simpleLowerList

simpleUpperTable :: Map.Map Word32 Word32
simpleUpperTable = Map.fromList simpleUpperList

simpleTitleTable :: Map.Map Word32 Word32
simpleTitleTable = Map.fromList simpleTitleList

-- | Simple lowercase mapping, or the code point itself.
simpleLower :: Word32 -> Word32
simpleLower cp = Map.findWithDefault cp cp simpleLowerTable

-- | Simple uppercase mapping, or the code point itself.
simpleUpper :: Word32 -> Word32
simpleUpper cp = Map.findWithDefault cp cp simpleUpperTable

-- | Simple titlecase mapping, or the code point itself.
simpleTitle :: Word32 -> Word32
simpleTitle cp = Map.findWithDefault cp cp simpleTitleTable

lowerTable :: Map.Map Word32 [Word32]
lowerTable = Map.fromList lowerFullList

upperTable :: Map.Map Word32 [Word32]
upperTable = Map.fromList upperFullList

titleTable :: Map.Map Word32 [Word32]
titleTable = Map.fromList titleFullList

-- | Full lowercase mapping of one code point.
fullLower :: Word32 -> [Word32]
fullLower cp = Map.findWithDefault [cp] cp lowerTable

-- | Full uppercase mapping of one code point.
fullUpper :: Word32 -> [Word32]
fullUpper cp = Map.findWithDefault [cp] cp upperTable

-- | Full titlecase mapping of one code point.
fullTitle :: Word32 -> [Word32]
fullTitle cp = Map.findWithDefault [cp] cp titleTable

mapText :: (Word32 -> [Word32]) -> T.Text -> T.Text
mapText f =
  T.pack . concatMap (map (toEnum . fromIntegral) . f . fromIntegral . fromEnum)
    . T.unpack

-- | Full lowercase conversion of a text.
lowerText :: T.Text -> T.Text
lowerText = mapText fullLower

-- | Full uppercase conversion of a text.
upperText :: T.Text -> T.Text
upperText = mapText fullUpper

-- | Full titlecase conversion of a text.
titleText :: T.Text -> T.Text
titleText = mapText fullTitle
