-- | POSIX and Perl character classes.
--
-- Bracket POSIX classes (@[:alpha:]@) have ASCII
-- definitions in every mode, matching Rust @regex@ and
-- RE2; Unicode definitions are available through
-- @\\p{...}@ properties. The Perl classes @\\d@, @\\s@,
-- and @\\w@ are Unicode-aware in Unicode mode and ASCII
-- otherwise. Word-character tests back the @\\b@
-- assertions.
module Text.Regex.Pike.Unicode.Posix
  ( posixClass
  , posixClassUnicode
  , perlRanges
  , isWordChar
  , isWordCharAscii
  ) where

import Data.Char (toLower)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Data.Word (Word32)
import qualified Data.Vector.Unboxed as VU

import Text.Regex.Pike.Unicode.Ranges
  ( Ranges
  , complementRanges
  , emptyRanges
  , mkRanges
  , unionRanges
  )
import Text.Regex.Pike.Unicode.Tables.Core
  ( digitRanges
  , gcTables
  , spaceRanges
  , wordCharRanges
  )
import Text.Regex.Pike.Unicode.Tables.Properties (binaryProperties)

looseNormalize :: T.Text -> T.Text
looseNormalize =
  T.map toLower . T.filter (\c -> c /= '-' && c /= '_' && c /= ' ')

binaryMap :: Map.Map T.Text Ranges
binaryMap =
  Map.fromList [(k, mkRanges rs) | (k, rs) <- binaryProperties]

gcValueRanges :: T.Text -> Maybe Ranges
gcValueRanges short = mkRanges <$> lookup short gcTables

gcGroupRanges :: T.Text -> Maybe Ranges
gcGroupRanges n =
  case [letter | (letter, long) <- groups, n == letter || n == long] of
    (letter : _) ->
      Just
        ( mkRanges
            ( concat
                [ rs
                | (code, rs) <- gcTables
                , T.take 1 (looseNormalize code) == letter
                ]
            )
        )
    [] -> Nothing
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

-- | ASCII POSIX classes, by name (e.g. @alpha@).
posixClass :: T.Text -> Maybe Ranges
posixClass name = case looseNormalize name of
  "alnum" -> Just (mkRanges [(48, 57), (65, 90), (97, 122)])
  "alpha" -> Just (mkRanges [(65, 90), (97, 122)])
  "ascii" -> Just (mkRanges [(0, 127)])
  "blank" -> Just (mkRanges [(9, 9), (32, 32)])
  "cntrl" -> Just (mkRanges [(0, 31), (127, 127)])
  "digit" -> Just (mkRanges [(48, 57)])
  "graph" -> Just (mkRanges [(33, 126)])
  "lower" -> Just (mkRanges [(97, 122)])
  "print" -> Just (mkRanges [(32, 126)])
  "punct" -> Just (mkRanges [(33, 47), (58, 64), (91, 96), (123, 126)])
  "space" -> Just (mkRanges [(9, 13), (32, 32)])
  "upper" -> Just (mkRanges [(65, 90)])
  "word" -> Just (mkRanges [(48, 57), (65, 90), (95, 95), (97, 122)])
  "xdigit" -> Just (mkRanges [(48, 57), (65, 70), (97, 102)])
  _ -> Nothing

-- | Unicode POSIX classes (UTS #18 Annex C definitions), by
-- name. Used only as a fallback for @\\p{...}@ values;
-- bracket POSIX classes use 'posixClass'.
posixClassUnicode :: T.Text -> Maybe Ranges
posixClassUnicode name = case looseNormalize name of
  "alnum" -> unionRanges <$> binaryRanges "Alphabetic" <*> pure (mkRanges digitRanges)
  "alpha" -> binaryRanges "Alphabetic"
  "ascii" -> Just (mkRanges [(0, 127)])
  "blank" -> unionRanges <$> gcValueRanges "Zs" <*> pure (mkRanges [(9, 9)])
  "cntrl" -> gcValueRanges "Cc"
  "digit" -> Just (mkRanges digitRanges)
  "graph" -> graphRanges
  "lower" -> binaryRanges "Lowercase"
  "print" -> unionRanges <$> graphRanges <*> gcValueRanges "Zs"
  "punct" -> gcGroupRanges "p"
  "space" -> Just (mkRanges spaceRanges)
  "upper" -> binaryRanges "Uppercase"
  "word" -> Just (mkRanges wordCharRanges)
  "xdigit" -> binaryRanges "Hex_Digit"
  _ -> Nothing
  where
    binaryRanges n = Map.lookup n binaryMap
    graphRanges =
      complementRanges
        <$> ( unionRanges
                <$> gcGroupRanges "z"
                <*> gcGroupRanges "c"
            )

-- | Ranges for the Perl classes @\\d@, @\\s@, @\\w@. The
-- boolean selects Unicode definitions; otherwise ASCII
-- definitions apply.
perlRanges :: Char -> Bool -> Ranges
perlRanges 'd' True = mkRanges digitRanges
perlRanges 'd' False = mkRanges [(48, 57)]
perlRanges 's' True = mkRanges spaceRanges
perlRanges 's' False = mkRanges [(9, 13), (32, 32)]
perlRanges 'w' True = mkRanges wordCharRanges
perlRanges 'w' False = mkRanges [(48, 57), (65, 90), (95, 95), (97, 122)]
perlRanges _ _ = emptyRanges

wordStarts :: VU.Vector Word32
wordStarts = VU.fromList (map fst wordCharRanges)

wordEnds :: VU.Vector Word32
wordEnds = VU.fromList (map snd wordCharRanges)

-- | Unicode word character: Alphabetic, M, Nd, Pc, and
-- Join_Control.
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
