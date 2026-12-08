-- | Unicode data and property lookup (Unicode 16.0.0).
--
-- This module is a facade over the focused submodules:
-- "Text.Regex.Pike.Unicode.Ranges" (range-set algebra),
-- "Text.Regex.Pike.Unicode.Folding" (case folding and
-- mappings), "Text.Regex.Pike.Unicode.Normalization"
-- (decomposition and normalization forms),
-- "Text.Regex.Pike.Unicode.Properties" (@\\p{...}@ resolution),
-- "Text.Regex.Pike.Unicode.Names" (character names), and
-- "Text.Regex.Pike.Unicode.Segmentation" (UAX #29 boundaries).
-- Tables are generated from pinned UCD files by
-- @scripts/gen_unicode.py@.
module Text.Regex.Pike.Unicode
  ( Ranges
  , mkRanges
  , rangesPairs
  , nullRanges
  , emptyRanges
  , unionRanges
  , intersectRanges
  , diffRanges
  , symDiffRanges
  , complementRanges
  , memberRanges
  , lookupProperty
  , lookupPropertyWith
  , propertySpecKnown
  , propertyRegexValues
  , posixClass
  , posixClassUnicode
  , perlRanges
  , isWordChar
  , isWordCharAscii
  , foldChar
  , foldOrbit
  , foldClose
  , foldCloseAscii
  , fullFold
  , fullFoldClose
  , fullFoldText
  , lookupName
  , lookupNamedSequence
  , unicodeVersion
  ) where

import Text.Regex.Pike.Unicode.Folding
  ( foldChar
  , foldClose
  , foldCloseAscii
  , foldOrbit
  , fullFold
  , fullFoldClose
  , fullFoldText
  )
import Text.Regex.Pike.Unicode.Names (lookupName, lookupNamedSequence)
import Text.Regex.Pike.Unicode.Posix
  ( isWordChar
  , isWordCharAscii
  , perlRanges
  , posixClass
  , posixClassUnicode
  )
import Text.Regex.Pike.Unicode.Properties
  ( lookupProperty
  , lookupPropertyWith
  , propertyRegexValues
  , propertySpecKnown
  )
import Text.Regex.Pike.Unicode.Ranges
  ( Ranges
  , complementRanges
  , diffRanges
  , intersectRanges
  , memberRanges
  , mkRanges
  , rangesPairs
  , nullRanges
  , emptyRanges
  , symDiffRanges
  , unionRanges
  )

-- | The Unicode version of the bundled tables.
unicodeVersion :: String
unicodeVersion = "16.0.0"
