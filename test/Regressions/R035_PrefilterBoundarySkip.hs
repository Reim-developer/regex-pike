-- Regression 035: the prefilter candidate scan skipped
-- match starts after canonically reordered marks.
--
-- Bug: nextOrigBoundary computed the next character
-- boundary as C[charPos+1]. After the stream rework
-- charPos is one plus the greatest owner before the
-- position, so at a position inside a reordered segment
-- C[charPos+1] jumps past the next character boundary:
-- findCandidate stepped from stream position 13 to 16
-- and never tried the candidate at 14. The next
-- boundary is the least entry-count position C[k]
-- greater than the position.
--
-- Failing behavior: \8491+ (U+212B) on a text ending in
-- U+00C5 reported no match; the canonical differential
-- reported 256 divergences of this shape (seed
-- 20261208).
module Regressions.R035_PrefilterBoundarySkip (tests) where

import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase)

import Text.Regex.Pike

tests :: TestTree
tests =
  testGroup
    "035 prefilter scan visits every character boundary"
    [ testCase "angstrom sign matches ring letter at text end" $
        assertEqual
          ""
          [(14, 15)]
          ( charSpansOf
              "\8491+"
              "\4449x\768e\769\769c\771\778a\769o\770\803\197"
          )
    , testCase "caseless A matches after reordered marks" $
        assertEqual
          ""
          [(12, 13)]
          (charSpansOf "(?i)A\778*?" "\241\776e\768o\803\770\778\231o\770\803A")
    , testCase "dot after hangul syllable matches one unit" $
        assertEqual
          ""
          [(6, 8)]
          (charSpansOf "\197*o\779*|\44032.?" "\241e\181\768c\7897\44032\7871\4520")
    ]
  where
    charSpansOf pat txt = case compile pat of
      Left _ -> []
      Right re -> map matchCharSpan (findAll re txt)
