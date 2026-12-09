-- Regression 042: fragment suffix interning was
-- quadratic in the fragment length.
--
-- Bug: buildSegmentAutomaton and buildExactAutomaton
-- interned every suffix of every target by using the
-- suffix list itself as a Map/Set key. Comparing two
-- suffix keys walks the shared list spine, so interning
-- n suffixes cost O(n^2) comparisons of O(n) length.
-- Every step function then re-looked-up suffix ids by
-- list key, repeating the linear comparisons per
-- determinization step.
--
-- Failing behavior: compiling a pattern of 100000
-- literal a's did not finish (the fuzz case "very long
-- pattern compiles or errors cleanly" timed out)
-- instead of reaching the automaton state cap and
-- returning ProgramTooLarge.
--
-- Fix: intern suffixes by cons structure: a suffix id
-- is keyed by (head segment, tail suffix id), built
-- bottom-up, and configurations advance through
-- precomputed head/tail vectors instead of list-key
-- lookups.
module Regressions.R042_FragmentSuffixInterning (tests) where

import qualified Data.Text as T
import System.CPUTime (getCPUTime)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase)

import Text.Regex.Pike

tests :: TestTree
tests =
  testGroup
    "042 fragment suffix interning"
    [ testCase "100000-literal pattern compiles or errors promptly" $ do
        let pat = T.replicate 100000 "a"
        t0 <- getCPUTime
        let outcome = case compile pat of
              Left _ -> False
              Right re -> isMatch re pat
        t1 <- outcome `seq` getCPUTime
        assertBool
          ("cpu seconds " ++ show (fromIntegral (t1 - t0) / 1.0e12 :: Double))
          (t1 - t0 < 2000000000000)
    , testCase "long literal run still matches exactly" $ do
        case compile (T.replicate 1000 "ab") of
          Left e -> error (T.unpack (errorMessage e))
          Right re ->
            assertBool
              ""
              ( isMatch re (T.replicate 1000 "ab")
                  && not (isMatch re (T.replicate 999 "ab" <> "a"))
              )
    ]
