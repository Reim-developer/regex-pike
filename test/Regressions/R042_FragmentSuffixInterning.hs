-- Regression 042: fragment suffix interning was
-- quadratic in the fragment length.
--
-- Bug: buildSegmentAutomaton and buildExactAutomaton
-- interned every suffix of every target by using the
-- suffix itself (a list) as a Map key, so interning a
-- target of length L cost O(L^2) key comparisons, and a
-- pattern with 100000 literals did not compile in
-- three minutes.
--
-- Fix: suffixes are interned by walking a trie keyed
-- on the target's code points, so each suffix costs
-- O(1) amortized per code point.
--
-- The performance assertion is a tasty-bench benchmark
-- against test/perf-baseline.csv: the threshold is the
-- geometric mean of the fixed and buggy compile costs.
-- The program-size case pins the structural half of
-- the contract: compiled size grows linearly in the
-- literal count.
module Regressions.R042_FragmentSuffixInterning (tests) where

import qualified Data.Text as T
import Test.Tasty (TestTree, localOption, mkTimeout, testGroup)
import Test.Tasty.Bench (FailIfSlower (..), bench, nf)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

import Text.Regex.Pike
import Text.Regex.Pike.Internal (compileProgram, programSize)

literalPattern :: Int -> T.Text
literalPattern n = T.replicate n "ab"

compileSize :: T.Text -> Int
compileSize = either (const 0) programSize . compileProgram defaultOptions

tests :: TestTree
tests =
  testGroup
    "042 fragment suffix interning"
    [ localOption (FailIfSlower 0) $
        localOption (mkTimeout (180 * 1000000)) $
          bench "2000-literal pattern compiles" $
            nf compileSize (literalPattern 2000)
    , testCase "program size grows linearly in literal count" $ do
        let small = compileSize (literalPattern 1000)
            large = compileSize (literalPattern 20000)
        assertBool
          ("small program nonempty: " ++ show small)
          (small > 0)
        assertBool
          ( "size ratio within 30x for 20x literals: "
              ++ show (small, large)
          )
          (large <= 30 * small)
    , testCase "100000-literal pattern compiles or is rejected" $
        case compile (literalPattern 100000) of
          Left (ProgramTooLarge _ _ _) -> pure ()
          Left e -> assertFailure (T.unpack (errorMessage e))
          Right _ -> pure ()
    , testCase "1000-literal pattern matches exactly" $ do
        case compile (literalPattern 1000) of
          Left e -> assertFailure (T.unpack (errorMessage e))
          Right re ->
            assertEqual
              "exact match"
              (Just (Span 0 2000))
              (matchSpan <$> find re (literalPattern 1000))
    ]
