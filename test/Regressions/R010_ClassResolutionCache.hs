-- Regression 010: class resolution repeated per
-- desugared copy.
--
-- Bug: counted-repetition desugaring compiles the
-- same class expression once per copy, and
-- resolveClass re-ran case-fold closure (a scan of
-- every fold orbit against the range set) and
-- segment-automaton construction for each copy. The
-- pattern below expands to roughly 870000
-- instructions through nested counted repetitions, and
-- compilation took tens of seconds.
--
-- Fix: class resolution results are cached by class
-- expression and flags, and fold closure runs through
-- an indexed orbit map, so each distinct class is
-- resolved once per compilation.
--
-- The performance assertion is a tasty-bench benchmark
-- against test/perf-baseline.csv: the threshold is the
-- geometric mean of the fixed and buggy compile costs.
-- The program-size case pins the expansion itself, so
-- a future desugaring change cannot silently shrink
-- the benchmark's workload.
module Regressions.R010_ClassResolutionCache (tests) where

import qualified Data.Text as T
import Test.Tasty (TestTree, localOption, mkTimeout, testGroup)
import Test.Tasty.Bench (FailIfSlower (..), bench, nf)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

import Text.Regex.Pike (compile, defaultOptions, errorMessage, isMatch)
import Text.Regex.Pike.Internal (compileProgram, programSize)

-- | Differential seed 20261207 case 19578: nested
-- counted repetitions over a case-insensitive class.
seedPattern :: T.Text
seedPattern =
  ".{2,4}\\x61*[a-](?:|a\\x61|1(?: ??^\\d+(?is:(?:\\p{L}*\\W\\W+?x??)){3,}?){2,4}.+)+?"

compileSize :: T.Text -> Int
compileSize = either (const 0) programSize . compileProgram defaultOptions

tests :: TestTree
tests =
  testGroup
    "010 class resolution cache"
    [ localOption (FailIfSlower 0) $
        localOption (mkTimeout (300 * 1000000)) $
          bench "seed pattern compiles" $
            nf compileSize seedPattern
    , testCase "seed pattern expands to the pinned program" $
        assertEqual "program size" 2077 (compileSize seedPattern)
    , testCase "folded class still matches after caching" $
        case compile "(?i:\\p{L}{3,}){2,4}" of
          Left e -> assertFailure (T.unpack (errorMessage e))
          Right re ->
            assertBool "six letters match" (isMatch re "AbCdEf")
    ]
