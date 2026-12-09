-- Regression 037: folded complement classes compiled in
-- seconds under full case folding with canonical
-- equivalence.
--
-- Bug: fullFoldSplit resolved the singles contributed by
-- negation-only members by scanning every feed group for
-- every restricted member and testing segment matching
-- pairwise. A complement class restricts about two
-- thousand members (every decomposable code point), so
-- compilation of (?i)[^a] performed millions of segment
-- comparisons for a nine-instruction program.
--
-- Failing behavior: compiling "(?i)[^a]" took ~3.5 s.
--
-- Fix: feed groups are indexed by segment signature
-- (starter plus marks multiset per segment); a feed
-- matches a segment sequence exactly when the signatures
-- agree, so restricted members resolve by map lookup.
--
-- The performance assertion is a tasty-bench benchmark
-- against test/perf-baseline.csv: the threshold is the
-- geometric mean of the fixed and buggy compile costs,
-- which differ by an order of magnitude.
module Regressions.R037_FoldedComplementCompileTime (tests) where

import qualified Data.Text as T
import Test.Tasty (TestTree, localOption, mkTimeout, testGroup)
import Test.Tasty.Bench (FailIfSlower (..), bench, nf)
import Test.Tasty.HUnit (assertEqual, assertFailure, testCase)

import Text.Regex.Pike
import Text.Regex.Pike.Internal (compileProgram, programSize)

tests :: TestTree
tests =
  testGroup
    "037 folded complement compile time"
    [ localOption (FailIfSlower 0) $
        localOption (mkTimeout (60 * 1000000)) $
          bench "(?i)[^a] compiles" $
            nf
              ( either (const 0) programSize
                  . compileProgram defaultOptions
              )
              "(?i)[^a]"
    , testCase "negation-only members match by feed" $ do
        case compile "(?i)[^a]" of
          Left e -> assertFailure (T.unpack (errorMessage e))
          Right re -> do
            assertEqual "ß matches" (Just (Span 0 2)) (matchSpan <$> find re "ß")
            assertEqual "A does not match" Nothing (matchSpan <$> find re "A")
            assertEqual "a does not match" Nothing (matchSpan <$> find re "a")
    ]
