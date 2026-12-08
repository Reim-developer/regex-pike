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
module Regressions.R037_FoldedComplementCompileTime (tests) where

import qualified Data.Text as T
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)

import Text.Regex.Pike

tests :: TestTree
tests =
  testGroup
    "037 folded complement compile time"
    [ testCase "(?i)[^a] compiles fast" $ do
        start <- getCurrentTime
        case compile "(?i)[^a]" of
          Left e -> error (T.unpack (errorMessage e))
          Right re -> do
            end <- isMatch re "b" `seq` getCurrentTime
            assertBool
              ("elapsed " ++ show (diffUTCTime end start))
              (diffUTCTime end start < 1)
    , testCase "negation-only members match by feed" $ do
        case compile "(?i)[^a]" of
          Left e -> error (T.unpack (errorMessage e))
          Right re -> do
            assertEqual "" (Just (Span 0 2)) (matchSpan <$> find re "ß")
            assertEqual "" Nothing (matchSpan <$> find re "A")
            assertEqual "" Nothing (matchSpan <$> find re "a")
    ]
