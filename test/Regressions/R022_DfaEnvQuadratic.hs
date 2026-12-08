-- Regression 022: DFA environment construction was
-- quadratic in the number of partition points.
--
-- Bug: the DFA alphabet partition collected boundary
-- points from every class in the program and deduplicated
-- them with a hand-rolled quicksort whose pivot choice
-- degenerates on the nearly sorted point lists that large
-- Unicode classes produce, followed by list indexing per
-- element. Compiling (?i)[^a] (about 72,000 instructions,
-- hundreds of thousands of partition points) took about
-- 57 seconds of CPU in environment construction alone,
-- although program compilation itself took about 1.5
-- seconds. State lookup by id also scanned the whole
-- state map per step, and reverse transitions scanned the
-- whole program per step.
--
-- Failing behavior: compile "(?i)[^a]" followed by a
-- search did not finish within a minute.
--
-- Fix: partition points are deduplicated with the library
-- sort and a linear dedup pass; states are indexed in both
-- directions; reverse steps inspect only consuming
-- predecessors of the current state set.
module Regressions.R022_DfaEnvQuadratic (tests) where

import qualified Data.Text as T
import System.CPUTime (getCPUTime)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)

import Text.Regex.Pike

tests :: TestTree
tests =
  testGroup
    "022 DFA environment construction"
    [ testCase "complement class compiles and searches promptly" $ do
        t0 <- getCPUTime
        results <- mapM compileAndFind ["(?i)[^a]", "[^a]", "\\w", "\\p{L}"]
        t1 <- getCPUTime
        let cpuMs = (t1 - t0) `div` 1000000000
        assertEqual "all four patterns find a match" 4 (length (filter id results))
        assertBool
          ("compile+find took " ++ show cpuMs ++ "ms of CPU")
          (cpuMs < 20000)
    , testCase "findAll over complement class is linear" $ do
        -- The forward DFA run must stop once no live thread
        -- can extend the match; rescanning to the end of
        -- the text per match makes findAll quadratic.
        t0 <- getCPUTime
        count <- case compile "(?i)[^a]" of
          Left e -> do
            assertBool ("compile failed: " ++ T.unpack (errorMessage e)) False
            pure 0
          Right re -> pure (length (findAll re (T.replicate 10000 "x")))
        t1 <- getCPUTime
        let cpuMs = (t1 - t0) `div` 1000000000
        assertEqual "match count" 10000 count
        assertBool
          ("findAll took " ++ show cpuMs ++ "ms of CPU")
          (cpuMs < 20000)
    ]
  where
    compileAndFind pat = case compile pat of
      Left e -> do
        assertBool
          ("compile failed: " ++ T.unpack (errorMessage e))
          False
        pure False
      Right re -> pure (find re "x" /= Nothing)
