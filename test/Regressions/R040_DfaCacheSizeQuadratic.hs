-- Regression 040: DFA transition-cache size checks were
-- quadratic in the number of cached transitions.
--
-- Bug: every forward and reverse DFA cache miss called
-- IntMap.size on the whole transition cache. IntMap.size
-- traverses the map, so building many transitions cost
-- quadratic time even though each individual transition
-- construction was bounded.
--
-- Failing behavior: find for a{100000} over 100000 a's
-- took about 55 seconds while the DFA built one bounded
-- counter transition per count.
--
-- Fix: maintain the forward and reverse transition-cache
-- cardinalities in DFAEnv and update each counter only
-- when a new transition is inserted. The same round
-- hoisted the counter-exit table out of reverseClosure
-- (it was rebuilt on every reverse transition), keyed
-- DFA state buckets by hash in an IntMap, carried the
-- empty-configuration observation in the forward cache
-- entry, and stopped the reverse run at an empty
-- reverse state.
module Regressions.R040_DfaCacheSizeQuadratic (tests) where

import qualified Data.Text as T
import System.CPUTime (getCPUTime)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)

import Text.Regex.Pike

tests :: TestTree
tests =
  testGroup
    "040 DFA cache size quadratic"
    [ testCase "a{100000} find does not rescan the DFA cache" $ do
        case compile "a{100000}" of
          Left e -> error (T.unpack (errorMessage e))
          Right re -> do
            let txt = T.replicate 100000 "a"
            t0 <- getCPUTime
            let result = matchSpan <$> find re txt
            t1 <- result `seq` getCPUTime
            assertEqual "" (Just (Span 0 100000)) result
            assertBool
              ("cpu seconds " ++ show (fromIntegral (t1 - t0) / 1.0e12 :: Double))
              (t1 - t0 < 1500000000000)
    , testCase "reverse run stops at an empty reverse state" $ do
        case compile "ab" of
          Left e -> error (T.unpack (errorMessage e))
          Right re ->
            assertEqual
              ""
              (Just (Span 99998 100000))
              (matchSpan <$> find re (T.replicate 99998 "x" <> "ab"))
    ]
