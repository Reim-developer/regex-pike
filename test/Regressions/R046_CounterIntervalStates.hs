-- Regression 046: unbounded counter intervals grew a
-- DFA state per input position.
--
-- Bug: forward DFA counter configurations carried the
-- exact count interval, whose upper endpoint grew with
-- the input position for unbounded counters. Adversarial
-- patterns such as (x+x+)+y built a distinct DFA state
-- per position and fell back to the Pike VM after
-- spending the whole state budget.
--
-- Failing behavior: (x+x+)+y over 100000 x's took
-- seconds in the DFA layer before falling back.
--
-- Fix: clamp unbounded counter intervals at the minimum
-- in forward and reverse transitions; counts at or above
-- the minimum are behaviorally identical for end-finding
-- and leftmost-start search.
module Regressions.R046_CounterIntervalStates (tests) where

import qualified Data.Text as T
import System.CPUTime (getCPUTime)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)

import Text.Regex.Pike

tests :: TestTree
tests =
  testGroup
    "046 counter interval states"
    [ testCase "(x+x+)+y search reuses DFA states" $ do
        case compile "(x+x+)+y" of
          Left e -> error (T.unpack (errorMessage e))
          Right re -> do
            let txt = T.replicate 100000 "x"
            t0 <- getCPUTime
            let r = isMatch re txt
            t1 <- r `seq` getCPUTime
            assertEqual "" False r
            assertBool
              ("cpu seconds " ++ show (fromIntegral (t1 - t0) / 1.0e12 :: Double))
              (t1 - t0 < 200000000000)
    , testCase "(x+x+)+y still matches" $ do
        case compile "(x+x+)+y" of
          Left e -> error (T.unpack (errorMessage e))
          Right re ->
            assertEqual
              ""
              (Just (Span 0 4))
              (matchSpan <$> find re "xxxy")
    ]
