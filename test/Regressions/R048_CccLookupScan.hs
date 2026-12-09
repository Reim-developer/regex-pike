-- Regression 048: CCC property resolution scanned the
-- whole code-point space through a Map lookup.
--
-- Bug: cccOf used a Data.Map lookup, and cccValueRanges
-- resolved \p{ccc=N} by testing every code point from 0
-- to 0x10FFFF against cccOf: over a million Map lookups
-- per distinct CCC class compile.
--
-- Failing behavior: compiling twenty patterns with
-- distinct \p{ccc=N} classes took seconds of CPU in
-- class resolution alone.
--
-- Fix: cccOf binary-searches unboxed vectors built
-- from the CCC table, and cccValueRanges derives its
-- ranges from the table entries directly (gaps between
-- nonzero entries for ccc=0).
module Regressions.R048_CccLookupScan (tests) where

import Control.Exception (evaluate)
import qualified Data.Text as T
import System.CPUTime (getCPUTime)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)

import Text.Regex.Pike
import Text.Regex.Pike.Internal (cccOf)

cccValues :: [Int]
cccValues =
  [ 230, 220, 202, 216, 232, 240, 233, 234, 222, 228
  , 1, 7, 9, 10, 27, 35, 36, 84, 91, 103
  ]

tests :: TestTree
tests =
  testGroup
    "048 CCC lookup scan"
    [ testCase "cccOf sweeps the code-point space promptly" $ do
        t0 <- getCPUTime
        total <-
          evaluate
            ( sum
                [ cccOf cp
                | _ <- [1 .. 5 :: Int]
                , cp <- [0 .. 0x10FFFF]
                ]
            )
        t1 <- getCPUTime
        assertBool "" (total > 0)
        assertBool
          ("cpu seconds " ++ show (fromIntegral (t1 - t0) / 1.0e12 :: Double))
          (t1 - t0 < 800000000000)
    , testCase "distinct CCC classes compile promptly" $ do
        t0 <- getCPUTime
        let outcomes =
              [ case compile (T.pack ("\\p{ccc=" ++ show n ++ "}")) of
                  Left _ -> False
                  Right _ -> True
              | n <- cccValues
              ]
        forced <- evaluate (length (filter id outcomes))
        t1 <- getCPUTime
        assertEqual "" (length cccValues) forced
        assertEqual "" (replicate (length cccValues) True) outcomes
        assertBool
          ("cpu seconds " ++ show (fromIntegral (t1 - t0) / 1.0e12 :: Double))
          (t1 - t0 < 500000000000)
    , testCase "CCC classes match the right code points" $ do
        let opts = defaultOptions {optCanonicalEquivalence = False}
            check pat txt expected = case compileWith opts pat of
              Left e -> error (T.unpack (errorMessage e))
              Right re -> assertEqual "" expected (isMatch re txt)
        check "\\p{ccc=230}" "\x0300" True
        check "\\p{ccc=230}" "a" False
        check "\\p{ccc=0}" "a" True
        check "\\p{ccc=0}" "\x0300" False
        check "\\p{ccc=9}" "\x094D" True
        check "\\p{ccc=9}" "\x0300" False
    ]
