-- Regression 044: required-literal occurrence search was
-- quadratic when a literal was absent.
--
-- Bug: the prefilter searched for each required literal
-- separately and took the earliest occurrence. A literal
-- absent from the text rescanned the remaining text on
-- every search, so findAll over a corpus containing only
-- some of the literals (WARN lines, no ERROR) degraded
-- quadratically.
--
-- Failing behavior: findAll of @ERROR|WARN@ over 4000
-- WARN-only blocks took about 14 seconds.
--
-- Fix: scan once for the next position whose code point
-- starts any required literal, then verify the literals
-- at that position.
module Regressions.R044_LiteralScanQuadratic (tests) where

import qualified Data.Text as T
import System.CPUTime (getCPUTime)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)

import Text.Regex.Pike

tests :: TestTree
tests =
  testGroup
    "044 literal scan quadratic"
    [ testCase "findAll over WARN-only corpus is linear-time" $ do
        case compile "ERROR|WARN" of
          Left e -> error (T.unpack (errorMessage e))
          Right re -> do
            let block = "2026-12-09 10:00:00 WARN disk almost full on node 7\n"
                corpus = T.replicate 4000 block
            t0 <- getCPUTime
            let ms = findAll re corpus
                n = length ms
            t1 <- n `seq` getCPUTime
            assertEqual "" 4000 n
            assertBool
              ("cpu seconds " ++ show (fromIntegral (t1 - t0) / 1.0e12 :: Double))
              (t1 - t0 < 2000000000000)
    , testCase "both literals still found" $ do
        case compile "ERROR|WARN" of
          Left e -> error (T.unpack (errorMessage e))
          Right re ->
            assertEqual
              ""
              [Span 0 5, Span 6 10]
              (map matchSpan (findAll re "ERROR WARN"))
    ]
