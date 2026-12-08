-- Regression 023: word and sentence segmentation rule
-- gaps.
--
-- Bug: three UAX #29 gaps. (1) Word boundaries lacked
-- WB3d (WSegSpace x WSegSpace), so a break was reported
-- between two spaces. (2) Sentence boundaries treated
-- SB12 as "break everywhere else"; SB12 is "otherwise, do
-- not break", so breaks were reported inside sentences.
-- (3) The SB8-SB11 backward scan skipped Close and Sp in
-- any order and with a bounded window; the rules require
-- (STerm|ATerm) Close* Sp*, so a Close after an Sp ends
-- the terminator sequence, and long Close/Sp runs must
-- not truncate the scan.
--
-- Failing behavior: WordBreakTest failed 2 of 1826 cases
-- and SentenceBreakTest failed 371 of 512 cases.
--
-- Fix: WB3d added; SB12 corrected; sentence scans are
-- precomputed for all positions with the Close* Sp* phase
-- tracked, keeping boundary computation linear.
module Regressions.R023_SegmentationRules (tests) where

import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase)

import Text.Regex.Pike.Internal (sentenceBoundaries, wordBoundaries)

tests :: TestTree
tests =
  testGroup
    "023 segmentation rules"
    [ testCase "no word break between spaces (WB3d)" $
        assertEqual "" [True, False, True] (wordBoundaries [32, 32])
    , testCase "no sentence break inside a sentence (SB12)" $
        assertEqual "" [True, False, True] (sentenceBoundaries [1, 1])
    , testCase "sentence break after terminator sequence (SB11)" $
        assertEqual
          ""
          [True, False, False, False, False, False, False, False, True, False, True]
          ( sentenceBoundaries
              [40, 34, 71, 111, 46, 34, 41, 32, 40, 72]
          )
    ]
