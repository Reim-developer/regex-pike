-- Regression 032: the canonical dot consumed more than
-- one canonical unit.
--
-- Bug: the canonical dot loop split preferred the exit
-- branch but left the continuation branch unguarded, so
-- a thread that had consumed past the first unit
-- boundary survived and produced a longer dot match
-- whenever the one-unit match failed later. A dot must
-- consume exactly one canonical unit.
--
-- Failing behavior: (?i:(.)μ) on "µᄀè가eeµü" matched
-- with the dot capturing seven code points; the
-- canonical differential reported 231 divergences of
-- this shape (seed 20261208).
--
-- Fix: guard the continuation branch with
-- ANotUnitBoundary, mirroring the grapheme-cluster and
-- non-canonical dot loops.
module Regressions.R032_DotUnitOverconsume (tests) where

import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase)

import Text.Regex.Pike

tests :: TestTree
tests =
  testGroup
    "032 dot consumes one canonical unit"
    [ testCase "dot does not skip units to reach μ" $
        assertEqual
          ""
          (Just (Span 12 15))
          (spanOf "(?i:(.)μ)" "µᄀè가eeµü")
    , testCase "dot still matches a decomposed unit" $
        assertEqual "" (Just (Span 0 3)) (spanOf "." "é")
    , testCase "dot matches a Hangul unit" $
        assertEqual "" (Just (Span 0 7)) (spanOf ".." "가a")
    ]
  where
    spanOf pat txt = case compile pat of
      Left _ -> Nothing
      Right re -> matchSpan <$> find re txt
