-- Regression 031: class fragment targets outranked
-- singles matches.
--
-- Bug: emitClass emitted the split with the segment
-- automaton first, so a multi-code-point fold span beat
-- a single-code-point match at the same position:
-- [Sẞ] matched "ſs" as one atom through ẞ's fold "ss"
-- instead of matching ſ through S.
--
-- Failing behavior: FULLCASE differential case 11159
-- (seed 20261208): (?i)[SǅΩẞ] on "aKǆΣåſstsK" produced
-- a two-code-point match at ſs where Python regex
-- produces single-code-point matches.
--
-- Fix: the class split prefers singles; fragment
-- targets match only when no single-code-point match
-- leads to an overall match.
module Regressions.R031_ClassSinglesPriority (tests) where

import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase)

import Text.Regex.Pike

tests :: TestTree
tests =
  testGroup
    "031 class singles priority"
    [ testCase "[Sẞ] matches ſs as two atoms" $
        assertEqual
          ""
          [Span 0 2, Span 2 3]
          (spansOf "(?i)[Sẞ]" "ſs")
    , testCase "[ß] still matches ss as one atom" $
        assertEqual "" [Span 0 2] (spansOf "(?i)[ß]" "ss")
    , testCase "[Sß] matches ss as two atoms" $
        assertEqual
          ""
          [Span 0 1, Span 1 2]
          (spansOf "(?i)[Sß]" "ss")
    ]
  where
    spansOf pat txt = case compile pat of
      Left _ -> []
      Right re -> map matchSpan (findAll re txt)
