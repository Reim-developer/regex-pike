-- Regression 027: the parser capped repetition counts
-- at 1000.
--
-- Bug: maxRepeatCount was 1000, so a{100000} was rejected
-- although Rust regex accepts it and the expanded program
-- (100,000 instructions) is well within the program-size
-- cap. The count cap duplicated the program-size estimate
-- with a much smaller arbitrary bound.
--
-- Failing behavior: compile "a{100000}" failed with
-- "repetition count 100000 exceeds the limit of 1000".
--
-- Fix: the parser bound is 1,000,000 (an arithmetic
-- guard); optMaxProgramSize remains the real limit on
-- expansion, enforced by size estimation.
--
-- Update (0.3.0): single-atom repetitions compile to
-- counter instructions, so (a{1000}){1000} now compiles
-- (1000 counter copies, about a million configurations).
-- The size-cap case moved to (a{100000}){100000}, whose
-- configuration count exceeds the counter cap and whose
-- expansion exceeds the program-size cap.
module Regressions.R027_RepeatCountCap (tests) where

import qualified Data.Text as T
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)

import Text.Regex.Pike

tests :: TestTree
tests =
  testGroup
    "027 repetition count cap"
    [ testCase "a{100000} compiles and matches" $ do
        case compile "a{100000}" of
          Left e -> assertBool (T.unpack (errorMessage e)) False
          Right re ->
            assertEqual
              ""
              (Just (Span 0 100000))
              (matchSpan <$> find re (T.replicate 100000 "a"))
    , testCase "nested huge repeats still hit the size cap" $ do
        case compile "(a{100000}){100000}" of
          Left e ->
            assertBool
              ""
              ("would exceed the limit" `T.isInfixOf` errorMessage e)
          Right _ -> assertBool "expected ProgramTooLarge" False
    ]
