-- Regression 007: star loop split emitted before the body.
--
-- Bug: the two-split star compilation emitted the loop split
-- after compiling the body. Emission prepends instructions,
-- so the loop split landed at a lower program counter than
-- the body; the body's fall-through reached the continuation
-- instead of the loop split, and every star executed at most
-- one iteration.
--
-- Failing behavior: "a*" on "aa" matched (0,1) instead of
-- (0,2); "(a*)*" on "aa" matched (0,1) instead of (0,2).
--
-- Fix: the loop split is emitted before the body (placing it
-- at the body's fall-through), with its body target a
-- placeholder label aliased to the body entry.
module Regressions.R007_LoopSplitPlacement (tests) where

import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase)

import Text.Regex.Pike

spanOf :: Match -> (Int, Int)
spanOf m = (spanStart (matchSpan m), spanEnd (matchSpan m))

tests :: TestTree
tests =
  testGroup
    "007 loop split placement"
    [ testCase "a* consumes all" $ do
        case compile "a*" of
          Left e -> error (show e)
          Right re ->
            assertEqual "" (Just (0, 2)) (spanOf <$> find re "aa")
    , testCase "a+ consumes all" $ do
        case compile "a+" of
          Left e -> error (show e)
          Right re ->
            assertEqual "" (Just (0, 3)) (spanOf <$> find re "aaa")
    , testCase "nested star consumes all" $ do
        case compile "(a*)*" of
          Left e -> error (show e)
          Right re ->
            assertEqual "" (Just (0, 2)) (spanOf <$> find re "aa")
    ]
