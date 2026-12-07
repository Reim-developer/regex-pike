-- Regression 012: plus compiled as body followed by star.
--
-- Bug: @e{1,}@ desugared to @e@ followed by a star of @e@.
-- The star's entry split let a completed empty iteration
-- reach the loop split as a fresh program counter, so the
-- empty iteration's exit branch committed its captures
-- ahead of the previous consuming iteration's exit branch.
--
-- Failing behavior: find "((a{1,})?)+" on "aa" reported
-- group 1 as (2,2) instead of (0,2): the trailing empty
-- iteration overwrote the consuming iteration's span.
--
-- Fix: a plus compiles to a single loop split. The
-- returning empty iteration finds the split already visited
-- in the current generation and dies, preserving the last
-- consuming iteration's captures.
module Regressions.R012_PlusEmptyIteration (tests) where

import qualified Data.Text as T
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase)

import Text.Regex.Pike

expectGroups :: T.Text -> T.Text -> [Maybe (Int, Int)] -> IO ()
expectGroups pat txt expected =
  case compile pat of
    Left e -> error (show e)
    Right re ->
      case find re txt of
        Nothing -> assertEqual "" (Just expected) Nothing
        Just m ->
          assertEqual
            ""
            expected
            [ fmap (\s -> (spanStart s, spanEnd s)) (groupSpan m i)
            | i <- [0 .. length expected - 1]
            ]

tests :: TestTree
tests =
  testGroup
    "012 plus empty iteration"
    [ testCase "((a{1,})?)+ keeps consuming span" $
        expectGroups
          "((a{1,})?)+"
          "aa"
          [Just (0, 2), Just (0, 2), Just (0, 2)]
    , testCase "(a?)+ keeps last consuming span" $
        expectGroups "(a?)+" "aa" [Just (0, 2), Just (1, 2)]
    , testCase "((a?))+ keeps last consuming span" $
        expectGroups
          "((a?))+"
          "aa"
          [Just (0, 2), Just (1, 2), Just (1, 2)]
    , testCase "(a*)+ keeps consuming span" $
        expectGroups "(a*)+" "aa" [Just (0, 2), Just (0, 2)]
    , testCase "((a|))+ keeps last consuming span" $
        expectGroups
          "((a|))+"
          "aa"
          [Just (0, 2), Just (1, 2), Just (1, 2)]
    , testCase "(a?){2,} keeps last consuming span" $
        expectGroups "(a?){2,}" "aa" [Just (0, 2), Just (1, 2)]
    ]
