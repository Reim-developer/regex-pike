-- Regression 011: capture rows shared across thread lists.
--
-- Bug: capture storage was a single bank indexed by program
-- counter. While processing the current thread list, a
-- consuming thread advanced into the next list and its
-- epsilon closure committed a capture row for the match
-- instruction, overwriting the row of a match thread still
-- pending in the current list. The pending thread's snapshot
-- then read the overwritten row, mixing captures from two
-- different threads.
--
-- Failing behavior: find "\\D?(?<ge>bb{3}|a+c??1+)" on
-- "bbbbabb" reported group ge as (1,4) instead of (0,4).
--
-- Fix: capture rows are banked per thread list and swap
-- with the lists, so a thread advanced into the next list
-- never overwrites a row pending in the current list.
module Regressions.R011_CaptureBankMixing (tests) where

import qualified Data.Text as T
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase)

import Text.Regex.Pike

groupSpans :: Match -> [Maybe (Int, Int)]
groupSpans m =
  [ fmap (\s -> (spanStart s, spanEnd s)) (groupSpan m i)
  | i <- [0 ..]
  , i <= 8
  ]

expectGroups :: T.Text -> T.Text -> [Maybe (Int, Int)] -> IO ()
expectGroups pat txt expected =
  case compile pat of
    Left e -> error (show e)
    Right re ->
      case find re txt of
        Nothing -> assertEqual "" (Just expected) Nothing
        Just m ->
          assertEqual "" expected (take (length expected) (groupSpans m))

tests :: TestTree
tests =
  testGroup
    "011 capture bank mixing"
    [ testCase "optional prefix keeps group start" $
        expectGroups
          "\\D?(?<ge>bb{3}|a+c??1+)"
          "bbbbabb"
          [Just (0, 4), Just (0, 4)]
    , testCase "b?(b+) group starts after skipped b" $
        expectGroups "b?(b+)" "bbb" [Just (0, 3), Just (1, 3)]
    , testCase "a?(a+) group starts after skipped a" $
        expectGroups "a?(a+)" "aaa" [Just (0, 3), Just (1, 3)]
    , testCase "x?(x+)(y+)" $
        expectGroups
          "x?(x+)(y+)"
          "xxxyy"
          [Just (0, 5), Just (1, 3), Just (3, 5)]
    ]
