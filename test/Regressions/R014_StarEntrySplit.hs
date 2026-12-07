-- Regression 014: star entry split bypassed the loop split.
--
-- Bug: a star's entry split branched directly to the body
-- entry. When an outer repetition re-entered the body, the
-- body entry was reached as a fresh program counter, so
-- the re-entering thread committed ahead of the loop
-- split's own body branch and stole its captures.
--
-- Failing behavior: find "(?:(a*?)*b)" on "aab" reported
-- group 1 as (1,2) instead of (0,2): the second outer
-- iteration's group start overwrote the first iteration's,
-- although the inner star had consumed both a's.
--
-- Fix: when the star body always consumes input, the
-- entry split branches to the loop split, so re-entry
-- finds the loop split already visited and dies. A body
-- that can match empty keeps the direct branch, which
-- its empty iteration's captures require.
module Regressions.R014_StarEntrySplit (tests) where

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
    "014 star entry split"
    [ testCase "(?:(a*?)*b) inner star keeps both a's" $
        expectGroups "(?:(a*?)*b)" "aab" [Just (0, 3), Just (0, 2)]
    , testCase "(?:(a*)*b) greedy inner star" $
        expectGroups "(?:(a*)*b)" "aab" [Just (0, 3), Just (0, 2)]
    , testCase "((b{0,}?)*\\b)+ empty match wins" $
        expectGroups
          "((b{0,}?)*\\b)+"
          "bb"
          [Just (0, 0), Just (0, 0), Just (0, 0)]
    , testCase "(?:(x+?)*y) lazy plus iterates per x" $
        expectGroups "(?:(x+?)*y)" "xxy" [Just (0, 3), Just (1, 2)]
    ]
