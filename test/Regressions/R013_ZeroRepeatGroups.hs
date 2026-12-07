-- Regression 013: capture groups under a {0} repetition.
--
-- Bug: groups inside a repetition with maximum 0 were
-- counted in the group total and reported as non-participating
-- groups. A {0} repetition matches only the empty string,
-- so its subexpression is dropped: groups inside it never
-- participate, do not extend the reported group count, and
-- lose their names, while later groups keep their indices.
--
-- Failing behavior: compile "(a){0}" reported groupCount 1
-- instead of 0, and "(a){0}(b)" reported three groups with
-- the dropped group named in groupNames.
--
-- Fix: normalizeRepetitions drops zero-maximum repetitions
-- after parsing; the group count is the largest live group
-- index and dropped groups lose their names.
module Regressions.R013_ZeroRepeatGroups (tests) where

import qualified Data.Text as T
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase)

import Text.Regex.Pike

withRegex :: T.Text -> (Regex -> IO ()) -> IO ()
withRegex pat k =
  case compile pat of
    Left e -> error (show e)
    Right re -> k re

groupAt :: Regex -> T.Text -> Int -> Maybe (Int, Int)
groupAt re txt i =
  case find re txt of
    Nothing -> Nothing
    Just m -> fmap (\s -> (spanStart s, spanEnd s)) (groupSpan m i)

tests :: TestTree
tests =
  testGroup
    "013 zero-repeat groups"
    [ testCase "(a){0} has no groups" $
        withRegex "(a){0}" $ \re ->
          assertEqual "" 0 (groupCount re)
    , testCase "(a){0}(b) keeps index of b" $
        withRegex "(a){0}(b)" $ \re -> do
          assertEqual "" 2 (groupCount re)
          assertEqual "" Nothing (groupAt re "b" 1)
          assertEqual "" (Just (0, 1)) (groupAt re "b" 2)
    , testCase "((a){0})(b) outer group participates" $
        withRegex "((a){0})(b)" $ \re -> do
          assertEqual "" 3 (groupCount re)
          assertEqual "" (Just (0, 0)) (groupAt re "b" 1)
          assertEqual "" Nothing (groupAt re "b" 2)
          assertEqual "" (Just (0, 1)) (groupAt re "b" 3)
    , testCase "(?<x>a){0}(b) dropped name is gone" $
        withRegex "(?<x>a){0}(b)" $ \re -> do
          assertEqual "" 2 (groupCount re)
          assertEqual "" [Nothing, Nothing, Nothing] (groupNames re)
    , testCase "(?<x>a){0}(?<y>b) live name kept" $
        withRegex "(?<x>a){0}(?<y>b)" $ \re -> do
          assertEqual "" 2 (groupCount re)
          assertEqual "" [Nothing, Nothing, Just "y"] (groupNames re)
          assertEqual "" (Just (0, 1)) (groupAt re "b" 2)
    , testCase "(a){0,0}(b) bounded zero drops group" $
        withRegex "(a){0,0}(b)" $ \re -> do
          assertEqual "" 2 (groupCount re)
          assertEqual "" Nothing (groupAt re "b" 1)
    , testCase "duplicate name still rejected under {0}" $
        assertEqual
          ""
          True
          (case compile "(?<x>a){0}(?<x>b)" of
             Left _ -> True
             Right _ -> False)
    ]
