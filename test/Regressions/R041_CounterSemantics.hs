-- Regression 041: counter instruction semantics.
--
-- The counter instruction replaces expansion for
-- single-atom repetitions. These cases pin the counter
-- semantics to the expanded semantics: greed order,
-- backtracking counts, captures, and continuation
-- priority must agree with the expanded form.
module Regressions.R041_CounterSemantics (tests) where

import qualified Data.Text as T
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase)

import Text.Regex.Pike

findSpan :: T.Text -> T.Text -> Maybe Span
findSpan pat txt = case compile pat of
  Left e -> error (T.unpack (errorMessage e))
  Right re -> matchSpan <$> find re txt

findGroup :: T.Text -> T.Text -> Int -> Maybe Span
findGroup pat txt i = case compile pat of
  Left e -> error (T.unpack (errorMessage e))
  Right re -> find re txt >>= \m -> groupSpan m i

tests :: TestTree
tests =
  testGroup
    "041 counter semantics"
    [ testCase "greedy bounded" $
        assertEqual "" (Just (Span 0 4)) (findSpan "a{2,4}" "aaaaa")
    , testCase "lazy bounded" $
        assertEqual "" (Just (Span 0 2)) (findSpan "a{2,4}?" "aaaaa")
    , testCase "exact count" $
        assertEqual "" (Just (Span 0 3)) (findSpan "a{3}" "aaaa")
    , testCase "exact count fails short" $
        assertEqual "" Nothing (findSpan "a{3}" "aa")
    , testCase "unbounded minimum" $
        assertEqual "" (Just (Span 0 4)) (findSpan "a{2,}" "aaaa")
    , testCase "unbounded lazy" $
        assertEqual "" (Just (Span 0 2)) (findSpan "a{2,}?" "aaaa")
    , testCase "star atom" $
        assertEqual "" (Just (Span 0 4)) (findSpan "[ab]*" "abba")
    , testCase "plus atom" $
        assertEqual "" (Just (Span 0 3)) (findSpan "a+" "aaa")
    , testCase "class counter" $
        assertEqual "" (Just (Span 0 3)) (findSpan "[0-9]{2,3}" "1234")
    , testCase "class counter backtracks count" $
        assertEqual
          ""
          (Just (Span 0 2))
          (findGroup "([0-9]{2,3})3" "123" 1)
    , testCase "counter with continuation priority" $
        assertEqual "" (Just (Span 0 2)) (findGroup "(a{1,3})a" "aaa" 1)
    , testCase "lazy counter with continuation" $
        assertEqual "" (Just (Span 0 2)) (findSpan "a{1,3}?a" "aaa")
    , testCase "capture around counter" $
        assertEqual "" (Just (Span 0 3)) (findGroup "(a{2,3})" "aaaa" 1)
    , testCase "counter then alternation" $
        assertEqual "" (Just (Span 0 3)) (findSpan "a{2}(b|c)" "aac")
    , testCase "nested counters via expansion" $
        assertEqual "" (Just (Span 0 4)) (findSpan "(a{2}){2}" "aaaaa")
    , testCase "counter at text end" $
        assertEqual "" (Just (Span 1 4)) (findSpan "a{2,3}$" "baaa")
    , testCase "digit counter" $
        assertEqual "" (Just (Span 2 6)) (findSpan "\\d{4}" "ab1234cd")
    , testCase "zero minimum counter" $
        assertEqual "" (Just (Span 0 0)) (findSpan "a{0,2}" "b")
    , testCase "counter matches empty at minimum zero" $
        assertEqual "" (Just (Span 0 0)) (findSpan "a{0}" "a")
    , testCase "counter backtracks to continuation" $
        assertEqual "" (Just (Span 0 2)) (findGroup "(a{2,4})ab" "aaab" 1)
    ]
