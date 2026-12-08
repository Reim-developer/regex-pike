-- Regression 028: oversized repetition counts saturated
-- at the parser bound instead of exceeding it.
--
-- Bug: the decimal parser for counted repetitions
-- saturated its accumulator at maxRepeatCount (1000000),
-- so a{1000001} parsed as a{1000000} and was rejected
-- later by program-size estimation with a misleading
-- message, instead of the precise RepeatCountTooLarge
-- parse error at the quantifier span.
--
-- Failing behavior: compile "a{1000001}" failed with
-- "compiled program would exceed the limit of 1000000
-- instructions" rather than "repetition count 1000001
-- exceeds the limit of 1000000".
--
-- Fix: saturate at maxRepeatCount + 1 so oversized
-- counts reach the RepeatCountTooLarge check.
module Regressions.R028_RepeatCountSaturation (tests) where

import qualified Data.Text as T
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase)

import Text.Regex.Pike

tests :: TestTree
tests =
  testGroup
    "028 repetition count saturation"
    [ testCase "a{1000001} is a repetition-count error" $ do
        case compile "a{1000001}" of
          Left e ->
            assertBool
              (T.unpack (errorMessage e))
              ("repetition count" `T.isInfixOf` errorMessage e)
          Right _ -> assertBool "expected RepeatCountTooLarge" False
    , testCase "a{999999999999} is a repetition-count error" $ do
        case compile "a{999999999999}" of
          Left e ->
            assertBool
              (T.unpack (errorMessage e))
              ("repetition count" `T.isInfixOf` errorMessage e)
          Right _ -> assertBool "expected RepeatCountTooLarge" False
    , testCase "a{0,1000001} is a repetition-count error" $ do
        case compile "a{0,1000001}" of
          Left e ->
            assertBool
              (T.unpack (errorMessage e))
              ("repetition count" `T.isInfixOf` errorMessage e)
          Right _ -> assertBool "expected RepeatCountTooLarge" False
    ]
