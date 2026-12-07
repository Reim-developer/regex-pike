-- Regression 001: reversed program order.
--
-- Bug: Compiler.resolve reversed the emitted code list. The
-- list is built by prepending (continuation first), so its
-- head is already the program entry; reversing placed IMatch
-- at pc 0.
--
-- Failing behavior: every search matched the empty string at
-- offset 0 with all capture slots unset.
--
-- Fix: resolve uses the code list as built.
module Regressions.R001_ReversedProgramOrder (tests) where

import qualified Data.Text as T
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase)

import Text.Regex.Pike

tests :: TestTree
tests =
  testGroup
    "001 reversed program order"
    [ testCase "literal match has real span and captures" $ do
        case compile "a" of
          Left e -> error (T.unpack (errorMessage e))
          Right re ->
            assertEqual
              ""
              (Just (Span 1 2))
              (matchSpan <$> find re "ba")
    , testCase "non-matching pattern does not match empty" $ do
        case compile "z" of
          Left e -> error (T.unpack (errorMessage e))
          Right re -> assertEqual "" Nothing (find re "abc")
    ]
