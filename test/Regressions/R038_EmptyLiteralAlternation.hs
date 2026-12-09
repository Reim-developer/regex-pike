-- Regression 038: required-literal extraction admitted an
-- empty literal from a nullable alternation branch.
--
-- Bug: the literal-alternation check tested that each
-- branch's literal set was nonempty, but a branch matching
-- the empty string contributes a set containing the empty
-- literal, which passed the test. The pattern @a|@ then
-- carried a required literal, switched to prefilter mode,
-- and no start position was ever a candidate.
--
-- Failing behavior: @a|@ on "b" returned no match instead
-- of the empty match at position 0.
--
-- Fix: every literal in every branch must be nonempty,
-- and the final candidate list is filtered for empty
-- literals before selection.
module Regressions.R038_EmptyLiteralAlternation (tests) where

import qualified Data.Text as T
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase)

import Text.Regex.Pike

tests :: TestTree
tests =
  testGroup
    "038 empty literal alternation"
    [ testCase "a| on b matches empty" $ do
        case compile "a|" of
          Left e -> error (T.unpack (errorMessage e))
          Right re ->
            assertEqual "" (Just (Span 0 0)) (fmap matchSpan (find re "b"))
    , testCase "|a on b matches empty" $ do
        case compile "|a" of
          Left e -> error (T.unpack (errorMessage e))
          Right re ->
            assertEqual "" (Just (Span 0 0)) (fmap matchSpan (find re "b"))
    , testCase "x(a|)y on xy" $ do
        case compile "x(a|)y" of
          Left e -> error (T.unpack (errorMessage e))
          Right re ->
            assertEqual "" (Just (Span 0 2)) (fmap matchSpan (find re "xy"))
    ]
