-- Regression 005: \b{...} rejected valid quantifiers.
--
-- Bug: after \b, any following brace was parsed as a named
-- word-boundary form, so \b{3,5} failed with "unrecognized
-- word boundary" instead of parsing as a quantified \b.
--
-- Failing behavior: compile "\\b{3,5}" returned a parse
-- error; the reference engine accepts it.
--
-- Fix: the named forms {start}, {end}, {start-half}, and
-- {end-half} are recognized by lookahead; any other brace
-- is left for repetition-quantifier parsing.
module Regressions.R005_WordBoundaryBraceQuantifier (tests) where

import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase)

import Text.Regex.Pike

tests :: TestTree
tests =
  testGroup
    "005 word boundary brace quantifier"
    [ testCase "\\b{3,5} compiles and matches" $ do
        case compile "\\b{3,5}a" of
          Left e -> error (show e)
          Right re ->
            assertEqual
              ""
              (Just (0, 1))
              (fmap (\m -> (spanStart (matchSpan m), spanEnd (matchSpan m))) (find re "a"))
    , testCase "\\b{start} still parses as boundary kind" $ do
        case compile "\\b{start}a" of
          Left e -> error (show e)
          Right re ->
            assertEqual
              ""
              (Just (0, 1))
              (fmap (\m -> (spanStart (matchSpan m), spanEnd (matchSpan m))) (find re "a"))
    , testCase "\\b{foo} is still an error" $ do
        case compile "\\b{foo}" of
          Left _ -> pure ()
          Right _ -> error "expected compile error"
    ]
