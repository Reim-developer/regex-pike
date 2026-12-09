-- Regression 047: the forward DFA gave up when the
-- start closure was empty at the search start.
--
-- Bug: fwdRun treated an empty configuration set with no
-- match yet as the end of the search in unanchored mode.
-- An empty start closure only means no thread can start
-- under the assertion context at that position; a later
-- position with a different context can still start a
-- match, because computeFwd injects the start thread at
-- candidate positions.
--
-- Failing behavior: find for \b. over a space followed
-- by 100 a's returned Nothing instead of the match at
-- offset 1 (the DFA path requires at least 64 stream
-- code points, so short texts masked the bug).
--
-- Fix: in unanchored mode, step from the empty state
-- instead of returning; the candidate jump remains for
-- prefiltered mode, where positions before the next
-- candidate cannot change the state.
module Regressions.R047_DfaEmptyStartState (tests) where

import qualified Data.Text as T
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase)

import Text.Regex.Pike

tests :: TestTree
tests =
  testGroup
    "047 DFA empty start state"
    [ testCase "word-boundary start after a leading space" $ do
        case compile "\\b." of
          Left e -> error (T.unpack (errorMessage e))
          Right re ->
            assertEqual
              ""
              (Just (Span 1 2))
              (matchSpan <$> find re (" " <> T.replicate 100 "a"))
    , testCase "non-boundary start inside a word" $ do
        case compile "\\Ba" of
          Left e -> error (T.unpack (errorMessage e))
          Right re ->
            assertEqual
              ""
              (Just (Span 1 2))
              (matchSpan <$> find re (T.replicate 100 "a"))
    , testCase "no boundary anywhere still finds nothing" $ do
        case compile "\\b." of
          Left e -> error (T.unpack (errorMessage e))
          Right re ->
            assertEqual
              ""
              Nothing
              (matchSpan <$> find re (T.replicate 100 " "))
    ]
