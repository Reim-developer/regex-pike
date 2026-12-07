-- Regression 002: star body did not loop back to its split.
--
-- Bug: star compilation emitted the split before the body in
-- program order and relied on the body's fall-through to
-- reach it. Fall-through reaches the physically next
-- instruction (the continuation), so a star body executed at
-- most once per thread entry and repetitions stopped early.
--
-- Failing behavior: [abc]+ on "cabd" matched (0,2) instead
-- of (0,3); a+?b on "aaab" matched (1,4) instead of (0,4).
--
-- Fix: the body falls through to an explicit jump back to
-- the split.
module Regressions.R002_StarLoopBack (tests) where

import qualified Data.Text as T
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase)

import Text.Regex.Pike

tests :: TestTree
tests =
  testGroup
    "002 star loop back"
    [ testCase "class plus consumes all" $ do
        case compile "[abc]+" of
          Left e -> error (T.unpack (errorMessage e))
          Right re ->
            assertEqual
              ""
              (Just (Span 0 3))
              (matchSpan <$> find re "cabd")
    , testCase "lazy plus keeps leftmost start" $ do
        case compile "a+?b" of
          Left e -> error (T.unpack (errorMessage e))
          Right re ->
            assertEqual
              ""
              (Just (Span 0 4))
              (matchSpan <$> find re "aaab")
    ]
