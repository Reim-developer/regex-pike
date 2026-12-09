-- Regression 043: lazy counter at maximum count looped
-- forever in epsilon closure.
--
-- Bug: the lazy branch of counter expansion pushed the
-- exit visit one slot above the popped frame but resumed
-- the closure past it, so the closure re-read the stale
-- arrival frame and expanded the same counter forever.
--
-- Failing behavior: find "a{1,2}?b" on "aac" did not
-- terminate.
--
-- Fix: when a lazy counter can exit but cannot consume,
-- write the exit visit into the popped slot and resume
-- immediately above it.
module Regressions.R043_LazyCounterMaxLoop (tests) where

import qualified Data.Text as T
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase)

import Text.Regex.Pike

tests :: TestTree
tests =
  testGroup
    "043 lazy counter max loop"
    [ testCase "lazy counter at max with failing continuation" $ do
        case compile "a{1,2}?b" of
          Left e -> error (T.unpack (errorMessage e))
          Right re ->
            assertEqual "" Nothing (matchSpan <$> find re "aac")
    , testCase "lazy counter at max with matching continuation" $ do
        case compile "a{1,2}?b" of
          Left e -> error (T.unpack (errorMessage e))
          Right re ->
            assertEqual
              ""
              (Just (Span 0 3))
              (matchSpan <$> find re "aab")
    , testCase "lazy exact counter at max" $ do
        case compile "a{2}?b" of
          Left e -> error (T.unpack (errorMessage e))
          Right re ->
            assertEqual
              ""
              (Just (Span 0 3))
              (matchSpan <$> find re "aab")
    ]
