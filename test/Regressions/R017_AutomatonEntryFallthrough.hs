-- Regression 017: fragment automaton entry was not
-- physically first in its block.
--
-- Bug: emitAutomaton returned the start state's label, but
-- state blocks are emitted in state order and land in
-- reverse physical order, so a predecessor that falls
-- through (an assertion or a capture save) entered
-- whichever state block was physically first instead of
-- the start state.
--
-- Failing behavior: \bword\b did not match "a word here";
-- the thread entered the automaton at the state expecting
-- 'd'.
--
-- Fix: emitAutomaton emits an entry jump last, making it
-- physically first in the block.
module Regressions.R017_AutomatonEntryFallthrough (tests) where

import qualified Data.Text as T
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase)

import Text.Regex.Pike

tests :: TestTree
tests =
  testGroup
    "017 automaton entry fallthrough"
    [ testCase "assertion before fragment" $ do
        re <- mustCompile "\\bword\\b"
        assertEqual "" (Just (Span 2 6)) (matchSpan <$> find re "a word here")
    , testCase "capture before fragment" $ do
        re <- mustCompile "(x)word"
        assertEqual "" (Just (Span 0 5)) (matchSpan <$> find re "xword")
    , testCase "fragment after assertion at start" $ do
        re <- mustCompile "^word"
        assertEqual "" (Just (Span 0 4)) (matchSpan <$> find re "word")
    , testCase "two fragments in sequence" $ do
        re <- mustCompile "ab\\bcd"
        assertEqual "" Nothing (find re "abcd")
    ]

mustCompile :: T.Text -> IO Regex
mustCompile pat = case compile pat of
  Left e -> error (T.unpack (errorMessage e))
  Right re -> pure re
