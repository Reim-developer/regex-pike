-- Regression 039: segment suffix merging lost owed marks.
--
-- Bug: the segment automaton's accept test checked only
-- that the remaining suffix was empty, ignoring marks
-- still owed on the last segment; and normalization of a
-- starter-consumed configuration with no marks owed
-- reloaded an empty mark list instead of the next
-- segment's marks.
--
-- Failing behavior: the literal e-acute did not match
-- its decomposed form, and the letter class rejected the
-- precomposed form.
--
-- Fix: acceptance requires an empty suffix and no owed
-- marks; normalization loads the current segment's marks
-- when a starter-consumed configuration owes none.
module Regressions.R039_SegmentSuffixMarks (tests) where

import qualified Data.Text as T
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase)

import Text.Regex.Pike

tests :: TestTree
tests =
  testGroup
    "039 segment suffix marks"
    [ testCase "literal e-acute matches decomposed" $ do
        case compile "\233" of
          Left e -> error (T.unpack (errorMessage e))
          Right re ->
            assertEqual
              ""
              (Just (Span 0 3))
              (fmap matchSpan (find re "e\769"))
    , testCase "letter class matches precomposed e-acute" $ do
        case compile "\\p{L}" of
          Left e -> error (T.unpack (errorMessage e))
          Right re ->
            assertEqual
              ""
              (Just (Span 0 2))
              (fmap matchSpan (find re "\233"))
    , testCase "letter class matches decomposed e-acute" $ do
        case compile "\\p{L}" of
          Left e -> error (T.unpack (errorMessage e))
          Right re ->
            assertEqual
              ""
              (Just (Span 0 3))
              (fmap matchSpan (find re "e\769"))
    , testCase "hangul syllable with tail jamo" $ do
        case compile "\\p{L}" of
          Left e -> error (T.unpack (errorMessage e))
          Right re ->
            assertEqual
              ""
              (Just (Span 0 3))
              (fmap matchSpan (find re "\44033"))
    ]
