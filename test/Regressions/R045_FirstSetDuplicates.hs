-- Regression 045: FirstSet bitmap accumulation used
-- addition, so duplicate code points carried and cleared
-- their own bit.
--
-- Bug: 'mkFirstSet' built the ASCII bitmaps with @+@.
-- A code point listed twice added its bit twice; the
-- carry cleared the bit, and membership returned false
-- for a code point in the set. Required-literal head
-- sets built from literals sharing a head (for example
-- @a@ and @ab@) produced such duplicates.
--
-- Failing behavior: @a|ab@ and @ab|a@ returned no match
-- on "ab".
--
-- Fix: accumulate bitmap bits with bitwise or.
module Regressions.R045_FirstSetDuplicates (tests) where

import qualified Data.Text as T
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase)

import Text.Regex.Pike
import Text.Regex.Pike.Internal (firstSetMember, mkFirstSet)

tests :: TestTree
tests =
  testGroup
    "045 firstset duplicates"
    [ testCase "duplicate code points keep membership" $
        assertEqual "" True (firstSetMember (mkFirstSet [97, 97]) 97)
    , testCase "a|ab finds short alternative" $ do
        case compile "a|ab" of
          Left e -> error (T.unpack (errorMessage e))
          Right re ->
            assertEqual "" (Just (Span 0 1)) (fmap matchSpan (find re "ab"))
    , testCase "ab|a finds long alternative" $ do
        case compile "ab|a" of
          Left e -> error (T.unpack (errorMessage e))
          Right re ->
            assertEqual "" (Just (Span 0 2)) (fmap matchSpan (find re "ab"))
    , testCase "shared-head literals in findAll" $ do
        case compile "a|ab" of
          Left e -> error (T.unpack (errorMessage e))
          Right re ->
            assertEqual
              ""
              [Span 0 1, Span 3 4]
              (map matchSpan (findAll re "ab ab"))
    ]
