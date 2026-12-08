-- Regression 026: the canonical-mode dot split Hangul
-- syllables in decomposed text.
--
-- Bug: the dot consumed stream code points up to the next
-- canonical+original boundary. Between Hangul jamo L and V
-- (both starters) that boundary exists in decomposed text
-- but not inside a composed syllable, so "." matched a
-- whole syllable in composed text and a single jamo in
-- decomposed text: dot was not canonical-equivalence
-- invariant.
--
-- Failing behavior: findAll "." on "가" gave one match of
-- 3 bytes; on "가" it gave two matches of 3 bytes each
-- (one per jamo).
--
-- Fix: the dot consumes one canonical unit: a starter
-- with its marks, with Hangul L+V+T grouped. Unit
-- boundaries are precomputed in the stream flags.
module Regressions.R026_DotHangulUnit (tests) where

import qualified Data.Text as T
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase)

import Text.Regex.Pike

expectFindAll :: T.Text -> T.Text -> [(Int, Int)] -> IO ()
expectFindAll pat txt expected = case compile pat of
  Left e ->
    assertEqual
      ("compile failed: " ++ T.unpack (errorMessage e))
      expected
      []
  Right re ->
    assertEqual
      ""
      expected
      [(spanStart (matchSpan m), spanEnd (matchSpan m)) | m <- findAll re txt]

tests :: TestTree
tests =
  testGroup
    "026 dot Hangul unit"
    [ testCase "dot matches composed syllable" $
        expectFindAll "." "\xAC00" [(0, 3)]
    , testCase "dot matches decomposed syllable as one unit" $
        expectFindAll "." "\x1100\x1161" [(0, 6)]
    , testCase "dot matches LVT syllable in both forms" $ do
        expectFindAll "." "\xAC01" [(0, 3)]
        expectFindAll "." "\x1100\x1161\x11A8" [(0, 9)]
    , testCase "dot matches starter plus marks as one unit" $ do
        expectFindAll "." "\x00E9" [(0, 2)]
        expectFindAll "." "\x0065\x0301" [(0, 3)]
    , testCase "two dots match two units" $
        expectFindAll ".." "\x1100\x1161\x0061" [(0, 7)]
    ]
