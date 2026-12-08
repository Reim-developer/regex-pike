-- Regression 034: canonical matching depended on the
-- written order of combining marks in the text.
--
-- Bug: the canonical stream decomposed each original
-- code point but never placed the marks of a segment in
-- canonical order, while segment automata match marks
-- in canonical order. Canonically equivalent texts whose
-- marks were written out of canonical order therefore
-- matched differently: the canonical metamorphic
-- properties failed (QuickCheck seeds from CI run
-- 48082796337), and o+U+0323+U+0302* did not match
-- o+U+0302+U+0323.
--
-- Fix: buildStream stable-sorts the marks of each
-- normalization segment by canonical combining class.
-- Span mapping is interval-based: a stream interval
-- between original boundaries (positions no original
-- code point straddles) maps to the range of original
-- code points owning its entries, so capture spans stay
-- exact under reordering.
module Regressions.R034_CanonicalMarkOrder (tests) where

import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase)

import Text.Regex.Pike

tests :: TestTree
tests =
  testGroup
    "034 canonical mark order in the text stream"
    [ testCase "marks written out of canonical order match" $
        assertEqual "" [(0, 3)] (charSpansOf "o\803\770*" "o\770\803")
    , testCase "marks written in canonical order match" $
        assertEqual "" [(0, 3)] (charSpansOf "o\803\770*" "o\803\770")
    , testCase "literal run marks match as a multiset" $
        assertEqual "" [(0, 3)] (charSpansOf "o\770\803" "o\803\770")
    , testCase "fragment boundary is a composition boundary" $
        assertEqual "" [] (charSpansOf "o\770\803*" "o\803\770")
    , testCase "scoped caseless segment matches reordered marks" $
        assertEqual
          ""
          [(0, 3)]
          (charSpansOf "(?i:([oc\181]*?)o\803\770*)" "o\770\803")
    , testCase "capture span covers reordered marks exactly" $
        assertEqual
          ""
          (Just (0, 3))
          (groupCharSpanOf "(o\803)\770" "o\770\803" 1)
    , testCase "capture of a reordered mark spans its own code point" $
        assertEqual
          ""
          (Just (2, 3))
          (groupCharSpanOf "o(\803)\770" "o\770\803" 1)
    , testCase "capture ends at an original boundary mid-segment" $
        assertEqual
          ""
          (Just (0, 1))
          (groupCharSpanOf "(o)\803\770" "o\770\803" 1)
    ]
  where
    charSpansOf pat txt = case compile pat of
      Left _ -> []
      Right re -> map matchCharSpan (findAll re txt)
    groupCharSpanOf pat txt i = case compile pat of
      Left _ -> Nothing
      Right re -> find re txt >>= \m -> groupCharSpan m i
