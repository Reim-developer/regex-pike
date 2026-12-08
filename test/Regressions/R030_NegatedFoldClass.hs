-- Regression 030: negated full-fold classes matched
-- multi-code-point fold expansions.
--
-- Bug: segment targets were built from every member of
-- the resolved (post-negation) range set with a
-- multi-code-point fold, so [^µſω] contained ß as a
-- segment target for "ss" and matched the text "ss".
-- Positive members may match a span whose fold equals
-- the member's fold ([ß] matches "ss"), but members
-- present only through negation match single code
-- points whose feed equals the member's fold ([^ſ]
-- matches ß, not "ss").
--
-- Failing behavior: (?i)^[^\383][^\181\383\969]+ matched
-- "bss" in the FULLCASE differential (case 502, seed
-- 20261208); Python regex returns no match.
--
-- Fix: class resolution tracks positive ranges (members
-- reaching the final set through positive leaves only);
-- segment targets come from positive members, and
-- remaining multi-code-point members contribute singles
-- preimages under the feed relation.
module Regressions.R030_NegatedFoldClass (tests) where

import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase)

import Text.Regex.Pike

tests :: TestTree
tests =
  testGroup
    "030 negated full-fold class spans"
    [ testCase "[^ſ] does not match ss" $
        assertEqual "" Nothing (spanOf "(?i)[^ſ]" "ss")
    , testCase "[^ſ] matches ß" $
        assertEqual "" (Just (Span 0 2)) (spanOf "(?i)[^ſ]" "ß")
    , testCase "[^µſω]+ does not match ss" $
        assertEqual "" Nothing (spanOf "(?i)^[^µſω]+$" "ss")
    , testCase "[ß] still matches ss" $
        assertEqual "" (Just (Span 0 2)) (spanOf "(?i)[ß]" "ss")
    , testCase "[^ß] matches s" $
        assertEqual "" (Just (Span 0 1)) (spanOf "(?i)[^ß]" "s")
    ]
  where
    spanOf pat txt = case compile pat of
      Left _ -> Nothing
      Right re -> matchSpan <$> find re txt
