-- Regression 019: canonical matches split combining
-- sequences.
--
-- Bug: atom exits asserted only an original code-point
-- boundary, so in canonical mode the pattern "e" matched
-- the first code point of decomposed "é" (e + combining
-- acute) while not matching precomposed "é" — canonical
-- equivalence was violated at match boundaries.
--
-- Failing behavior: find "e" on "e\u0301" returned a match
-- of the lone "e".
--
-- Fix: match boundaries align to canonical boundaries
-- (asserted at the group-0 saves) and capture boundaries
-- align to original boundaries (asserted at every save).
-- Atoms may still end inside a combining sequence when
-- the enclosing match boundary aligns, so "e." matches
-- precomposed "é".
module Regressions.R019_CanonicalBoundaries (tests) where

import qualified Data.Text as T
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase)

import Text.Regex.Pike

tests :: TestTree
tests =
  testGroup
    "019 canonical boundaries"
    [ testCase "e does not match decomposed é" $ do
        re <- mustCompile "e"
        assertEqual "" Nothing (find re "é")
    , testCase "e does not match precomposed é" $ do
        re <- mustCompile "e"
        assertEqual "" Nothing (find re "é")
    , testCase "é matches decomposed é" $ do
        re <- mustCompile "é"
        assertEqual "" (Just (Span 0 3)) (matchSpan <$> find re "é")
    , testCase "e. matches precomposed é" $ do
        re <- mustCompile "e."
        assertEqual "" (Just (Span 0 2)) (matchSpan <$> find re "é")
    , testCase "dot matches decomposed é as one unit" $ do
        re <- mustCompile "."
        assertEqual "" (Just (Span 0 3)) (matchSpan <$> find re "é")
    , testCase "mark alone does not match inside sequence" $ do
        re <- mustCompile "́"
        assertEqual "" Nothing (find re "é")
    , testCase "capture split inside precomposed é fails" $ do
        re <- mustCompile "(e)(́)"
        assertEqual "" Nothing (find re "é")
    , testCase "capture split inside decomposed é works" $ do
        re <- mustCompile "(e)(́)"
        assertEqual "" (Just (Span 0 3)) (matchSpan <$> find re "é")
    , testCase "Hangul L does not match syllable" $ do
        re <- mustCompile "ᄀ"
        assertEqual "" Nothing (find re "가")
    , testCase "Hangul L+V matches syllable" $ do
        re <- mustCompile "가"
        assertEqual "" (Just (Span 0 3)) (matchSpan <$> find re "가")
    ]

mustCompile :: T.Text -> IO Regex
mustCompile pat = case compile pat of
  Left e -> error (T.unpack (errorMessage e))
  Right re -> pure re
