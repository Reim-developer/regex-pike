-- Regression 018: complement classes made compilation
-- explode.
--
-- Bug: a negated class in canonical mode carries segment
-- targets for every code point with a multi-code-point
-- pipeline (thousands, including all Hangul syllables).
-- Determinization tried every candidate feed against every
-- configuration, so compiling [^a] took minutes.
--
-- Failing behavior: compile "[^a]" did not finish.
--
-- Fix: determinization groups configurations by the code
-- point they need next and only tries feeds whose head can
-- progress some configuration.
module Regressions.R018_ComplementClassCompile (tests) where

import qualified Data.Text as T
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase)

import Text.Regex.Pike

tests :: TestTree
tests =
  testGroup
    "018 complement class compile"
    [ testCase "[^a] compiles and matches" $ do
        re <- mustCompile "[^a]"
        assertEqual "" (Just (Span 0 1)) (matchSpan <$> find re "\n")
        assertEqual "" Nothing (find re "a")
    , testCase "[^a] matches precomposed" $ do
        re <- mustCompile "[^a]"
        assertEqual "" (Just (Span 0 2)) (matchSpan <$> find re "é")
    , testCase "[^a] matches decomposed as one unit" $ do
        re <- mustCompile "[^a]"
        assertEqual "" (Just (Span 0 3)) (matchSpan <$> find re "é")
    , testCase "[^a] matches Hangul syllable" $ do
        re <- mustCompile "[^a]"
        assertEqual "" (Just (Span 0 3)) (matchSpan <$> find re "가")
    ]

mustCompile :: T.Text -> IO Regex
mustCompile pat = case compile pat of
  Left e -> error (T.unpack (errorMessage e))
  Right re -> pure re
