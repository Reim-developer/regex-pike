-- Regression 009: first-byte set dropped star-body bytes.
--
-- Bug: firstByteSet returned the empty set for a repetition
-- with minimum 0. In a concatenation the empty set unioned
-- with the following element's bytes, so the prefilter
-- candidate set for "(a*)*b" was {b} alone: start threads
-- were injected only at 'b' positions and matches beginning
-- with 'a' were missed.
--
-- Failing behavior: find "(a*)*b" "ab" returned (1,2)
-- instead of (0,2).
--
-- Fix: a repetition contributes its body's first-byte set
-- at every minimum count; nullability handling in the
-- enclosing concat adds what follows.
module Regressions.R009_FirstBytesStarBody (tests) where

import qualified Data.Text as T
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase)

import Text.Regex.Pike

spanOf :: Match -> (Int, Int)
spanOf m = (spanStart (matchSpan m), spanEnd (matchSpan m))

expectFind :: T.Text -> T.Text -> (Int, Int) -> IO ()
expectFind pat txt expected =
  case compile pat of
    Left e -> error (show e)
    Right re -> assertEqual "" (Just expected) (spanOf <$> find re txt)

tests :: TestTree
tests =
  testGroup
    "009 first bytes of star body"
    [ testCase "(a*)*b on ab starts at 0" $
        expectFind "(a*)*b" "ab" (0, 2)
    , testCase "a*b on aab starts at 0" $
        expectFind "a*b" "aab" (0, 3)
    , testCase "x*y on xxy starts at 0" $
        expectFind "x*y" "xxy" (0, 3)
    , testCase "[ab]*c on abc starts at 0" $
        expectFind "[ab]*c" "abc" (0, 3)
    , testCase "(a|b)*c on bac starts at 0" $
        expectFind "(a|b)*c" "bac" (0, 3)
    ]
