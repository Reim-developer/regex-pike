-- Regression 016: ASCII case-fold closure added nothing.
--
-- Bug: foldCloseAscii bound the fold partner of each ASCII
-- letter to c' but emitted (c, c), duplicating ranges
-- already present instead of adding the partner. In
-- non-Unicode mode, case-insensitive classes therefore
-- matched only the written case.
--
-- Failing behavior: compileWith (optUnicode = False)
-- "(?i)[a]" did not match "A". The warning that exposed
-- it was an unused-match warning on c' under -Werror.
--
-- Fix: emit (c', c') for each fold partner.
module Regressions.R016_AsciiFoldClose (tests) where

import qualified Data.Text as T
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase)

import Text.Regex.Pike

asciiCi :: T.Text -> Regex
asciiCi pat =
  case compileWith defaultOptions {optUnicode = False} pat of
    Left e -> error (show e)
    Right re -> re

tests :: TestTree
tests =
  testGroup
    "016 ascii fold close"
    [ testCase "(?i)[a] matches A in ASCII mode" $
        assertEqual "" True (isMatch (asciiCi "(?i)[a]") "A")
    , testCase "(?i)[k] matches K in ASCII mode" $
        assertEqual "" True (isMatch (asciiCi "(?i)[k]") "K")
    , testCase "(?i)[A-Z] matches lowercase in ASCII mode" $
        assertEqual "" True (isMatch (asciiCi "(?i)[A-Z]") "q")
    , testCase "(?i)[^a] excludes A in ASCII mode" $
        assertEqual "" False (isMatch (asciiCi "(?i)[^a]") "A")
    , testCase "case-sensitive [a] still excludes A" $
        assertEqual "" False (isMatch (asciiCi "[a]") "A")
    , testCase "(?i)[a] matches A in Unicode mode" $
        case compile "(?i)[a]" of
          Left e -> error (show e)
          Right re -> assertEqual "" True (isMatch re "A")
    , testCase "(?i)[k] matches KELVIN SIGN in Unicode mode" $
        case compile "(?i)[k]" of
          Left e -> error (show e)
          Right re -> assertEqual "" True (isMatch re "\8490")
    ]
