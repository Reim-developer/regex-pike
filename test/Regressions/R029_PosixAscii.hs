-- Regression 029: bracket POSIX classes used Unicode
-- definitions in Unicode mode.
--
-- Bug: [[:alpha:]] resolved to the UTS #18 Annex C
-- Unicode definition (Alphabetic), so it matched é and ß,
-- and [[:digit:]] matched Arabic-Indic digits. Rust regex
-- and RE2 define bracket POSIX classes as ASCII-only in
-- every mode; Unicode definitions are spelled \p{...}.
--
-- Failing behavior: 33 divergences in the Rust
-- differential (seed 20261207), all involving [[:alpha:]]
-- or [[:^digit:]] on texts containing é, ß, or
-- Arabic-Indic digits.
--
-- Fix: class resolution uses the ASCII posixClass table
-- for bracket POSIX classes in every mode. The Unicode
-- table remains only as a \p{...} value fallback.
module Regressions.R029_PosixAscii (tests) where

import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase)

import Text.Regex.Pike

tests :: TestTree
tests =
  testGroup
    "029 POSIX classes are ASCII"
    [ testCase "[[:alpha:]] does not match é" $
        assertBool "" (not (matches "[[:alpha:]]" "é"))
    , testCase "[[:alpha:]] matches x" $
        assertBool "" (matches "[[:alpha:]]" "x")
    , testCase "[[:digit:]] does not match Arabic-Indic digit" $
        assertBool "" (not (matches "[[:digit:]]" "\x0662"))
    , testCase "[[:^digit:]] matches Arabic-Indic digit" $
        assertBool "" (matches "[[:^digit:]]" "\x0662")
    , testCase "[[:word:]] does not match é" $
        assertBool "" (not (matches "[[:word:]]" "é"))
    , testCase "[[:space:]] does not match no-break space" $
        assertBool "" (not (matches "[[:space:]]" "\x00A0"))
    , testCase "\\p{Alphabetic} still matches é" $
        assertBool "" (matches "\\p{Alphabetic}" "é")
    ]
  where
    matches pat txt = case compile pat of
      Left _ -> False
      Right re -> isMatch re txt
