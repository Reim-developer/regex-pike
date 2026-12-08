-- Regression 033: a bare Hangul V jamo chained to a
-- following T jamo in canonical unit boundaries.
--
-- Bug: hangulContinuation chained any V+T pair into one
-- canonical unit. V+T without a preceding L composes to
-- nothing, so the boundary between them exists in every
-- canonically equivalent form; the dot in canonical mode
-- matched V+T as one unit where two units are correct.
-- The chaining rule is stateful: V chains after L, and
-- T chains after an L+V pair.
--
-- Failing behavior: "." find-all on "ᅡᆨ" (U+1161
-- U+11A8) reported one match spanning both jamo; the
-- canonical differential reported divergences of this
-- shape (seed 20261208, case 3492).
--
-- Fix: hangulChainAt in Stream.hs checks the L+V state
-- (T chains only when the V is preceded by L).
module Regressions.R033_HangulUnitChain (tests) where

import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase)

import Text.Regex.Pike

tests :: TestTree
tests =
  testGroup
    "033 Hangul unit chaining needs L+V state"
    [ testCase "bare V+T is two units" $
        assertEqual "" [(0, 1), (1, 2)] (charSpansOf "." "\x1161\x11A8")
    , testCase "L+V+T jamo is one unit" $
        assertEqual "" [(0, 3)] (charSpansOf "." "\x1100\x1161\x11A8")
    , testCase "precomposed LV plus T is one unit" $
        assertEqual "" [(0, 2)] (charSpansOf "." "\xAC00\x11A8")
    , testCase "precomposed LVT syllable is one unit" $
        assertEqual "" [(0, 1)] (charSpansOf "." "\xAC01")
    , testCase "L+V then bare V+T is two units" $
        assertEqual
          ""
          [(0, 2), (2, 3), (3, 4)]
          (charSpansOf "." "\x1100\x1161\x1161\x11A8")
    ]
  where
    charSpansOf pat txt = case compile pat of
      Left _ -> []
      Right re -> map matchCharSpan (findAll re txt)
