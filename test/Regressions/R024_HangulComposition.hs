-- Regression 024: NFC composition skipped Hangul pairs.
--
-- Bug: canonical composition only composed combining marks
-- (ccc > 0) with the preceding starter. Hangul composition
-- pairs two starters (L+V and LV+T, both ccc 0), so NFC
-- never composed jamo sequences into syllables:
-- normalizeNFC [U+1100, U+1161] returned the jamo pair
-- instead of U+AC00.
--
-- Failing behavior: 11,414 of 19,965 NormalizationTest
-- rows failed, every Hangul row among them.
--
-- Fix: composition tries the pair table (which includes
-- the algorithmic Hangul pairs) for adjacent starters,
-- composing only when no mark intervenes.
module Regressions.R024_HangulComposition (tests) where

import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase)

import Text.Regex.Pike.Internal (normalizeNFC, normalizeNFD)

tests :: TestTree
tests =
  testGroup
    "024 Hangul composition"
    [ testCase "L+V composes to LV syllable" $
        assertEqual "" [0xAC00] (normalizeNFC [0x1100, 0x1161])
    , testCase "LV+T composes to LVT syllable" $
        assertEqual "" [0xAC01] (normalizeNFC [0xAC00, 0x11A8])
    , testCase "L+V+T composes in one pass" $
        assertEqual "" [0xAC01] (normalizeNFC [0x1100, 0x1161, 0x11A8])
    , testCase "intervening mark blocks Hangul composition" $
        assertEqual
          ""
          [0x1100, 0x0301, 0x1161]
          (normalizeNFC [0x1100, 0x0301, 0x1161])
    , testCase "NFD decomposes syllables to jamo" $
        assertEqual
          ""
          [0x1100, 0x1161, 0x11A8]
          (normalizeNFD [0xAC01])
    ]
