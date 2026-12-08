-- Regression 020: determinization had no state cap.
--
-- Bug: a literal run whose segment carries many distinct
-- combining marks has exponentially many mark-subset
-- configurations. Determinization explored them without a
-- cap, so compiling such a pattern was itself a denial of
-- service instead of a ProgramTooLarge error.
--
-- Failing behavior: compiling a run with 30 distinct marks
-- on one starter did not finish.
--
-- Fix: determinization stops at a state cap and marks the
-- automaton truncated; a truncated automaton carries an
-- over-cap size bound, so size estimation rejects the
-- pattern with ProgramTooLarge.
module Regressions.R020_DeterminizeCap (tests) where

import qualified Data.Text as T
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase)

import Text.Regex.Pike

tests :: TestTree
tests =
  testGroup
    "020 determinize cap"
    [ testCase "30-mark segment rejected as too large" $ do
        let marks =
              [ "\x0300", "\x0301", "\x0302", "\x0303", "\x0304"
              , "\x0305", "\x0306", "\x0307", "\x0308", "\x0309"
              , "\x030A", "\x030B", "\x030C", "\x030D", "\x030E"
              , "\x030F", "\x0310", "\x0311", "\x0312", "\x0313"
              , "\x0314", "\x0315", "\x0316", "\x0317", "\x0318"
              , "\x0319", "\x031A", "\x031B", "\x031C", "\x031D"
              ]
            pat = "a" <> T.concat marks
        case compile pat of
          Left e ->
            assertBool
              ("expected ProgramTooLarge, got " ++ T.unpack (errorMessage e))
              (isTooLarge e)
          Right _ ->
            assertBool "expected ProgramTooLarge, but pattern compiled" False
    ]
  where
    isTooLarge e = case e of
      ProgramTooLarge {} -> True
      _ -> False
