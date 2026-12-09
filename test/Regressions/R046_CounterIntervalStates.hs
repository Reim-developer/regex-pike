-- Regression 046: unbounded counter intervals grew a
-- DFA state per input position.
--
-- Bug: forward DFA counter configurations carried the
-- exact count interval, whose upper endpoint grew with
-- the input position for unbounded counters. Adversarial
-- patterns such as (x+x+)+y built a distinct DFA state
-- per position and fell back to the Pike VM after
-- spending the whole state budget.
--
-- Failing behavior: (x+x+)+y over 100000 x's built a
-- DFA state per position before falling back.
--
-- Fix: clamp unbounded counter intervals at the minimum
-- in forward and reverse transitions; counts at or above
-- the minimum are behaviorally identical for end-finding
-- and leftmost-start search.
--
-- The assertion is on the DFA state count, a
-- deterministic quantity: with clamped intervals the
-- search reuses a constant number of states (3 measured),
-- where the bug built one state per input position.
module Regressions.R046_CounterIntervalStates (tests) where

import Control.Monad.ST (runST)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

import Text.Regex.Pike
import Text.Regex.Pike.Internal
  ( SearchMode (..)
  , compileProgram
  , dfaFwdStateCount
  , dfaSteps
  , mkDFAEnv
  , newVMWorkspace
  , searchWithDFA
  , stLen
  , streamFor
  )

tests :: TestTree
tests =
  testGroup
    "046 counter interval states"
    [ testCase "(x+x+)+y search reuses DFA states" $ do
        prog <- case compileProgram defaultOptions "(x+x+)+y" of
          Left e -> assertFailure (T.unpack (errorMessage e)) >> error "unreachable"
          Right p -> pure p
        let txt = T.replicate 100000 "x"
            stream = streamFor prog (TE.encodeUtf8 txt)
            (result, env) = runST $ do
              ws <- newVMWorkspace prog
              searchWithDFA ws (mkDFAEnv prog) prog stream 0 Unanchored True
        assertEqual "no match" Nothing result
        assertBool
          ( "forward DFA states "
              ++ show (dfaFwdStateCount env)
              ++ " exceed bound 64"
          )
          (dfaFwdStateCount env <= 64)
        assertBool
          ( "DFA steps "
              ++ show (dfaSteps env)
              ++ " exceed bound "
              ++ show (2 * (stLen stream + 1))
          )
          (dfaSteps env <= 2 * (stLen stream + 1))
    , testCase "(x+x+)+y still matches" $ do
        case compile "(x+x+)+y" of
          Left e -> assertFailure (T.unpack (errorMessage e))
          Right re ->
            assertEqual
              "match span"
              (Just (Span 0 4))
              (matchSpan <$> find re "xxxy")
    ]
