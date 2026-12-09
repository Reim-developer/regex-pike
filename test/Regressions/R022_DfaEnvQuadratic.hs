-- Regression 022: DFA environment construction was
-- quadratic in the number of partition points.
--
-- Bug: the DFA alphabet partition collected boundary
-- points from every class in the program and deduplicated
-- them with a hand-rolled quicksort whose pivot choice
-- degenerates on the nearly sorted point lists that large
-- Unicode classes produce, followed by list indexing per
-- element. Compiling (?i)[^a] (about 72,000 instructions,
-- hundreds of thousands of partition points) took about
-- 57 seconds of CPU in environment construction alone,
-- although program compilation itself took about 1.5
-- seconds. State lookup by id also scanned the whole
-- state map per step, and reverse transitions scanned the
-- whole program per step.
--
-- Failing behavior: environment construction for
-- (?i)[^a] allocated quadratically many list cells in
-- degenerate quicksort partitions, and findAll over a
-- complement class rescanned the text per match.
--
-- Fix: partition points are deduplicated with the library
-- sort and a linear dedup pass; states are indexed in both
-- directions; reverse steps inspect only consuming
-- predecessors of the current state set; the forward run
-- stops once no live thread can extend the match.
--
-- The assertions are on deterministic quantities:
-- allocation during environment construction (the
-- degenerate quicksort allocated a quadratic number of
-- list cells), and DFA transition steps during repeated
-- search (rescanning to the end of the text per match
-- makes steps quadratic in the text length).
module Regressions.R022_DfaEnvQuadratic (tests) where

import Control.Monad.ST (runST)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

import AllocMeasure (allocatedDuring)
import Text.Regex.Pike
import Text.Regex.Pike.Internal
  ( SearchMode (..)
  , Stream (..)
  , VMResult (..)
  , compileProgram
  , dfaPointCount
  , dfaSteps
  , mkDFAEnv
  , newVMWorkspace
  , searchWithDFA
  , streamFor
  )

tests :: TestTree
tests =
  testGroup
    "022 DFA environment construction"
    [ testCase "complement class environment construction allocates linearly" $ do
        prog <- case compileProgram defaultOptions "(?i)[^a]" of
          Left e -> assertFailure (T.unpack (errorMessage e)) >> error "unreachable"
          Right p -> pure p
        (points, allocated) <-
          allocatedDuring (pure (dfaPointCount (mkDFAEnv prog)))
        assertBool
          ("partition points " ++ show points ++ " exceed bound 8192")
          (points <= 8192)
        assertBool
          ( "environment construction allocated "
              ++ show allocated
              ++ " bytes, bound "
              ++ show allocationBound
          )
          (allocated <= allocationBound)
    , testCase "complement classes compile and find matches" $ do
        results <- mapM compileAndFind ["(?i)[^a]", "[^a]", "\\w", "\\p{L}"]
        assertEqual "all four patterns find a match" 4 (length (filter id results))
    , testCase "findAll over complement class takes linear DFA steps" $ do
        prog <- case compileProgram defaultOptions "(?i)[^a]" of
          Left e -> assertFailure (T.unpack (errorMessage e)) >> error "unreachable"
          Right p -> pure p
        let stream = streamFor prog (TE.encodeUtf8 (T.replicate 10000 "x"))
            (matches, env) = runST $ do
              ws <- newVMWorkspace prog
              let go env pos n
                    | pos >= stLen stream = pure (n, env)
                    | otherwise = do
                        (r, env') <-
                          searchWithDFA ws env prog stream pos Unanchored True
                        case r of
                          Just res -> go env' (vmrStreamCaps res !! 1) (n + 1)
                          Nothing -> pure (n, env')
              go (mkDFAEnv prog) 0 (0 :: Int)
            bound = 4 * (stLen stream + matches)
        assertEqual "match count" 10000 matches
        assertBool
          ( "DFA steps "
              ++ show (dfaSteps env)
              ++ " exceed bound "
              ++ show bound
          )
          (dfaSteps env <= bound)
    ]
  where
    allocationBound = 16777216
    compileAndFind pat = case compile pat of
      Left e -> do
        assertFailure ("compile failed: " ++ T.unpack (errorMessage e))
        pure False
      Right re -> pure (find re "x" /= Nothing)
