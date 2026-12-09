-- Regression 040: DFA transition-cache size checks were
-- quadratic in the number of cached transitions.
--
-- Bug: every forward and reverse DFA cache miss called
-- IntMap.size on the whole transition cache. IntMap.size
-- traverses the map, so building many transitions cost
-- quadratic time even though each individual transition
-- construction was bounded.
--
-- Failing behavior: find for a{100000} over 100000 a's
-- built one bounded counter transition per count while
-- every cache miss rescanned the cache.
--
-- Fix: maintain the forward and reverse transition-cache
-- cardinalities in DFAEnv and update each counter only
-- when a new transition is inserted. The same round
-- hoisted the counter-exit table out of reverseClosure
-- (it was rebuilt on every reverse transition), keyed
-- DFA state buckets by hash in an IntMap, carried the
-- empty-configuration observation in the forward cache
-- entry, and stopped the reverse run at an empty
-- reverse state.
--
-- The assertion is on cache entries examined by size
-- queries, a deterministic quantity: a maintained
-- cardinality examines one entry per miss, so examined
-- entries stay within twice the transition count, where
-- traversal examined the whole cache per miss.
module Regressions.R040_DfaCacheSizeQuadratic (tests) where

import Control.Monad.ST (runST)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

import Text.Regex.Pike
import Text.Regex.Pike.Internal
  ( SearchMode (..)
  , VMResult (..)
  , compileProgram
  , dfaCacheWork
  , dfaFwdTransitionCount
  , dfaRevTransitionCount
  , mkDFAEnv
  , newVMWorkspace
  , searchWithDFA
  , streamFor
  )

tests :: TestTree
tests =
  testGroup
    "040 DFA cache size quadratic"
    [ testCase "a{100000} find does not rescan the DFA cache" $ do
        prog <- case compileProgram defaultOptions "a{100000}" of
          Left e -> assertFailure (T.unpack (errorMessage e)) >> error "unreachable"
          Right p -> pure p
        let txt = T.replicate 100000 "a"
            stream = streamFor prog (TE.encodeUtf8 txt)
            (result, env) = runST $ do
              ws <- newVMWorkspace prog
              searchWithDFA ws (mkDFAEnv prog) prog stream 0 Unanchored False
            transitions =
              dfaFwdTransitionCount env + dfaRevTransitionCount env
            bound = 2 * transitions + 1024
        assertEqual
          "match span"
          (Just [0, 100000])
          (vmrStreamCaps <$> result)
        assertBool
          ("transitions built " ++ show transitions ++ " below 90000")
          (transitions >= 90000)
        assertBool
          ( "cache entries examined "
              ++ show (dfaCacheWork env)
              ++ " exceed bound "
              ++ show bound
          )
          (dfaCacheWork env <= bound)
    , testCase "reverse run stops at an empty reverse state" $ do
        case compile "ab" of
          Left e -> assertFailure (T.unpack (errorMessage e))
          Right re ->
            assertEqual
              "match span"
              (Just (Span 99998 100000))
              (matchSpan <$> find re (T.replicate 99998 "x" <> "ab"))
    ]
