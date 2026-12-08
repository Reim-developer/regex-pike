-- Regression 010: class resolution repeated per desugared copy.
--
-- Bug: counted-repetition desugaring compiles the same class
-- expression once per copy, and resolveClass re-ran case-fold
-- closure (a scan of every fold orbit against the range set)
-- on every copy. Nested counted repeats over Unicode classes
-- under (?i:...) made compilation take seconds for a program
-- of a few hundred instructions.
--
-- Failing behavior: compiling the differential case 19578
-- pattern (seed 20261207) took ~3.2 s for 435 instructions.
--
-- Fix: resolveClass caches results by (expression, case
-- sensitivity, Unicode mode) in the compiler state, and
-- foldClose tests orbit membership by binary search.
module Regressions.R010_ClassResolutionCache (tests) where

import qualified Data.Text as T
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase)

import Text.Regex.Pike

tests :: TestTree
tests =
  testGroup
    "010 class resolution cache"
    [ testCase "nested counted repeats over folded classes compile fast" $ do
        let pat =
              ".{2,4}\\x61*[a-](?:|a\\x61|1(?: ??^\\d+(?is:(?:\\p{L}*\\W\\W+?x??)){3,}?){2,4}.+)+?"
        start <- getCurrentTime
        case compile pat of
          Left e -> error (T.unpack (errorMessage e))
          Right re -> do
            end <- isMatch re "bab" `seq` getCurrentTime
            -- The program is about 870,000 instructions
            -- (canonical-mode class automata, copied per
            -- counted repetition), so compilation takes
            -- seconds even with the cache. Without the cache
            -- each copy re-determinizes its class automaton
            -- and compilation takes minutes.
            assertBool
              ("elapsed " ++ show (diffUTCTime end start))
              (diffUTCTime end start < 15)
    , testCase "folded class still matches after caching" $ do
        case compile "(?i:\\p{L}{3,}){2,4}" of
          Left e -> error (T.unpack (errorMessage e))
          Right re ->
            assertBool "" (isMatch re "AbCdEf")
    ]
