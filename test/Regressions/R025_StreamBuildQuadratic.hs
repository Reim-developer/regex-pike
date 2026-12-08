-- Regression 025: stream construction was quadratic.
--
-- Bug: buildStream computed per-position boundary flags by
-- indexing the code-point and char-position lists with
-- (!!), which is linear per position. Searching a
-- 100,000-character text took minutes before the VM even
-- started, although the VM step count itself was linear.
--
-- Failing behavior: runVM on (a+)+$ over 100,000 'a'
-- characters plus 'b' did not finish within two minutes;
-- measured times grew quadratically (n=20000 took about
-- 7 seconds for 20,002 steps).
--
-- Fix: flags are generated with vector indexing.
module Regressions.R025_StreamBuildQuadratic (tests) where

import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.CPUTime (getCPUTime)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)

import Text.Regex.Pike
import Text.Regex.Pike.Internal
  ( SearchMode (..)
  , Stream (..)
  , compileProgram
  , runVMCounted
  , streamFor
  )

tests :: TestTree
tests =
  testGroup
    "025 stream build"
    [ testCase "100k search completes promptly" $ do
        prog <- case compileProgram defaultOptions "(a+)+$" of
          Left e -> do
            assertBool (T.unpack (errorMessage e)) False
            error "unreachable"
          Right p -> pure p
        let txt = T.replicate 100000 "a" <> "b"
            stream = streamFor prog (TE.encodeUtf8 txt)
        t0 <- getCPUTime
        let (res, steps) =
              runVMCounted prog stream 0 (stLen stream) Unanchored False
        t1 <- steps `seq` getCPUTime
        let cpuMs = (t1 - t0) `div` 1000000000
        assertEqual "no match" Nothing res
        assertBool
          ("search took " ++ show cpuMs ++ "ms of CPU")
          (cpuMs < 5000)
    ]
