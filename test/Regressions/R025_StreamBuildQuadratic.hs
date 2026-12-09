-- Regression 025: stream construction was quadratic.
--
-- Bug: buildStream computed per-position boundary flags by
-- indexing the code-point and char-position lists with
-- (!!), which is linear per position. Searching a
-- 100,000-character text took minutes before the VM even
-- started, although the VM step count itself was linear.
--
-- Failing behavior: stream construction for a
-- 100,000-character text performed a list traversal per
-- position.
--
-- Fix: flags are generated with vector indexing.
--
-- The assertions are on deterministic quantities: the
-- indexing operations performed while constructing the
-- boundary flags stay within a constant factor of the
-- stream length (vector reads are O(1) per position,
-- where list indexing traversed the list per position),
-- and the VM step count stays within the linear bound
-- $2(n+1)m$.
module Regressions.R025_StreamBuildQuadratic (tests) where

import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

import Text.Regex.Pike
import Text.Regex.Pike.Internal
  ( SearchMode (..)
  , Stream (..)
  , compileProgram
  , programConfigCount
  , runVMCounted
  , streamFor
  )

tests :: TestTree
tests =
  testGroup
    "025 stream build"
    [ testCase "100k search builds the stream in linear work" $ do
        prog <- case compileProgram defaultOptions "(a+)+$" of
          Left e -> assertFailure (T.unpack (errorMessage e)) >> error "unreachable"
          Right p -> pure p
        let txt = T.replicate 100000 "\233" <> "b"
            stream = streamFor prog (TE.encodeUtf8 txt)
            (res, steps) =
              runVMCounted prog stream 0 (stLen stream) Unanchored False
            workBound = 16 * (stLen stream + 1)
            stepBound = 2 * (stLen stream + 1) * programConfigCount prog
        assertEqual "no match" Nothing res
        assertBool
          ( "stream build work "
              ++ show (stBuildWork stream)
              ++ " exceeds bound "
              ++ show workBound
          )
          (stBuildWork stream <= workBound)
        assertBool
          ( "VM steps "
              ++ show steps
              ++ " exceed bound "
              ++ show stepBound
          )
          (steps <= stepBound)
    ]
