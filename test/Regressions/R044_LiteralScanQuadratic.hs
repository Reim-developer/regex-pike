-- Regression 044: required-literal occurrence search was
-- quadratic when a literal was absent.
--
-- Bug: the prefilter searched for each required literal
-- separately and took the earliest occurrence. A literal
-- absent from the text rescanned the remaining text on
-- every search, so findAll over a corpus containing only
-- some of the literals (WARN lines, no ERROR) degraded
-- quadratically.
--
-- Failing behavior: candidate scans for @ERROR|WARN@
-- over 4000 WARN-only blocks examined the remaining
-- corpus once per search for the absent literal.
--
-- Fix: scan once for the next position whose code point
-- starts any required literal, then verify the literals
-- at that position.
--
-- The assertion is on stream code points examined by
-- candidate scans, a deterministic quantity: a single
-- scan examines each position a bounded number of
-- times, where per-literal search examined the
-- remaining corpus per search.
module Regressions.R044_LiteralScanQuadratic (tests) where

import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

import Text.Regex.Pike
import Text.Regex.Pike.Internal
  ( Program (..)
  , Stream (..)
  , compileProgram
  , findCandidateCounted
  , mkFirstSet
  , streamFor
  )

tests :: TestTree
tests =
  testGroup
    "044 literal scan quadratic"
    [ testCase "candidate scans over WARN-only corpus examine linearly" $ do
        prog <- case compileProgram defaultOptions "ERROR|WARN" of
          Left e -> assertFailure (T.unpack (errorMessage e)) >> error "unreachable"
          Right p -> pure p
        let block = "2026-12-09 10:00:00 WARN disk almost full on node 7\n"
            corpus = T.replicate 4000 block
            stream = streamFor prog (TE.encodeUtf8 corpus)
            firstSet = mkFirstSet (progFirstCps prog)
            (candidates, examined) = scanAll 0 0 0
            scanAll pos acc n =
              case findCandidateCounted
                stream
                firstSet
                (progPrefixes prog)
                (progLiteral prog)
                (const True)
                pos
                (stLen stream) of
                (Nothing, ex) -> (n, acc + ex)
                (Just c, ex) -> scanAll (c + 1) (acc + ex) (n + 1)
            bound = 2 * stLen stream + 16 * candidates
        assertEqual "candidate count" 4000 candidates
        assertBool
          ( "code points examined "
              ++ show examined
              ++ " exceed bound "
              ++ show bound
          )
          (examined <= bound)
    , testCase "findAll over WARN-only corpus finds every match" $ do
        case compile "ERROR|WARN" of
          Left e -> assertFailure (T.unpack (errorMessage e))
          Right re -> do
            let block = "2026-12-09 10:00:00 WARN disk almost full on node 7\n"
                corpus = T.replicate 4000 block
            assertEqual "match count" 4000 (length (findAll re corpus))
    , testCase "both literals still found" $ do
        case compile "ERROR|WARN" of
          Left e -> assertFailure (T.unpack (errorMessage e))
          Right re ->
            assertEqual
              "match spans"
              [Span 0 5, Span 6 10]
              (map matchSpan (findAll re "ERROR WARN"))
    ]
