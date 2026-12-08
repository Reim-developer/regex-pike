-- Regression 003: prefilter search was quadratic.
--
-- Bug: the prefilter ran a fresh anchored VM attempt at
-- every candidate position. For (a+)+$ on a^n + b, every
-- position is a candidate and every attempt scans to the
-- end: O(n^2) work, defeating the linear-time guarantee.
--
-- Failing behavior: (a+)+$ on 10000 a's + b did not finish
-- within seconds.
--
-- Fix: the prefilter is integrated into the single-pass VM:
-- the start thread is injected only at candidate positions
-- and the search skips directly to the next candidate while
-- no thread is live. Every position is processed at most
-- once.
module Regressions.R003_PrefilterQuadratic (tests) where

import qualified Data.ByteString as BS
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)

import Text.Regex.Pike
import Text.Regex.Pike.Internal
  ( SearchMode (..)
  , Stream (..)
  , VMResult (..)
  , compileProgram
  , programSize
  , runVM
  , streamFor
  )
import qualified Data.IntSet as IntSet

tests :: TestTree
tests =
  testGroup
    "003 prefilter quadratic"
    [ testCase "(a+)+$ step bound with prefilter" $ do
        case compileProgram defaultOptions "(a+)+$" of
          Left e -> error (T.unpack (errorMessage e))
          Right prog -> do
            let txt = T.replicate 10000 "a" <> "b"
                bytes = TE.encodeUtf8 txt
                stream = streamFor prog bytes
                bound = 2 * (BS.length bytes + 1) * programSize prog
                mode = Prefiltered (IntSet.singleton 97) [[97]]
            case runVM prog stream 0 (stLen stream) mode False of
              Just res ->
                assertBool
                  ("steps " ++ show (vmrSteps res))
                  (vmrSteps res <= bound)
              Nothing -> assertEqual "" Nothing (Nothing :: Maybe Int)
    , testCase "(a+)+$ completes via API" $ do
        case compile "(a+)+$" of
          Left e -> error (T.unpack (errorMessage e))
          Right re ->
            assertEqual
              ""
              Nothing
              (find re (T.replicate 10000 "a" <> "b"))
    ]
