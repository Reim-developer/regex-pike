-- Regression 008: match text extraction re-encoded the input.
--
-- Bug: sliceBytes took the input Text and called
-- TE.encodeUtf8 on the whole input for every slice. toMatch
-- slices the whole-match text for every match, so findAll
-- over a text with k matches performed k full UTF-8
-- encodings of the input: O(nk) work.
--
-- Failing behavior: findAll "[A-Za-z]+" over a 1.28 MB
-- corpus with 154,000 matches allocated one full input
-- encoding per match.
--
-- Fix: the UTF-8 encoding is computed once per search and
-- carried in the Match (matchInputBytes); slicing operates
-- on those bytes.
--
-- The assertion is on bytes allocated during findAll, a
-- deterministic quantity: the bug allocated the input
-- size once per match, where the fix allocates in
-- proportion to the matches and their texts. The bound
-- allows 48 KiB per match plus a linear term in the
-- input size.
module Regressions.R008_MatchTextReencode (tests) where

import Control.Exception (evaluate)
import qualified Data.Text as T
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

import AllocMeasure (allocatedDuring)
import Text.Regex.Pike

tests :: TestTree
tests =
  testGroup
    "008 match text re-encode"
    [ testCase "findAll with many matches allocates linearly" $ do
        case compile "[A-Za-z]+" of
          Left e -> assertFailure (show e)
          Right re -> do
            let txt = T.concat (replicate 100000 "hello world ")
                inputBytes = toInteger (T.length txt)
            ((total, matches), allocated) <- allocatedDuring $ do
              let ms = findAll re txt
              total <- evaluate (sum [T.length (matchText m) | m <- ms])
              pure (total, length ms)
            assertEqual "total match text length" (100000 * 10) total
            assertEqual "match count" 200000 matches
            let bound = 49152 * toInteger matches + 16 * inputBytes
            assertBool
              ( "allocated "
                  ++ show allocated
                  ++ " bytes, bound "
                  ++ show bound
              )
              (allocated <= bound)
    , testCase "groupText slices from carried bytes" $ do
        case compile "(\\w+)@(\\w+)" of
          Left e -> assertFailure (show e)
          Right re -> case find re "x user@host y" of
            Nothing -> assertFailure "expected a match"
            Just m -> do
              assertEqual "group 1" (Just "user") (groupText m 1)
              assertEqual "group 2" (Just "host") (groupText m 2)
    ]
