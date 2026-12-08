-- Regression 008: match text extraction re-encoded the input.
--
-- Bug: sliceBytes took the input Text and called
-- TE.encodeUtf8 on the whole input for every slice. toMatch
-- slices the whole-match text for every match, so findAll
-- over a text with k matches performed k full UTF-8
-- encodings of the input: O(nk) work.
--
-- Failing behavior: findAll "[A-Za-z]+" over a 1.28 MB
-- corpus with 154,000 matches took ~13 s; the encoding
-- dominated the matching.
--
-- Fix: the UTF-8 encoding is computed once per search and
-- carried in the Match (matchInputBytes); slicing operates
-- on those bytes.
--
-- The time bound separates the two complexity classes, not
-- machine speeds: the bug measured ~13 s on this input,
-- the fix ~2 s on an unloaded machine. The bound is 6 s so
-- shared CI runners do not flake on load.
module Regressions.R008_MatchTextReencode (tests) where

import qualified Data.Text as T
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)

import Text.Regex.Pike

tests :: TestTree
tests =
  testGroup
    "008 match text re-encode"
    [ testCase "findAll with many matches is not quadratic" $ do
        case compile "[A-Za-z]+" of
          Left e -> error (show e)
          Right re -> do
            let txt = T.concat (replicate 100000 "hello world ")
            start <- getCurrentTime
            let total = sum [T.length (matchText m) | m <- findAll re txt]
            end <- total `seq` getCurrentTime
            assertEqual "" (100000 * 10) total
            assertBool
              ("elapsed " ++ show (diffUTCTime end start))
              (diffUTCTime end start < 6)
    , testCase "groupText slices from carried bytes" $ do
        case compile "(\\w+)@(\\w+)" of
          Left e -> error (show e)
          Right re -> case find re "x user@host y" of
            Nothing -> error "expected a match"
            Just m -> do
              assertEqual "" (Just "user") (groupText m 1)
              assertEqual "" (Just "host") (groupText m 2)
    ]
