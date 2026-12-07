-- Regression 004: findAll reported a spurious empty match
-- immediately after a non-empty match.
--
-- Bug: findAll emitted every empty match it found, including
-- an empty match starting exactly where the preceding
-- non-empty match ended. The reference semantics (Rust
-- regex find_iter) skip an empty match whose end equals the
-- end of the preceding match and advance by one code point.
--
-- Failing behavior: findAll "a*" "aa" returned [(0,2),(2,2)]
-- instead of [(0,2)]; differential case 46 likewise gained
-- a trailing empty match.
--
-- Fix: findAll tracks the end of the last reported match;
-- an empty match ending there is skipped.
module Regressions.R004_FindAllEmptyAfterMatch (tests) where

import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase)

import Text.Regex.Pike

spans :: [Match] -> [(Int, Int)]
spans ms = [(spanStart (matchSpan m), spanEnd (matchSpan m)) | m <- ms]

tests :: TestTree
tests =
  testGroup
    "004 findAll empty match after match"
    [ testCase "a* on aa has no trailing empty" $ do
        case compile "a*" of
          Left e -> error (show e)
          Right re -> assertEqual "" [(0, 2)] (spans (findAll re "aa"))
    , testCase "a* on ba has no trailing empty" $ do
        case compile "a*" of
          Left e -> error (show e)
          Right re -> assertEqual "" [(0, 0), (1, 2)] (spans (findAll re "ba"))
    , testCase "empty match after non-empty is skipped mid-text" $ do
        -- At offset 2 the leftmost-first match of a*|b is the
        -- empty a* match (2,2), not (2,3): the a* alternative
        -- outranks b. That empty match ends where the previous
        -- match ended, so it is skipped and iteration resumes
        -- at offset 3. Verified against the Rust oracle.
        case compile "a*|b" of
          Left e -> error (show e)
          Right re -> assertEqual "" [(0, 2), (3, 3)] (spans (findAll re "aab"))
    ]
