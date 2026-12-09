-- | Hostile-regex attack suite.
--
-- Patterns from the catastrophic-backtracking literature,
-- fold-expansion adversaries for caseless mode, deeply
-- nested groups and classes, very long patterns and
-- inputs, and empty-match loops. Counted-repetition
-- attacks run at n=5000: expansion makes the program
-- itself large (about 600,000 instructions), so wall time
-- grows quadratically in n for any NFA-simulation engine
-- while the step bound stays linear in n*m. Each case
-- asserts that
-- the Pike VM step count stays within the linear bound
-- $2(n'+1)m$ (stream length $n'$, program size $m$) and
-- that the public API agrees on the result. A bound
-- violation is a bug: it gets a teeth-verified regression
-- in test/Regressions/.
module Hostile (hostileTests) where

import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase)

import Text.Regex.Pike
import Text.Regex.Pike.Internal
  ( SearchMode (..)
  , Stream (..)
  , compileProgram
  , programConfigCount
  , programSize
  , runVMCounted
  , streamFor
  )

hostileTests :: TestTree
hostileTests =
  testGroup
    "hostile regex attacks"
    [ attack "(a+)+$" (rep 100000 "a" <> "b") False
    , attack "(a|aa)+$" (rep 100000 "a" <> "b") False
    , attack "^(a|a?)+$" (rep 100000 "a" <> "b") False
    , attack "(x+x+)+y" (rep 100000 "x") False
    , attack "((a+)+)+$" (rep 100000 "a" <> "b") False
    , attack "(a*)*b" (rep 100000 "a") False
    , attack "^([a-zA-Z]+)*$" (rep 100000 "a" <> "!") False
    , attack "^(a|ab|abc|abcd)*$" (rep 50000 "abcd" <> "e") False
    , attack "(a+)+$" (rep 100000 "a") True
    , attack "(?i)(ß|ss)+$" (rep 50000 "s" <> "b") False
    , attack "(?i)(ß|ss)+$" (rep 50000 "ß" <> "b") False
    , attack "(?i)(s|ß)+$" (rep 50000 "ß" <> "b") False
    , attack "(?i)ß+$" (rep 100000 "s" <> "b") False
    , attack "(?i)(ﬀ|ff)+$" (rep 50000 "f" <> "b") False
    , attack "(é|é)+$" (rep 50000 "é" <> "x") False
    , attack "(é|é)+$" (rep 50000 "e\x0301" <> "x") False
    , attack "[^a]+$" (rep 50000 "é" <> "a") False
    , attack "(?i)[^a]+$" (rep 5000 "é" <> "a") False
    , attack ".*.*.*.*b" (rep 100000 "a") False
    , attack "(.*)*b" (rep 50000 "a") False
    , attack "a{0,100000}b" (rep 5000 "a") False
    , attack "(a{500}){200}b" (rep 5000 "a") False
    , attack deeplyNestedGroups (rep 10000 "a" <> "b") False
    , attack deeplyNestedClasses "b" False
    , attack longAlternation (rep 10000 "a" <> "b") False
    , attack "(a?)*b" (rep 100000 "a") False
    , attack "()+b" (rep 100000 "a") False
    , attack "(a|)*b" (rep 100000 "a") False
    ]
  where
    rep = T.replicate
    deeplyNestedGroups =
      T.replicate 60 "(" <> "a+" <> T.replicate 60 ")" <> "$"
    deeplyNestedClasses =
      "[" <> T.replicate 40 "[a" <> "]" <> T.replicate 40 "]" <> "+$"
    longAlternation =
      "("
        <> T.intercalate "|" [rep k "a" | k <- [1 .. 60]]
        <> ")+$"

-- | Run one attack: the VM step count must stay within
-- the linear bound, and the public API must agree with
-- the expected match existence.
attack :: T.Text -> T.Text -> Bool -> TestTree
attack pat txt expectedMatch =
  testCase (T.unpack pat ++ " n=" ++ show (T.length txt)) $ do
    prog <- case compileProgram defaultOptions pat of
      Left e -> do
        _ <- assertFailure ("compile failed: " ++ T.unpack (errorMessage e))
        error "unreachable"
      Right p -> pure p
    let stream = streamFor prog (TE.encodeUtf8 txt)
        bound = 2 * (stLen stream + 1) * programConfigCount prog
        (res, steps) =
          runVMCounted prog stream 0 (stLen stream) Unanchored False
    assertBool
      ( "steps "
          ++ show steps
          ++ " exceed bound "
          ++ show bound
          ++ " (m="
          ++ show (programSize prog)
          ++ ")"
      )
      (steps <= bound)
    assertBool "VM match existence" ((res /= Nothing) == expectedMatch)
    case compile pat of
      Left e -> assertFailure (T.unpack (errorMessage e))
      Right re -> assertBool "API match existence" (isMatch re txt == expectedMatch)
