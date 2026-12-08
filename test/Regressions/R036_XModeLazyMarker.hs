-- Regression 036: in x-mode, whitespace between a
-- quantifier and its lazy marker made the marker parse
-- as a separate optional quantifier.
--
-- Bug: parseGreed checked for the lazy @?@ without
-- skipping x-mode whitespace first. For @{2} ?@ the
-- greed parse saw the space and reported Greedy; the
-- repeat loop then skipped the space, saw @?@, and
-- wrapped the repeat in an optional quantifier, turning
-- the lazy exact repeat @{2}?@ into @({2})?@. Rust
-- @regex@ ignores x-mode whitespace at the token level,
-- so @{2} ?@ is the lazy @{2}?@.
--
-- Failing behavior: (?x)(D{3} ?) matched the empty
-- text; the Rust differential reported the divergence
-- at seed 42, case 13810 (minimized to this shape).
module Regressions.R036_XModeLazyMarker (tests) where

import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase)

import Text.Regex.Pike

tests :: TestTree
tests =
  testGroup
    "036 x-mode lazy marker binds across whitespace"
    [ testCase "counted repeat with spaced lazy marker needs its count" $
        assertEqual "" [] (textsOf "(?x)(D{3} ?)" "")
    , testCase "counted repeat with spaced lazy marker matches its count" $
        assertEqual "" ["DDD"] (textsOf "(?x)(D{3} ?)" "DDD")
    , testCase "star with spaced lazy marker is lazy, not optional-star" $
        assertEqual "" ["", "", ""] (textsOf "(?x)a* ?" "aa")
    , testCase "plus with spaced lazy marker still needs one" $
        assertEqual "" [] (textsOf "(?x)a+ ?" "")
    ]
  where
    textsOf pat txt = case compile pat of
      Left _ -> []
      Right re -> map matchText (findAll re txt)
