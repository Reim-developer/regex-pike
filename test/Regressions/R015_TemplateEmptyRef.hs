-- Regression 015: replacement template with empty group ref.
--
-- Bug: template reference parsing treated an empty name as
-- a numeric group reference (the all-digits check holds
-- vacuously) and parsed it with 'read', crashing on the
-- template "${}". A very long digit string also overflowed
-- the index parse.
--
-- Failing behavior: replace with template "${}" threw
-- "Prelude.read: no parse" instead of expanding the unknown
-- empty-named reference to the empty string (or reporting
-- it under replaceChecked).
--
-- Fix: numeric references require a non-empty digit string
-- and parse with saturation, so oversized indices stay
-- above any real group count and take the unknown-group
-- path.
module Regressions.R015_TemplateEmptyRef (tests) where

import qualified Data.Text as T
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase)

import Text.Regex.Pike

withRegex :: T.Text -> (Regex -> IO ()) -> IO ()
withRegex pat k =
  case compile pat of
    Left e -> error (show e)
    Right re -> k re

tests :: TestTree
tests =
  testGroup
    "015 template empty ref"
    [ testCase "${} expands to empty" $
        withRegex "(a+)" $ \re ->
          assertEqual "" "x[]y" (replace re "x[${}]y" "aaa")
    , testCase "${} is an error under replaceChecked" $
        withRegex "(a+)" $ \re ->
          assertEqual
            ""
            True
            (case replaceChecked re "${}" "aaa" of
               Left _ -> True
               Right _ -> False)
    , testCase "oversized index expands to empty" $
        withRegex "(a+)" $ \re ->
          assertEqual
            ""
            "xy"
            (replace re "x${99999999999999999999}y" "aaa")
    , testCase "oversized index is an error under replaceChecked" $
        withRegex "(a+)" $ \re ->
          assertEqual
            ""
            True
            (case replaceChecked re "$99999999999999999999" "aaa" of
               Left _ -> True
               Right _ -> False)
    , testCase "ordinary references still expand" $
        withRegex "(a+)(b+)" $ \re ->
          assertEqual "" "bbaa" (replace re "$2$1" "aabb")
    ]
