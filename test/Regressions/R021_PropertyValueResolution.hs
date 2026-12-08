-- Regression 021: enumerated property values failed to
-- resolve for Script_Extensions, Indic_Conjunct_Break, and
-- Block.
--
-- Bug: three independent resolution gaps. (1)
-- Script_Extensions has no section in
-- PropertyValueAliases.txt, so its generated alias map was
-- empty and the plain-value lookup short-circuited instead
-- of matching value names loosely; \p{scx=Greek} was
-- rejected. (2) The generator read Indic_Conjunct_Break
-- values under the long property name, but
-- DerivedCoreProperties.txt lists them under the short name
-- InCB, so only the default value existed; \p{InCB=Linker}
-- was rejected. (3) Block value names in Blocks.txt use
-- spaces (Basic Latin) while the alias table canonicalizes
-- to underscores (Basic_Latin), and the lookup compared
-- spellings exactly; \p{blk=Basic_Latin} was rejected.
--
-- Failing behavior: all three patterns above failed to
-- compile with "unrecognized Unicode property".
--
-- Fix: value resolution matches loosely after alias
-- canonicalization, Script_Extensions reuses the Script
-- value aliases, and the generator reads InCB under its
-- short name.
module Regressions.R021_PropertyValueResolution (tests) where

import qualified Data.Text as T
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase)

import Text.Regex.Pike

expectFind :: T.Text -> T.Text -> Maybe (Int, Int) -> IO ()
expectFind pat txt expected = case compile pat of
  Left e ->
    assertEqual
      ("compile failed: " ++ T.unpack (errorMessage e))
      expected
      Nothing
  Right re ->
    assertEqual
      ""
      expected
      ((\(Span s e) -> (s, e)) . matchSpan <$> find re txt)

tests :: TestTree
tests =
  testGroup
    "021 property value resolution"
    [ testCase "scx long value matches combining acute" $
        expectFind "\\p{scx=Greek}" "\x0301" (Just (0, 2))
    , testCase "scx short value matches combining acute" $
        expectFind "\\p{scx=Grek}" "\x0301" (Just (0, 2))
    , testCase "scx colon form matches combining acute" $
        expectFind "\\p{scx:Greek}" "\x0301" (Just (0, 2))
    , testCase "InCB Linker matches virama" $
        expectFind "\\p{InCB=Linker}" "\x094D" (Just (0, 3))
    , testCase "InCB Extend matches combining acute" $
        expectFind "\\p{InCB=Extend}" "\x0301" (Just (0, 2))
    , testCase "blk long value matches ASCII" $
        expectFind "\\p{blk=Basic_Latin}" "a" (Just (0, 1))
    , testCase "blk short value matches ASCII" $
        expectFind "\\p{blk=ASCII}" "a" (Just (0, 1))
    , testCase "In prefix names a block" $
        expectFind "\\p{InBasic_Latin}" "a" (Just (0, 1))
    ]
