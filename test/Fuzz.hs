-- | Parser and VM fuzzing properties.
--
-- Parser fuzz: arbitrary byte strings and randomly
-- mutated valid patterns must never crash or hang the
-- compiler; failures are error values. VM fuzz: random
-- pattern/text pairs from the structured generators must
-- respect the linear step bound and produce sane
-- captures (ordered, in-bounds, consistent between byte
-- and code-point spans).
module Fuzz (fuzzTests) where

import qualified Data.ByteString as BS
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Vector as V
import Test.QuickCheck (Gen, arbitrary, chooseInt, elements, forAll, vectorOf)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase)
import Test.Tasty.QuickCheck (testProperty)

import Gen (Case (..), genCanonicalCase, genCase, genFoldCase)
import Text.Regex.Pike
import Text.Regex.Pike.Internal
  ( SearchMode (..)
  , Stream (..)
  , compileProgram
  , programConfigCount
  , runVMCounted
  , streamFor
  )

fuzzTests :: TestTree
fuzzTests =
  testGroup
    "fuzzing"
    [ testProperty "parser survives arbitrary bytes" $
        forAll genBytes $ \bytes ->
          case compileBytes defaultOptions bytes of
            Left _ -> True
            Right re -> isMatch re "abc" `seq` True
    , testProperty "parser survives mutated patterns" $
        forAll genMutatedPattern $ \pat ->
          case compile pat of
            Left _ -> True
            Right re -> isMatch re "aab ßé" `seq` True
    , testProperty "VM step bound on generated cases" $
        forAll genCase $ \(Case pat txt) -> stepBoundHolds pat txt
    , testProperty "VM step bound on fold cases" $
        forAll genFoldCase $ \(Case pat txt) -> stepBoundHolds pat txt
    , testProperty "VM step bound on canonical cases" $
        forAll genCanonicalCase $ \(Case pat txt) -> stepBoundHolds pat txt
    , testProperty "capture sanity on generated cases" $
        forAll genCase $ \(Case pat txt) -> capturesSane pat txt
    , testProperty "capture sanity on canonical cases" $
        forAll genCanonicalCase $ \(Case pat txt) -> capturesSane pat txt
    , testCase "deeply nested pattern is an error, not a crash" $ do
        let pat = T.replicate 5000 "(" <> "a" <> T.replicate 5000 ")"
        assertBool "" (case compile pat of Left _ -> True; Right _ -> False)
    , testCase "very long pattern compiles or errors cleanly" $ do
        let pat = T.replicate 100000 "a"
        case compile pat of
          Left _ -> pure ()
          Right re -> assertBool "" (isMatch re (T.replicate 100000 "a"))
    ]

genBytes :: Gen BS.ByteString
genBytes = do
  n <- chooseInt (0, 200)
  BS.pack <$> vectorOf n arbitrary

-- Valid patterns with random single-character mutations:
-- insertions, deletions, and replacements from a
-- metacharacter-heavy alphabet.
genMutatedPattern :: Gen T.Text
genMutatedPattern = do
  Case pat _ <- genCase
  n <- chooseInt (0, 4)
  mutations <- vectorOf n genMutation
  pure (foldr applyMutation pat mutations)
  where
    genMutation = do
      pos <- chooseInt (0, 40)
      c <- elements ("()[]{}|*+?\\^$.-pPiI0123456789<>!=:#,x" :: String)
      kind <- elements [0, 1, 2 :: Int]
      pure (pos, c, kind)
    applyMutation (pos, c, kind) pat
      | T.null pat = T.singleton c
      | otherwise =
          let p = pos `mod` (T.length pat + 1)
              (before, after) = T.splitAt p pat
           in case kind of
                0 -> before <> T.singleton c <> after
                1 -> before <> T.drop 1 after
                _ -> before <> T.singleton c <> T.drop 1 after

stepBoundHolds :: T.Text -> T.Text -> Bool
stepBoundHolds pat txt = case compileProgram defaultOptions pat of
  Left _ -> True
  Right prog ->
    let stream = streamFor prog (TE.encodeUtf8 txt)
        bound = 2 * (stLen stream + 1) * programConfigCount prog
        (_, steps) =
          runVMCounted prog stream 0 (stLen stream) Unanchored False
     in steps <= bound

capturesSane :: T.Text -> T.Text -> Bool
capturesSane pat txt = case compile pat of
  Left _ -> True
  Right re ->
    let byteLen = BS.length (TE.encodeUtf8 txt)
        charLen = T.length txt
        sane m =
          let whole = matchSpan m
              cwhole = matchCharSpan m
              groups = V.toList (matchGroups m)
              cgroups = V.toList (matchCharGroups m)
           in spanStart whole >= 0
                && spanStart whole <= spanEnd whole
                && spanEnd whole <= byteLen
                && fst cwhole >= 0
                && fst cwhole <= snd cwhole
                && snd cwhole <= charLen
                && T.length (matchText m) == snd cwhole - fst cwhole
                && and
                  [ maybe True (\(Span s e) -> 0 <= s && s <= e && e <= byteLen) g
                  | g <- groups
                  ]
                && and
                  [ maybe True (\(s, e) -> 0 <= s && s <= e && e <= charLen) g
                  | g <- cgroups
                  ]
                && length groups == length cgroups
     in all sane (findAll re txt)
