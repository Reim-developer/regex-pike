-- Regression 048: CCC property resolution scanned the
-- whole code-point space through a Map lookup.
--
-- Bug: cccOf used a Data.Map lookup, and cccValueRanges
-- resolved \p{ccc=N} by testing every code point from 0
-- to 0x10FFFF against cccOf: over a million Map lookups
-- per distinct CCC class compile.
--
-- Failing behavior: compiling twenty patterns with
-- distinct \p{ccc=N} classes took seconds of CPU in
-- class resolution alone.
--
-- Fix: cccOf binary-searches unboxed vectors built
-- from the CCC table, and cccValueRanges derives its
-- ranges from the table entries directly (gaps between
-- nonzero entries for ccc=0).
--
-- The performance assertions are tasty-bench benchmarks
-- against test/perf-baseline.csv: each threshold is the
-- geometric mean of the fixed and buggy compile costs.
-- The ranges-equality case pins the derivation itself:
-- the buggy implementation produced correct ranges, so
-- equality is a correctness guard, and the benchmarks
-- carry the performance teeth.
module Regressions.R048_CccLookupScan (tests) where

import Data.Maybe (fromJust)
import qualified Data.Text as T
import Test.Tasty (TestTree, localOption, mkTimeout, testGroup)
import Test.Tasty.Bench (FailIfSlower (..), bench, nf)
import Test.Tasty.HUnit (assertEqual, assertFailure, testCase)

import Text.Regex.Pike
import Text.Regex.Pike.Internal
  ( cccOf
  , cccValueRanges
  , compileProgram
  , programSize
  , rangesPairs
  )

cccValues :: [Int]
cccValues =
  [ 230, 220, 202, 216, 232, 240, 233, 234, 222, 228
  , 1, 7, 9, 10, 27, 35, 36, 84, 91, 103
  ]

cccPattern :: Int -> T.Text
cccPattern n = "\\p{ccc=" <> T.pack (show n) <> "}"

compileSize :: T.Text -> Int
compileSize = either (const 0) programSize . compileProgram defaultOptions

-- | Ranges for a CCC value derived independently in
-- the test: scan cccOf over the code-point space and
-- collect the runs where it equals the value.
derivedRanges :: Int -> [(Int, Int)]
derivedRanges n = go 0 Nothing []
  where
    go cp cur acc
      | cp > 0x10FFFF = reverse (close cur acc)
      | fromIntegral (cccOf (fromIntegral cp)) == n = case cur of
          Nothing -> go (cp + 1) (Just (cp, cp)) acc
          Just (lo, _) -> go (cp + 1) (Just (lo, cp)) acc
      | otherwise = go (cp + 1) Nothing (close cur acc)
    close Nothing acc = acc
    close (Just r) acc = r : acc

perfBench :: String -> [Int] -> TestTree
perfBench name values =
  localOption (FailIfSlower 0) $
    localOption (mkTimeout (120 * 1000000)) $
      bench name $
        nf (sum . map (compileSize . cccPattern)) values

tests :: TestTree
tests =
  testGroup
    "048 CCC lookup scan"
    [ perfBench "ccc=230 compiles" [230]
    , perfBench "twenty distinct CCC classes compile" cccValues
    , testCase "cccValueRanges agrees with a cccOf scan" $
        mapM_
          ( \n ->
              assertEqual
                ("ccc=" ++ show n)
                (derivedRanges n)
                (map (\(a, b) -> (fromIntegral a, fromIntegral b)) (rangesPairs (fromJust (cccValueRanges n))))
          )
          [0, 1, 9, 84, 230, 240]
    , testCase "absent CCC value resolves to Nothing" $
        assertEqual "ccc=254" Nothing (cccValueRanges 254)
    , testCase "cccOf spot values" $ do
        assertEqual "U+0300" 230 (cccOf 0x0300)
        assertEqual "U+094D" 9 (cccOf 0x094D)
        assertEqual "a" 0 (cccOf 0x61)
    , testCase "CCC classes match their members" $ do
        checkMatch "\\p{ccc=230}" "\x0300" (Just (Span 0 2))
        checkMatch "\\p{ccc=230}" "a" Nothing
        checkMatch "\\p{ccc=0}" "a" (Just (Span 0 1))
        checkMatch "\\p{ccc=0}" "\x0300" Nothing
        checkMatch "\\p{ccc=9}" "\x094D" (Just (Span 0 3))
    ]
  where
    checkMatch pat input expected = case compile pat of
      Left e -> assertFailure (T.unpack (errorMessage e))
      Right re ->
        assertEqual
          (T.unpack pat ++ " on " ++ show input)
          expected
          (matchSpan <$> find re input)
