{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Monad.ST (runST)
import Data.List (isInfixOf)
import Data.Maybe (isJust)
import qualified Data.ByteString as BS
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Vector as V
import Test.QuickCheck (Gen, chooseInt, elements, forAll, vectorOf)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Bench (BaselinePath (..), benchIngredients)
import Test.Tasty.Options (lookupOption, setOption)
import Test.Tasty.Runners (parseOptions, tryIngredients)
import Test.Tasty.Runners (NumThreads (..))
import System.Exit (exitFailure, exitSuccess)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import Fuzz (fuzzTests)
import Gen
  ( Case (..)
  , genCanonicalCase
  , genCase
  , genFoldCase
  , genFoldPair
  , genFoldRunCase
  )
import Hostile (hostileTests)
import Regressions (regressionTests)
import Text.Regex.Pike
import Data.Word (Word32)
import Text.Regex.Pike.Internal
  ( Pipeline (..)
  , Program
  , SearchMode (..)
  , Stream (..)
  , Ranges
  , VMResult (..)
  , cccOf
  , compileProgram
  , decomposeCp
  , lookupName
  , compileProgramWithDFA
  , foldChar
  , fullFold
  , complementRanges
  , decodePairs
  , decodeTriples
  , decodeWordLists
  , decodeWords
  , emptyRanges
  , graphemeBoundaries
  , intersectRanges
  , isCanonicalBoundary
  , isOrigBoundary
  , memberRanges
  , mkDFAEnv
  , mkRanges
  , newVMWorkspace
  , nextOrigBoundary
  , rangesPairs
  , searchWithDFA
  , segmentsOf
  , streamPosOfChar
  , unionRanges
  , normalizeNFC
  , normalizeNFD
  , normalizeNFKC
  , normalizeNFKD
  , pipelineCp
  , programConfigCount
  , runVM
  , sentenceBoundaries
  , streamFor
  , wordBoundaries
  )

main :: IO ()
main = do
  opts <- parseOptions benchIngredients tree
  let opts' = setOption (NumThreads 1) opts
      opts'' = case lookupOption opts' :: Maybe BaselinePath of
        Nothing ->
          setOption
            (Just (BaselinePath "test/perf-baseline.csv"))
            opts'
        Just _ -> opts'
  case tryIngredients benchIngredients opts'' tree of
    Nothing -> exitFailure
    Just act -> act >>= \ok -> if ok then exitSuccess else exitFailure
  where
    tree =
      testGroup
        "regex-pike"
        [ semanticsTests
        , classTests
        , flagTests
        , caselessTests
        , canonicalTests
        , graphemeTests
        , unicodeDataTests
        , errorTests
        , apiTests
        , adversarialTests
        , propertyTests
        , fuzzTests
        , hostileTests
        , syntaxAuditTests
        , regressionTests
        ]

mustCompile :: T.Text -> IO Regex
mustCompile pat = case compile pat of
  Left e -> assertFailure ("compile failed: " ++ T.unpack (errorMessage e))
  Right re -> pure re

findSpan :: T.Text -> T.Text -> IO (Maybe (Int, Int))
findSpan pat txt = do
  re <- mustCompile pat
  pure ((\(Span s e) -> (s, e)) . matchSpan <$> find re txt)

expectSpan :: T.Text -> T.Text -> Maybe (Int, Int) -> TestTree
expectSpan pat txt expected =
  testCase (T.unpack pat ++ " on " ++ show txt) $ do
    actual <- findSpan pat txt
    assertEqual "" expected actual

expectGroups :: T.Text -> T.Text -> [Maybe (Int, Int)] -> TestTree
expectGroups pat txt expected =
  testCase (T.unpack pat ++ " groups on " ++ show txt) $ do
    re <- mustCompile pat
    case find re txt of
      Nothing -> assertFailure "no match"
      Just m ->
        assertEqual
          ""
          expected
          [ (\(Span s e) -> (s, e)) <$> g
          | g <- V.toList (matchGroups m)
          ]

semanticsTests :: TestTree
semanticsTests =
  testGroup
    "semantics"
    [ expectSpan "a|ab" "ab" (Just (0, 1))
    , expectSpan "ab|a" "ab" (Just (0, 2))
    , expectGroups "(a|ab)(c|bcd)" "abcd" [Just (0, 4), Just (0, 1), Just (1, 4)]
    , expectGroups "(a|ab)(c|bcd)(d*)" "abcd" [Just (0, 4), Just (0, 1), Just (1, 4), Just (4, 4)]
    , expectSpan "a+?" "aaa" (Just (0, 1))
    , expectSpan "a+?b" "aaab" (Just (0, 4))
    , expectSpan "a{2,4}?" "aaaa" (Just (0, 2))
    , expectSpan "a{2,4}" "aaaa" (Just (0, 4))
    , expectSpan "a{2,}" "aaaa" (Just (0, 4))
    , expectSpan "a{3}" "aaaa" (Just (0, 3))
    , expectGroups "(a+)(b*)" "xaabby" [Just (1, 5), Just (1, 3), Just (3, 5)]
    , expectSpan "(a|b)*abb" "ababb" (Just (0, 5))
    , expectSpan "a*" "b" (Just (0, 0))
    , expectSpan "" "abc" (Just (0, 0))
    , expectSpan "a|" "b" (Just (0, 0))
    , expectSpan "^b" "ab" Nothing
    , expectSpan "^a" "ab" (Just (0, 1))
    , expectSpan "a$" "a\n" Nothing
    , expectSpan "a$" "ba" (Just (1, 2))
    , expectSpan "\\Aa" "ba" Nothing
    , expectSpan "a\\z" "a\n" Nothing
    , expectSpan "\\bword\\b" "a word here" (Just (2, 6))
    , expectSpan "\\B" "" (Just (0, 0))
    , expectSpan "\\b" "" Nothing
    , expectSpan "." "\n" Nothing
    , expectSpan "[^a]" "\n" (Just (0, 1))
    , expectSpan "a.c" "a\nc" Nothing
    , expectSpan "(?s)a.c" "a\nc" (Just (0, 3))
    , expectSpan "(?:ab)+" "ababab" (Just (0, 6))
    , expectGroups "(a)(b)?" "a" [Just (0, 1), Just (0, 1), Nothing]
    , expectSpan "x{2}{3}" "xxxxxx" (Just (0, 6))
    , expectSpan "a**" "a" (Just (0, 1))
    , expectSpan "\\Qa+b\\E" "a+b" (Just (0, 3))
    , expectSpan "\\x41\\u{42}" "AB" (Just (0, 2))
    , expectSpan "a{0}" "b" (Just (0, 0))
    , testCase "findAll empty matches" $ do
        re <- mustCompile "a*"
        assertEqual "" [(0, 0), (1, 1)]
          [(spanStart (matchSpan m), spanEnd (matchSpan m)) | m <- findAll re "b"]
    , testCase "findAll trailing empty match" $ do
        re <- mustCompile "a*"
        assertEqual "" [(0, 2)]
          [(spanStart (matchSpan m), spanEnd (matchSpan m)) | m <- findAll re "aa"]
    , testCase "named group lookup" $ do
        re <- mustCompile "(?<word>\\w+)@(?<host>\\w+)"
        case find re "user@example" of
          Nothing -> assertFailure "no match"
          Just m -> do
            assertEqual "" (Just "user") (namedGroupText m "word")
            assertEqual "" (Just "example") (namedGroupText m "host")
    , testCase "byte and char spans differ on Unicode" $ do
        re <- mustCompile "\\p{L}+"
        case find re "  héllo" of
          Nothing -> assertFailure "no match"
          Just m -> do
            assertEqual "" (Span 2 8) (matchSpan m)
            assertEqual "" (2, 7) (matchCharSpan m)
    ]

classTests :: TestTree
classTests =
  testGroup
    "classes"
    [ expectSpan "[abc]+" "cabd" (Just (0, 3))
    , expectSpan "[^abc]+" "abcde" (Just (3, 5))
    , expectSpan "[a-c]+" "abcd" (Just (0, 3))
    , expectSpan "[]a]+" "]a]b" (Just (0, 3))
    , expectSpan "[a-]+" "a-a-b" (Just (0, 4))
    , expectSpan "[a-c&&b]+" "abc" (Just (1, 2))
    , expectSpan "[a-c--b]+" "abc" (Just (0, 1))
    , expectSpan "[a-c~~b]+" "abc" (Just (0, 1))
    , expectSpan "[[a]b]+" "abba" (Just (0, 4))
    , expectSpan "[x[^y]]+" "xzx" (Just (0, 3))
    , expectSpan "[[:alpha:]]+" "123abc" (Just (3, 6))
    , expectSpan "[[:^digit:]]+" "123abc" (Just (3, 6))
    , expectSpan "\\d+" "abc123" (Just (3, 6))
    , expectSpan "\\d+" "١٢٣45" (Just (0, 8))
    , expectSpan "\\w+" "a\x200c\&b" (Just (0, 5))
    , expectSpan "\\s+" "a \t b" (Just (1, 4))
    , expectSpan "\\p{L}+" "123héllo" (Just (3, 9))
    , expectSpan "\\p{Lu}+" "abCD" (Just (2, 4))
    , expectSpan "\\p{gc=Lu}+" "abCD" (Just (2, 4))
    , expectSpan "\\p{Greek}+" "abαβγ" (Just (2, 8))
    , expectSpan "\\p{scx:Greek}" "\x0301" (Just (0, 2))
    , expectSpan "\\P{L}+" "ab12" (Just (2, 4))
    , expectSpan "\\p{age:16.0}" "😀" (Just (0, 4))
    , expectSpan "\\p{age:3.0}" "😀" Nothing
    , expectSpan "[\\d]+" "a1b2" (Just (1, 2))
    , expectSpan "[\\p{L}]+" "1ab2" (Just (1, 3))
    ]

flagTests :: TestTree
flagTests =
  testGroup
    "flags"
    [ expectSpan "(?i)hello" "say HELLO" (Just (4, 9))
    , expectSpan "(?i)s" "ſ" (Just (0, 2))
    , expectSpan "(?i)k" "K" (Just (0, 3))
    , expectSpan "(?i)strasse" "straße" (Just (0, 7))
    , expectSpan "(?i)[^a]" "A" Nothing
    , expectSpan "(?i)[^a]" "b" (Just (0, 1))
    , expectSpan "(?m)^b" "a\nb" (Just (2, 3))
    , expectSpan "(?m)a$" "a\nb" (Just (0, 1))
    , expectSpan "(?Rm)^b" "a\r\nb" (Just (3, 4))
    , expectSpan "(?Rm)a$" "a\rb" (Just (0, 1))
    , expectSpan "(?R)." "\r" Nothing
    , expectSpan "(?x)a b # comment\n c" "abc" (Just (0, 3))
    , expectSpan "(?U)a+" "aaa" (Just (0, 1))
    , expectSpan "(?-u)\\w+" "héllo" (Just (0, 1))
    , expectSpan "(?-u)\\d+" "١٢٣" Nothing
    , expectSpan "a(?i)b" "aB" (Just (0, 2))
    , expectSpan "(?i:a)b" "Ab" (Just (0, 2))
    , expectSpan "(?i:a)b" "AB" Nothing
    , testCase "options record" $ do
        case compileWith defaultOptions {optCaseInsensitive = True} "abc" of
          Left e -> assertFailure (T.unpack (errorMessage e))
          Right re -> assertBool "" (isMatch re "ABC")
    ]

errorTests :: TestTree
errorTests =
  testGroup
    "errors"
    [ expectError "[" "unclosed character class"
    , expectError "(" "unclosed group"
    , expectError "a{2,1}" "invalid repetition count range"
    , expectError "a{1000001}" "exceeds the limit of 1000000"
    , expectError "(a{100000}){100000}" "would exceed the limit"
    , expectError "\\p{Foo}" "unrecognized Unicode property"
    , expectError "(?<n>a)(?<n>b)" "duplicate capture group name"
    , expectError "[a-\\d]" "invalid range boundary"
    , expectError "*a" "repetition operator missing expression"
    , expectError "a{" "unclosed counted repetition"
    , expectError "\\x{110000}" "not a Unicode scalar value"
    , expectError "(?q)" "unrecognized flag"
    , expectError "[z-a]" "invalid character class range"
    , expectError "a\\" "incomplete escape sequence"
    , expectError "(?-u)\\p{L}" "Unicode property classes are not allowed"
    , expectUnsupported "\\1" "backreference"
    , expectUnsupported "(?=a)" "lookahead"
    , expectUnsupported "(?<=a)" "lookbehind"
    , expectUnsupported "\\Z" "\\Z"
    , expectUnsupported "(?>a)" "atomic group"
    , testCase "nesting depth cap" $ do
        let pat = T.replicate 200 "(" <> "a" <> T.replicate 200 ")"
        case compile pat of
          Left e -> assertBool "" ("nesting" `isInfixOf` T.unpack (errorMessage e))
          Right _ -> assertFailure "compiled"
    , testCase "rendered error has caret" $ do
        case compile "a[" of
          Left e -> assertBool "" ("^" `isInfixOf` T.unpack (renderError "a[" e))
          Right _ -> assertFailure "compiled"
    ]
  where
    expectError pat needle =
      testCase (T.unpack pat) $ case compile pat of
        Left e ->
          assertBool
            ("message: " ++ T.unpack (errorMessage e))
            (needle `isInfixOf` T.unpack (errorMessage e))
        Right _ -> assertFailure "compiled"
    expectUnsupported pat needle =
      testCase (T.unpack pat) $ case compile pat of
        Left (Unsupported _ feature _) ->
          assertBool "" (needle `isInfixOf` T.unpack feature)
        Left e -> assertFailure ("wrong error: " ++ T.unpack (errorMessage e))
        Right _ -> assertFailure "compiled"

apiTests :: TestTree
apiTests =
  testGroup
    "api"
    [ testCase "replace template" $ do
        re <- mustCompile "(\\d+)-(\\d+)"
        assertEqual "" "12/2026" (replace re "$2/$1" "2026-12")
    , testCase "replace named template" $ do
        re <- mustCompile "(?<y>\\d+)-(?<m>\\d+)"
        assertEqual "" "12/2026" (replace re "${m}/${y}" "2026-12")
    , testCase "replace $$ literal" $ do
        re <- mustCompile "a"
        assertEqual "" "$b" (replace re "$$" "ab")
    , testCase "replaceChecked unknown group" $ do
        re <- mustCompile "(a)"
        case replaceChecked re "$3" "a" of
          Left _ -> pure ()
          Right t -> assertFailure ("got " ++ show t)
    , testCase "replaceWith function" $ do
        re <- mustCompile "\\d+"
        assertEqual "" "a[12]b[3]"
          (replaceWith re (\m -> "[" <> matchText m <> "]") "a12b3")
    , testCase "split" $ do
        re <- mustCompile ",\\s*"
        assertEqual "" ["a", "b", "c"] (split re "a, b,c")
    , testCase "split with captures" $ do
        re <- mustCompile "(,)"
        assertEqual "" ["a", ",", "b"]
          (splitWith defaultSplitOptions {soIncludeCaptures = True} re "a,b")
    , testCase "split limit" $ do
        re <- mustCompile ","
        assertEqual "" ["a", "b"]
          (splitWith defaultSplitOptions {soLimit = Just 2} re "a,b,c")
    , testCase "fullMatch" $ do
        re <- mustCompile "a|ab"
        assertBool "" (isJust (fullMatch re "ab"))
        assertBool "" (not (isJust (fullMatch re "abc")))
    , testCase "matchAt" $ do
        re <- mustCompile "b+"
        assertBool "" (isJust (matchAt re "abb" 1))
        assertBool "" (not (isJust (matchAt re "abb" 0)))
    , testCase "findBytes invalid UTF-8" $ do
        re <- mustCompile "a"
        case findBytes re (BS.pack [0xFF]) of
          Left (InvalidUtf8 _) -> pure ()
          other -> assertFailure ("got " ++ show other)
    , testCase "groupCount and names" $ do
        re <- mustCompile "(?<a>x)(y)"
        assertEqual "" 2 (groupCount re)
        assertEqual "" [Nothing, Just "a", Nothing] (groupNames re)
    , testCase "prefilter search" $ do
        re <- mustCompile "ERROR|WARN"
        let txt = T.replicate 1000 "info line\n" <> "WARN here"
        case find re txt of
          Just m -> assertEqual "" "WARN" (matchText m)
          Nothing -> assertFailure "no match"
    , testCase "longest match option" $ do
        case compileWith defaultOptions {optLongestMatch = True} "a|ab" of
          Left e -> assertFailure (T.unpack (errorMessage e))
          Right re -> case find re "ab" of
            Just m -> assertEqual "" (Span 0 2) (matchSpan m)
            Nothing -> assertFailure "no match"
    ]

caselessTests :: TestTree
caselessTests =
  testGroup
    "caseless (UAX #21)"
    [ expectSpan "(?i)ss" "ß" (Just (0, 2))
    , expectSpan "(?i)ß" "ss" (Just (0, 2))
    , expectSpan "(?i)s" "ß" Nothing
    , expectSpan "(?i)[s]" "ß" Nothing
    , expectSpan "(?i)[ß]" "ss" (Just (0, 2))
    , expectSpan "(?i)[ß]" "ẞ" (Just (0, 3))
    , expectSpan "(?i)STRASSE" "straße" (Just (0, 7))
    , expectSpan "(?i)straße" "STRASSE" (Just (0, 7))
    , expectSpan "(?i)ﬀ" "ff" (Just (0, 2))
    , expectSpan "(?i)ff" "ﬀ" (Just (0, 3))
    , expectSpan "(?i)[k]" "K" (Just (0, 3))
    , expectSpan "(?i)Σ" "ς" (Just (0, 2))
    , expectSpan "(?i)ΟΣ" "ος" (Just (0, 4))
    , expectSpan "(?i)s{2}" "ß" Nothing
    , expectSpan "(?i)(s)(s)" "ß" Nothing
    , expectSpan "(?i)(ss)" "ß" (Just (0, 2))
    , expectSpan "(?i)ss" "ßs" (Just (0, 2))
    , expectSpan "(?i)ß" "sß" (Just (1, 3))
    , expectSpan "(?i)sss" "ßs" (Just (0, 3))
    , expectSpan "(?i)İ" "i̇" (Just (0, 3))
    , expectSpan "(?i)i̇" "İ" (Just (0, 2))
    , expectSpan "(?i)İ" "i" Nothing
    , expectSpan "(?i)ı" "I" Nothing
    , expectSpan "(?i)I" "ı" Nothing
    , expectSpan "(?i)ı" "ı" (Just (0, 2))
    , testCase "capture inside fold expansion" $ do
        re <- mustCompile "(?i)(ss)"
        case find re "ß" of
          Just m -> assertEqual "" (Just (Span 0 2)) (V.toList (matchGroups m) !! 1)
          Nothing -> assertFailure "no match"
    , testCase "simple folding option" $ do
        case compileWith defaultOptions {optFullCaseFolding = False} "(?i)ss" of
          Left e -> assertFailure (T.unpack (errorMessage e))
          Right re -> assertEqual "" Nothing (find re "ß")
    , testCase "caseFoldText" $
        assertEqual "" "strasse" (caseFoldText "Straße")
    ]

canonicalTests :: TestTree
canonicalTests =
  testGroup
    "canonical equivalence"
    [ expectSpan "é" "é" (Just (0, 3))
    , expectSpan "é" "é" (Just (0, 2))
    , expectSpan "e" "é" Nothing
    , expectSpan "[é]" "é" (Just (0, 3))
    , expectSpan "[e]" "é" Nothing
    , expectSpan "ộ" "ộ" (Just (0, 5))
    , expectSpan "ộ" "ộ" (Just (0, 5))
    , expectSpan "o" "ộ" Nothing
    , expectSpan "가" "가" (Just (0, 6))
    , expectSpan "가" "가" (Just (0, 3))
    , expectSpan "각" "각" (Just (0, 9))
    , expectSpan "Å" "Å" (Just (0, 3))
    , expectSpan "xéy" "xéy" (Just (0, 5))
    , testCase "findAll over mixed forms" $ do
        re <- mustCompile "é"
        assertEqual
          ""
          [(0, 2), (2, 5), (5, 7)]
          [(spanStart (matchSpan m), spanEnd (matchSpan m)) | m <- findAll re "ééé"]
    , testCase "canonical off option" $ do
        case compileWith defaultOptions {optCanonicalEquivalence = False} "é" of
          Left e -> assertFailure (T.unpack (errorMessage e))
          Right re -> assertEqual "" Nothing (find re "é")
    , testCase "captures align to original boundaries" $ do
        re <- mustCompile "(é)(é)"
        case find re "éé" of
          Just m ->
            assertEqual
              ""
              [Just (Span 0 5), Just (Span 0 3), Just (Span 3 5)]
              (V.toList (matchGroups m))
          Nothing -> assertFailure "no match"
    ]

graphemeTests :: TestTree
graphemeTests =
  testGroup
    "grapheme clusters"
    [ testCase "GraphemeBreakTest" $ do
        content <- readFile "data/ucd/auxiliary/GraphemeBreakTest.txt"
        let cases = parseBreakTest content
            failures =
              [ (cps, expected, actual)
              | (cps, expected) <- cases
              , let actual = graphemeBoundaries cps
              , actual /= expected
              ]
        assertBool
          ( show (length failures)
              ++ " failures of "
              ++ show (length cases)
              ++ ": "
              ++ show (take 3 failures)
          )
          (null failures)
    , testCase "WordBreakTest" $ do
        content <- readFile "data/ucd/auxiliary/WordBreakTest.txt"
        let cases = parseBreakTest content
            failures =
              [ (cps, expected, actual)
              | (cps, expected) <- cases
              , let actual = wordBoundaries cps
              , actual /= expected
              ]
        assertBool
          ( show (length failures)
              ++ " failures of "
              ++ show (length cases)
              ++ ": "
              ++ show (take 3 failures)
          )
          (null failures)
    , testCase "SentenceBreakTest" $ do
        content <- readFile "data/ucd/auxiliary/SentenceBreakTest.txt"
        let cases = parseBreakTest content
            failures =
              [ (cps, expected, actual)
              | (cps, expected) <- cases
              , let actual = sentenceBoundaries cps
              , actual /= expected
              ]
        assertBool
          ( show (length failures)
              ++ " failures of "
              ++ show (length cases)
              ++ ": "
              ++ show (take 3 failures)
          )
          (null failures)
    , testCase "graphemeClusters" $
        assertEqual
          ""
          ["é", "x", "🇻🇳", "a"]
          (graphemeClusters "éx🇻🇳a")
    , testCase "grapheme mode dot matches cluster" $ do
        case compileWith defaultOptions {optGraphemeClusters = True} "." of
          Left e -> assertFailure (T.unpack (errorMessage e))
          Right re ->
            assertEqual
              ""
              [(0, 3), (3, 4)]
              [(spanStart (matchSpan m), spanEnd (matchSpan m)) | m <- findAll re "éx"]
    , testCase "grapheme mode atoms align to clusters" $ do
        case compileWith defaultOptions {optGraphemeClusters = True} "́" of
          Left e -> assertFailure (T.unpack (errorMessage e))
          Right re -> assertEqual "" Nothing (find re "é")
    , testCase "\\X matches cluster" $ do
        re <- mustCompile "\\X"
        assertEqual "" (Just (Span 0 3)) (matchSpan <$> find re "éx")
    ]

-- Parse a UAX #29 break test file: lines of hex code
-- points separated by ÷ (break) and × (no break).
parseBreakTest :: String -> [([Word32], [Bool])]
parseBreakTest content =
  [ (cps, breaks)
  | line <- lines content
  , let stripped = takeWhile (/= '#') line
  , not (null (words stripped))
  , let tokens = words stripped
  , let cps = map (read . ("0x" ++)) (filter isCpToken tokens)
  , let breaks = map (== "÷") (filter isMarkToken tokens)
  , length breaks == length cps + 1
  ]
  where
    isCpToken t = t /= "÷" && t /= "×"
    isMarkToken t = t == "÷" || t == "×"

unicodeDataTests :: TestTree
unicodeDataTests =
  testGroup
    "unicode data"
    [ testCase "hyphen-sensitive name pairs resolve by hyphen" $ do
        assertEqual "" [0x0F68] (lookupName "TIBETAN LETTER A")
        assertEqual "" [0x0F60] (lookupName "TIBETAN LETTER -A")
        assertEqual "" [0x11A50] (lookupName "SOYOMBO LETTER A")
        assertEqual "" [0x11A7A] (lookupName "SOYOMBO LETTER -A")
    , testCase "loose name matching ignores case and separators" $ do
        assertEqual "" [0x41] (lookupName "latin capital letter a")
        assertEqual "" [0x41] (lookupName "LATIN_CAPITAL_LETTER_A")
    , testCase "computed and label names resolve" $ do
        assertEqual "" [0xAC00] (lookupName "HANGUL SYLLABLE GA")
        assertEqual "" [0x07] (lookupName "control-0007")
        assertEqual "" [] (lookupName "NO SUCH NAME XYZ")
    , testCase "CaseFolding full mappings exhaustive" $ do
        content <- readFile "data/ucd/CaseFolding.txt"
        let entries = parseCaseFolding content
            failures =
              [ (cp, expected, actual)
              | (cp, expected) <- entries
              , let actual = fullFold cp
              , actual /= expected
              ]
        assertBool
          ( show (length failures)
              ++ " failures of "
              ++ show (length entries)
              ++ ": "
              ++ show (take 3 failures)
          )
          (null failures)
    , testCase "CaseFolding simple mappings exhaustive" $ do
        content <- readFile "data/ucd/CaseFolding.txt"
        let entries = parseCaseFoldingSimple content
            failures =
              [ (cp, expected, actual)
              | (cp, expected) <- entries
              , let actual = foldChar cp
              , actual /= expected
              ]
        assertBool
          ( show (length failures)
              ++ " failures of "
              ++ show (length entries)
              ++ ": "
              ++ show (take 3 failures)
          )
          (null failures)
    , testCase "pipeline output at most 4 over all code points" $ do
        let failures =
              [ (cp, out)
              | cp <- [0 .. 0x10FFFF]
              , let out = pipelineCp PipeCaseless cp
              , length out > 4 || null out
              ]
        assertBool (show (take 3 failures)) (null failures)
    , testCase "NormalizationTest invariants" $ do
        content <- readFile "data/ucd/NormalizationTest.txt"
        let rows = parseNormalizationTest content
            failures =
              [ row
              | row@(c1, c2, c3, c4, c5) <- rows
              , not
                  ( normalizeNFC c1 == c2
                      && normalizeNFC c2 == c2
                      && normalizeNFC c3 == c2
                      && normalizeNFD c1 == c3
                      && normalizeNFD c2 == c3
                      && normalizeNFD c3 == c3
                      && normalizeNFC c4 == c4
                      && normalizeNFC c5 == c4
                      && normalizeNFD c4 == c5
                      && normalizeNFD c5 == c5
                      && normalizeNFKC c1 == c4
                      && normalizeNFKD c1 == c5
                  )
              ]
        assertBool
          ( show (length failures)
              ++ " failures of "
              ++ show (length rows)
              ++ ": "
              ++ show (take 3 failures)
          )
          (null failures)
    ]

-- Full fold per CaseFolding.txt: F mapping when present,
-- else C mapping, else identity.
parseCaseFolding :: String -> [(Word32, [Word32])]
parseCaseFolding content =
  [ (cp, expected)
  | (cp, status, mapping) <- parsed
  , status == "F" || (status == "C" && cp `notElem` fCps)
  , let expected = mapping
  ]
  where
    parsed = parseCaseFoldingLines content
    fCps = [cp | (cp, "F", _) <- parsed]

parseCaseFoldingSimple :: String -> [(Word32, Word32)]
parseCaseFoldingSimple content =
  [ (cp, expected)
  | (cp, status, mapping) <- parsed
  , status == "S" || (status == "C" && cp `notElem` sCps)
  , let expected = case mapping of
          [x] -> x
          _ -> cp
  ]
  where
    parsed = parseCaseFoldingLines content
    sCps = [cp | (cp, "S", _) <- parsed]

parseCaseFoldingLines :: String -> [(Word32, String, [Word32])]
parseCaseFoldingLines content =
  [ (read ("0x" ++ cpS), status, map (read . ("0x" ++)) (words mappingS))
  | line <- lines content
  , let stripped = takeWhile (/= '#') line
  , [cpS, status, mappingS] <- [map trim (splitOn ';' stripped)]
  , not (null cpS)
  ]
  where
    trim = reverse . dropWhile (== ' ') . reverse . dropWhile (== ' ')
    splitOn c s = case break (== c) s of
      (a, _ : rest) -> a : splitOn c rest
      (a, []) -> [a]

parseNormalizationTest ::
  String -> [([Word32], [Word32], [Word32], [Word32], [Word32])]
parseNormalizationTest content =
  [ (col 0, col 1, col 2, col 3, col 4)
  | line <- lines content
  , let stripped = takeWhile (/= '#') line
  , let fields = splitOn ';' stripped
  , length fields >= 5
  , let col i = map ((read :: String -> Word32) . ("0x" ++)) (words (fields !! i))
  , not (null (col 0))
  ]
  where
    splitOn c s = case break (== c) s of
      (a, _ : rest) -> a : splitOn c rest
      (a, []) -> [a]

adversarialTests :: TestTree
adversarialTests =
  testGroup
    "adversarial"
    [ stepBound "(a+)+$" (T.replicate 10000 "a" <> "b")
    , stepBound "(x+x+)+y" (T.replicate 10000 "x")
    , stepBound "(a|aa)+$" (T.replicate 10000 "a" <> "b")
    , stepBound "(a*)*b" (T.replicate 10000 "a")
    , stepBound "([a-zA-Z]+)*$" (T.replicate 10000 "a" <> "!")
    , stepBound "(a+)+$" (T.replicate 100000 "a" <> "b")
    , stepBoundStream "(?i)(ß|ss)+$" (T.replicate 5000 "s" <> "b")
    , stepBoundStream "(?i)(ß|ss)+$" (T.replicate 5000 "ß" <> "b")
    , stepBoundStream "(?i)(s|ß)+$" (T.replicate 5000 "ß" <> "b")
    , stepBoundStream "(?i)ß+$" (T.replicate 10000 "s" <> "b")
    , stepBoundStream "(é|é)+$" (T.replicate 5000 "é" <> "x")
    , stepBoundStream "(é|é)+$" (T.replicate 5000 "é" <> "x")
    , stepBoundStream "(á|à)+$" (T.replicate 5000 "á" <> "x")
    , stepBoundStream "[^a]+$" (T.replicate 5000 "é" <> "a")
    ]
  where
    stepBound pat txt =
      testCase (T.unpack pat ++ " step bound") $ do
        case compileProgram defaultOptions pat of
          Left e -> assertFailure (T.unpack (errorMessage e))
          Right prog -> do
            let bytes = TE.encodeUtf8 txt
                stream = streamFor prog bytes
                n = BS.length bytes
                bound = 2 * (n + 1) * programConfigCount prog
            case runVM prog stream 0 (stLen stream) Unanchored False of
              Just res ->
                assertBool
                  ("steps " ++ show (vmrSteps res) ++ " > " ++ show bound)
                  (vmrSteps res <= bound)
              Nothing -> do
                re <- mustCompile pat
                assertBool "" (not (isMatch re txt))
    -- Bound in stream positions: the Pike VM visits each
    -- program counter at most once per stream position, so
    -- steps stay within a small constant of
    -- streamLength * programConfigCount even when folds expand
    -- the stream.
    stepBoundStream pat txt =
      testCase (T.unpack pat ++ " stream step bound") $ do
        case compileProgram defaultOptions pat of
          Left e -> assertFailure (T.unpack (errorMessage e))
          Right prog -> do
            let bytes = TE.encodeUtf8 txt
                stream = streamFor prog bytes
                bound = 2 * (stLen stream + 1) * programConfigCount prog
            case runVM prog stream 0 (stLen stream) Unanchored False of
              Just res ->
                assertBool
                  ("steps " ++ show (vmrSteps res) ++ " > " ++ show bound)
                  (vmrSteps res <= bound)
              Nothing -> do
                re <- mustCompile pat
                assertBool "" (not (isMatch re txt))

propertyTests :: TestTree
propertyTests =
  testGroup
    "properties"
    [ testProperty "findAll spans ordered and valid" $
        forAll genCase $ \(Case pat txt) ->
          case compile pat of
            Left _ -> True
            Right re ->
              let ms = findAll re txt
                  spans = [(spanStart (matchSpan m), spanEnd (matchSpan m)) | m <- ms]
                  nonOverlap =
                    and [e1 <= s2 | ((_, e1), (s2, _)) <- zip spans (drop 1 spans)]
                  inBounds =
                    all
                      (\(s, e) -> 0 <= s && s <= e && e <= BS.length (TE.encodeUtf8 txt))
                      spans
                  charConsistent =
                    all
                      (\m -> T.length (matchText m) == snd (matchCharSpan m) - fst (matchCharSpan m))
                      ms
               in nonOverlap && inBounds && charConsistent
    , testProperty "isMatch agrees with find" $
        forAll genCase $ \(Case pat txt) ->
          case compile pat of
            Left _ -> True
            Right re -> isMatch re txt == isJust (find re txt)
    , testProperty "find is head of findAll" $
        forAll genCase $ \(Case pat txt) ->
          case compile pat of
            Left _ -> True
            Right re ->
              case (find re txt, findAll re txt) of
                (Nothing, []) -> True
                (Just a, b : _) -> matchSpan a == matchSpan b
                _ -> False
    , testProperty "replace $0 is identity" $
        forAll genCase $ \(Case pat txt) ->
          case compile pat of
            Left _ -> True
            Right re -> replace re "$0" txt == txt
    , testProperty "split pieces and matches reconstruct input" $
        forAll genCase $ \(Case pat txt) ->
          case compile pat of
            Left _ -> True
            Right re ->
              let pieces = split re txt
                  ms = findAll re txt
                  total =
                    sum (map (BS.length . TE.encodeUtf8) pieces)
                      + sum [spanEnd (matchSpan m) - spanStart (matchSpan m) | m <- ms]
               in total == BS.length (TE.encodeUtf8 txt)
    , testProperty "compile never crashes on arbitrary patterns" $
        forAll arbitraryPattern $ \pat ->
          case compile pat of
            Left _ -> True
            Right re -> isMatch re "abc" `seq` True
    , testProperty "fullMatch spans whole text" $
        forAll genCase $ \(Case pat txt) ->
          case compile pat of
            Left _ -> True
            Right re -> case fullMatch re txt of
              Nothing -> True
              Just m ->
                spanStart (matchSpan m) == 0
                  && spanEnd (matchSpan m) == BS.length (TE.encodeUtf8 txt)
    , testProperty "DFA search agrees with VM search" $
        forAll genCase $ \(Case pat txt) ->
          dfaAgrees pat txt
    , testProperty "DFA agrees on fold cases" $
        forAll genFoldCase $ \(Case pat txt) ->
          dfaAgrees pat txt
    , testProperty "DFA agrees on canonical cases" $
        forAll genCanonicalCase $ \(Case pat txt) ->
          dfaAgrees pat txt
    , testProperty "canonical metamorphic: NFD text" $
        forAll genCanonicalCase $ \(Case pat txt) ->
          canonicalMetamorphic pat txt (cpsToText (normalizeNFD (textToCps txt)))
    , testProperty "canonical metamorphic: NFC text" $
        forAll genCanonicalCase $ \(Case pat txt) ->
          canonicalMetamorphic pat txt (cpsToText (normalizeNFC (textToCps txt)))
    , testProperty "Ranges union is a commutative idempotent monoid" $
        forAll genRangesTriple $ \(a, b, c) ->
          unionRanges a (unionRanges b c) == unionRanges (unionRanges a b) c
            && unionRanges a b == unionRanges b a
            && unionRanges a a == a
            && unionRanges a emptyRanges == a
            && a <> b == unionRanges a b
            && mempty == emptyRanges
    , testProperty "Ranges complement is an involution" $
        forAll genRanges $ \r ->
          complementRanges (complementRanges r) == r
    , testProperty "Ranges intersection distributes over union" $
        forAll genRangesTriple $ \(a, b, c) ->
          intersectRanges a (unionRanges b c)
            == unionRanges (intersectRanges a b) (intersectRanges a c)
    , testProperty "Ranges membership agrees with pair list" $
        forAll genRanges $ \r ->
          forAll (chooseInt (0, 0x110000)) $ \n ->
            let cp = fromIntegral n
             in memberRanges r cp
                  == any (\(lo, hi) -> cp >= lo && cp <= hi) (rangesPairs r)
    , testProperty "mkRanges is idempotent on its output" $
        forAll genRanges $ \r -> mkRanges (rangesPairs r) == r
    , testProperty "packed table decoders round-trip" $
        forAll genWordList $ \ws ->
          decodeWords (encodeWords ws) == ws
            && decodePairs (encodeWords ws) == pairsOf ws
            && decodeTriples (encodeWords ws) == triplesOf ws
            && decodeWordLists (encodeWordLists ws) == wordListsOf ws
    , testProperty "segments are mark-multiset invariant" $
        forAll genCanonicalCase $ \(Case _ txt) ->
          let cps = concatMap decomposeCp (textToCps txt)
           in segmentsOf cps == segmentsOf (reverseMarks cps)
    , testProperty "fold idempotence" $
        forAll genFoldRunCase $ \(Case _ txt) ->
          caseFoldText (caseFoldText txt) == caseFoldText txt
            && all
              (\cp -> foldChar (foldChar cp) == foldChar cp)
              (textToCps txt)
    , testProperty "caseless run matching is fold equality" $
        forAll genFoldPair $ \(a, b) ->
          -- With canonical equivalence off, a literal run
          -- matches a text exactly when their full folds
          -- are equal as sequences: runs consume whole
          -- feeds, so "ss" matches ß and "s" does not.
          case compileWith
            defaultOptions {optCanonicalEquivalence = False}
            ("(?i:" <> escapeRun a <> ")") of
            Left _ -> False
            Right re ->
              isJust (fullMatch re b)
                == (concatMap fullFold (textToCps a) == concatMap fullFold (textToCps b))
    ]

-- Canonical-equivalence metamorphism, stated per search
-- position over stream spans. Matching runs on the
-- decomposed stream, which is the same for canonically
-- equivalent texts up to mark order. A match is
-- reportable in a text only when its match and capture
-- boundaries are original boundaries of that text (exact
-- spans); a boundary inside a decomposition of one text
-- (a Hangul jamo boundary, or a capture starting inside a
-- decomposed character) has no exact span there, so such
-- a match is not reported, and it can also block later
-- matches in findAll order. The metamorphic law is
-- therefore per aligned start position: searching both
-- texts from a stream position that is an original
-- boundary in both gives the same stream spans, unless
-- the winning match in one text has a boundary that is
-- not an original boundary in the other. Every empty
-- match sits on a canonical+original boundary.
canonicalMetamorphic :: T.Text -> T.Text -> T.Text -> Bool
canonicalMetamorphic pat txt other = case compileProgram defaultOptions pat of
  Left _ -> True
  Right prog ->
    let streamA = streamFor prog (TE.encodeUtf8 txt)
        streamB = streamFor prog (TE.encodeUtf8 other)
        starts =
          [ p
          | p <- [0 .. stLen streamA]
          , isOrigBoundary streamA p
          , isOrigBoundary streamB p
          ]
        search stream p = runST $ do
          ws <- newVMWorkspace prog
          fst
            <$> searchWithDFA
              ws
              (mkDFAEnv prog)
              prog
              stream
              p
              Unanchored
              False
        capsOf res = vmrStreamCaps <$> res
        aligned stream caps =
          all
            ( \x -> x < 0 || isOrigBoundary stream x
            )
            caps
        agree p =
          let ra = capsOf (search streamA p)
              rb = capsOf (search streamB p)
           in ra == rb
                || maybe False (not . aligned streamB) ra
                || maybe False (not . aligned streamA) rb
     in stLen streamA == stLen streamB
          && all agree starts
          && emptyOnBoundaries streamA (allMatches txt)
          && emptyOnBoundaries streamB (allMatches other)
  where
    allMatches t = case compile pat of
      Left _ -> []
      Right re -> findAll re t

emptyOnBoundaries :: Stream -> [Match] -> Bool
emptyOnBoundaries stream ms =
  all
    ( \m ->
        spanStart (matchSpan m) /= spanEnd (matchSpan m)
          || let pos = streamPosOfChar stream (fst (matchCharSpan m))
              in isCanonicalBoundary stream pos
                   && isOrigBoundary stream pos
    )
    ms

genRanges :: Gen Ranges
genRanges = do
  n <- chooseInt (0, 6)
  pairs <- vectorOf n genPair
  pure (mkRanges pairs)
  where
    genPair = do
      lo <- chooseInt (0, 0x2FFF)
      len <- chooseInt (0, 200)
      pure (fromIntegral lo, fromIntegral (lo + len))

genRangesTriple :: Gen (Ranges, Ranges, Ranges)
genRangesTriple = (,,) <$> genRanges <*> genRanges <*> genRanges

genWordList :: Gen [Word32]
genWordList = do
  n <- chooseInt (0, 40)
  vectorOf n (fromIntegral <$> chooseInt (0, 0x10FFFF))

encodeWords :: [Word32] -> T.Text
encodeWords = T.intercalate " " . map (T.pack . show)

pairsOf :: [Word32] -> [(Word32, Word32)]
pairsOf (a : b : rest) = (a, b) : pairsOf rest
pairsOf _ = []

triplesOf :: [Word32] -> [(Word32, Word32, Word32)]
triplesOf (a : b : c : rest) = (a, b, c) : triplesOf rest
triplesOf _ = []

encodeWordLists :: [Word32] -> T.Text
encodeWordLists = encodeWords . encodeGroups
  where
    encodeGroups [] = []
    encodeGroups (cp : rest) =
      let (ws, rest') = splitAt 2 rest
       in cp : fromIntegral (length ws) : ws ++ encodeGroups rest'

wordListsOf :: [Word32] -> [(Word32, [Word32])]
wordListsOf [] = []
wordListsOf (cp : rest) =
  let (ws, rest') = splitAt 2 rest
   in (cp, ws) : wordListsOf rest'

-- Reverse the marks within each segment of a decomposed
-- sequence; segment multiset equality must be unaffected.
reverseMarks :: [Word32] -> [Word32]
reverseMarks [] = []
reverseMarks (c : cs)
  | cccOf c == 0 =
      let (marks, rest) = span (\x -> cccOf x /= 0) cs
       in c : reverse marks ++ reverseMarks rest
  | otherwise =
      let (marks, rest) = span (\x -> cccOf x /= 0) (c : cs)
       in reverse marks ++ reverseMarks rest

-- Escape a literal string for use as a pattern run.
escapeRun :: T.Text -> T.Text
escapeRun = T.concatMap escapeCp
  where
    escapeCp c
      | c `elem` ("\\.^$|?*+()[]{}" :: String) = "\\" <> T.singleton c
      | otherwise = T.singleton c

textToCps :: T.Text -> [Word32]
textToCps = map (fromIntegral . fromEnum) . T.unpack

cpsToText :: [Word32] -> T.Text
cpsToText = T.pack . map (toEnum . fromIntegral)

-- | Public API (DFA on) against direct VM search (DFA off).
dfaAgrees :: T.Text -> T.Text -> Bool
dfaAgrees pat txt =
  case (compile pat, compileProgramWithDFA False defaultOptions pat) of
    (Right re, Right prog) ->
      let bytes = TE.encodeUtf8 txt
          viaApi =
            [ (spanStart (matchSpan m), spanEnd (matchSpan m))
            | m <- findAll re txt
            ]
          direct = directSpans prog bytes
       in viaApi == direct
    _ -> True

directSpans :: Program -> BS.ByteString -> [(Int, Int)]
directSpans prog bytes = go 0 Nothing
  where
    stream = streamFor prog bytes
    go pos lastEnd =
      case runVM prog stream pos (stLen stream) Unanchored False of
        Nothing -> []
        Just res ->
          let s = headOr0 (vmrStreamCaps res)
              e = headOr0 (drop 1 (vmrStreamCaps res))
              span' = (headOr0 (vmrByteCaps res), headOr0 (drop 1 (vmrByteCaps res)))
              advance le
                | e >= stLen stream = []
                | otherwise = go (nextOrigBoundary stream e) le
           in if s == e && lastEnd == Just e
                then advance lastEnd
                else
                  span' :
                    if s == e
                      then advance (Just e)
                      else go e (Just e)
    headOr0 (x : _) = x
    headOr0 [] = 0

arbitraryPattern :: Gen T.Text
arbitraryPattern = do
  n <- chooseInt (0, 24)
  T.pack <$> vectorOf n (elements "ab()[]{}*+?|\\^$.dwsixp<>-,:=!0123456789é ")
syntaxAuditTests :: TestTree
syntaxAuditTests =
  testGroup
    "syntax audit (Rust regex 1.13.2)"
    [ testCase name (check pat rust ours)
    | (name, pat, rust, ours) <- auditTable
    ]
  where
    check pat rust ours =
      assertEqual
        ("rust=" ++ show rust)
        ours
        ( case
            compileWith
              defaultOptions
                { optCanonicalEquivalence = False
                , optFullCaseFolding = False
                }
              pat of
            Left _ -> False
            Right _ -> True
        )

-- Construct-by-construct syntax coverage against Rust
-- regex 1.13.2 (oracle-verified 2026-12-08). Fields:
-- construct, pattern, Rust accepts, regex-pike accepts.
-- Divergences where regex-pike accepts and Rust
-- rejects are documented in docs/api.md: string
-- literals in classes (UTS #18 RL2.3), block
-- properties, property value globs, literal quoting
-- with \\Q...\\E, and the bare script value Unknown.
auditTable :: [(String, T.Text, Bool, Bool)]
auditTable =
  [ ("nested class [a[b]]", "[a[b]]", True, True)
  , ("nested class [[a][b]]", "[[a][b]]", True, True)
  , ("intersection [a-z&&[^e]]", "[a-z&&[^e]]", True, True)
  , ("intersection [[a-z]&&[^e]]", "[[a-z]&&[^e]]", True, True)
  , ("intersection [a&&b]", "[a&&b]", True, True)
  , ("subtraction [a-z--b]", "[a-z--b]", True, True)
  , ("subtraction [a-z-[b]]", "[a-z-[b]]", True, True)
  , ("class range [a-z]", "[a-z]", True, True)
  , ("negated class [^a]", "[^a]", True, True)
  , ("empty class []", "[]", False, False)
  , ("class []a]", "[]a]", True, True)
  , ("class [^]", "[^]", False, False)
  , ("class [a-]", "[a-]", True, True)
  , ("class [-a]", "[-a]", True, True)
  , ("class [z-a] error", "[z-a]", False, False)
  , ("class [a-\\d] error", "[a-\\d]", False, False)
  , ("class with \\d", "[\\d]", True, True)
  , ("class with \\p{L}", "[\\p{L}]", True, True)
  , ("POSIX [:alpha:]", "[[:alpha:]]", True, True)
  , ("POSIX negated [:^alpha:]", "[[:^alpha:]]", True, True)
  , ("string literal \\q{ab} in class", "[\\q{ab}]", False, True)
  , ("\\p{L}", "\\p{L}", True, True)
  , ("\\pL", "\\pL", True, True)
  , ("\\p{Letter}", "\\p{Letter}", True, True)
  , ("\\p{gc=L}", "\\p{gc=L}", True, True)
  , ("\\p{gc:L}", "\\p{gc:L}", True, True)
  , ("\\p{gc!=L}", "\\p{gc!=L}", True, True)
  , ("\\p{sc=Greek}", "\\p{sc=Greek}", True, True)
  , ("\\p{scx=Greek}", "\\p{scx=Greek}", True, True)
  , ("\\p{Greek}", "\\p{Greek}", True, True)
  , ("\\p{InBasic_Latin}", "\\p{InBasic_Latin}", False, True)
  , ("\\p{blk=Basic_Latin}", "\\p{blk=Basic_Latin}", False, True)
  , ("\\p{age:16.0}", "\\p{age:16.0}", True, True)
  , ("\\p{Alpha}", "\\p{Alpha}", True, True)
  , ("\\p{Any}", "\\p{Any}", True, True)
  , ("\\p{ASCII}", "\\p{ASCII}", True, True)
  , ("\\P{L}", "\\P{L}", True, True)
  , ("\\p{^L}", "\\p{^L}", False, False)
  , ("\\p{Name=ABC}", "\\p{Name=ABC}", False, False)
  , ("\\p{gc=L*} glob", "\\p{gc=L*}", False, True)
  , ("\\p{unknown}", "\\p{unknown}", False, True)
  , ("\\b", "\\bfoo\\b", True, True)
  , ("\\B", "\\Bfoo", True, True)
  , ("\\b{start}", "\\b{start}foo", True, True)
  , ("\\b{end}", "foo\\b{end}", True, True)
  , ("\\b{start-half}", "\\b{start-half}foo", True, True)
  , ("\\b{end-half}", "foo\\b{end-half}", True, True)
  , ("\\b{word}", "\\b{word}foo", False, False)
  , ("\\<", "\\<foo", True, True)
  , ("\\>", "foo\\>", True, True)
  , ("\\A", "\\Afoo", True, True)
  , ("\\z", "foo\\z", True, True)
  , ("\\Z", "foo\\Z", False, False)
  , ("\\G", "\\Gfoo", False, False)
  , ("^ $", "^foo$", True, True)
  , ("(?m)^foo$", "(?m)^foo$", True, True)
  , ("(?i)foo", "(?i)foo", True, True)
  , ("(?s).", "(?s).", True, True)
  , ("(?x)a b", "(?x)a b # comment", True, True)
  , ("(?U)a+", "(?U)a+", True, True)
  , ("(?R).", "(?R).", True, True)
  , ("(?u)\\d", "(?u)\\d", True, True)
  , ("(?-u)\\d", "(?-u)\\d", True, True)
  , ("(?-i)a", "(?-i)a", True, True)
  , ("(?i:a)b", "(?i:a)b", True, True)
  , ("(?P<n>a)", "(?P<n>a)", True, True)
  , ("(?<n>a)", "(?<n>a)", True, True)
  , ("(?'n'a)", "(?'n'a)", False, False)
  , ("duplicate group names", "(?<n>a)|(?<n>b)", False, False)
  , ("noncapturing (?:a)", "(?:a)", True, True)
  , ("a{2,3}", "a{2,3}", True, True)
  , ("a{2,}", "a{2,}", True, True)
  , ("a{,3}", "a{,3}", False, False)
  , ("a{2,3}?", "a{2,3}?", True, True)
  , ("a*?", "a*?", True, True)
  , ("a*+", "a*+", True, True)
  , ("a{100000}", "a{100000}", True, True)
  , ("(a{2}){3}", "(a{2}){3}", True, True)
  , ("a{", "a{", False, False)
  , ("a{2", "a{2", False, False)
  , ("\\d \\D \\s \\S \\w \\W", "\\d\\D\\s\\S\\w\\W", True, True)
  , ("\\h", "\\h", False, False)
  , ("\\v", "\\v", True, True)
  , ("\\x41", "\\x41", True, True)
  , ("\\x{41}", "\\x{41}", True, True)
  , ("\\u0041", "\\u0041", True, True)
  , ("\\u{41}", "\\u{41}", True, True)
  , ("\\U00000041", "\\U00000041", True, True)
  , ("\\0", "\\0", False, False)
  , ("\\12", "\\12", False, False)
  , ("\\a \\f \\t \\n \\r", "\\a\\f\\t\\n\\r", True, True)
  , ("\\Q..\\E", "\\Qa+b\\E", False, True)
  , ("backreference \\1", "(a)\\1", False, False)
  , ("backreference \\k<n>", "(?<n>a)\\k<n>", False, False)
  , ("lookahead (?=)", "a(?=b)", False, False)
  , ("neg lookahead (?!)", "a(?!b)", False, False)
  , ("lookbehind (?<=)", "(?<=a)b", False, False)
  , ("neg lookbehind (?<!)", "(?<!a)b", False, False)
  , ("atomic (?>)", "(?>a)", False, False)
  , ("comment (?#)", "a(?#note)b", False, False)
  , ("empty alternation (a|)", "(a|)", True, True)
  , ("empty alternation (|a)", "(|a)", True, True)
  , ("\\b inside class", "[\\b]", False, False)
  , ("\\x{110000} error", "\\x{110000}", False, False)
  , ("[^\\p{L}]", "[^\\p{L}]", True, True)
  , ("literal }", "a}b", True, True)
  , ("literal ]", "a]b", True, True)
  , ("(?i)[a-z]", "(?i)[a-z]", True, True)
  , ("a** error", "a**", True, True)
  , ("*a error", "*a", False, False)
  , ("(a error", "(a", False, False)
  , ("a) error", "a)", False, False)
  , ("[a error", "[a", False, False)
  , ("(?P<>a) error", "(?P<>a)", False, False)
  , ("(?<1a>a)", "(?<1a>a)", False, False)
  , ("\\p{}", "\\p{}", False, False)
  , ("\\x{} error", "\\x{}", False, False)
  , ("\\xZZ error", "\\xZZ", False, False)
  , ("[\\x00-\\x{10FFFF}]", "[\\x00-\\x{10FFFF}]", True, True)
  ]
