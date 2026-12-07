{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Data.List (isInfixOf)
import Data.Maybe (isJust)
import qualified Data.ByteString as BS
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Vector as V
import Test.QuickCheck (Gen, chooseInt, elements, forAll, vectorOf)
import Test.Tasty (TestTree, defaultMain, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import Gen (Case (..), genCase)
import Regressions (regressionTests)
import Text.Regex.Pike
import Text.Regex.Pike.Internal
  ( SearchMode (..)
  , VMResult (..)
  , compileProgram
  , programSize
  , runVM
  )

main :: IO ()
main =
  defaultMain
    ( testGroup
        "regex-pike"
        [ semanticsTests
        , classTests
        , flagTests
        , errorTests
        , apiTests
        , adversarialTests
        , propertyTests
        , regressionTests
        ]
    )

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
    , expectSpan "(?i)strasse" "straße" Nothing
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
    , expectError "a{1001}" "exceeds the limit of 1000"
    , expectError "(a{1000}){1000}" "would exceed the limit"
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
    ]
  where
    stepBound pat txt =
      testCase (T.unpack pat ++ " step bound") $ do
        case compileProgram defaultOptions pat of
          Left e -> assertFailure (T.unpack (errorMessage e))
          Right prog -> do
            let bytes = TE.encodeUtf8 txt
                n = BS.length bytes
                bound = 2 * (n + 1) * programSize prog
            case runVM prog bytes 0 0 Unanchored False of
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
    ]

arbitraryPattern :: Gen T.Text
arbitraryPattern = do
  n <- chooseInt (0, 24)
  T.pack <$> vectorOf n (elements "ab()[]{}*+?|\\^$.dwsixp<>-,:=!0123456789é ")
