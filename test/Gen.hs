-- | Grammar-based pattern and text generators shared by the
-- property tests and the differential harness.
module Gen
  ( genPattern
  , genText
  , genCase
  , Case (..)
  ) where

import qualified Data.Text as T
import Test.QuickCheck

data Case = Case
  { casePattern :: !T.Text
  , caseText :: !T.Text
  }
  deriving (Eq, Show)

genCase :: Gen Case
genCase = Case <$> genPattern <*> genText

-- | Patterns over the supported syntax: literals, classes,
-- quantifiers, alternation, groups, anchors, and inline flags.
genPattern :: Gen T.Text
genPattern = sized $ \size -> genAlt (min size 6)

genAlt :: Int -> Gen T.Text
genAlt depth = do
  n <- frequency [(7, pure 1), (2, pure 2), (1, pure 3)]
  branches <- vectorOf n (genConcat depth)
  pure (T.intercalate "|" branches)

genConcat :: Int -> Gen T.Text
genConcat depth = do
  n <- chooseInt (0, 4)
  parts <- vectorOf n (genRepeat depth)
  pure (T.concat parts)

genRepeat :: Int -> Gen T.Text
genRepeat depth = do
  atom <- genAtom depth
  frequency
    [ (5, pure atom)
    , (2, quantifier atom "*")
    , (2, quantifier atom "+")
    , (1, quantifier atom "?")
    , (2, counted atom)
    ]
  where
    quantifier atom q = do
      lazyMark <- elements ["", "?"]
      pure (atom <> q <> lazyMark)
    counted atom = do
      n <- chooseInt (0, 3)
      form <- elements ["exact", "open", "range" :: T.Text]
      lazyMark <- elements ["", "?"]
      let body = case form of
            "exact" -> "{" <> showT n <> "}"
            "open" -> "{" <> showT n <> ",}"
            _ -> "{" <> showT n <> "," <> showT (n + 2) <> "}"
      pure (atom <> body <> lazyMark)
    showT = T.pack . show

genAtom :: Int -> Gen T.Text
genAtom depth
  | depth <= 0 = genLeaf
  | otherwise =
      frequency
        [ (6, genLeaf)
        , (2, genGroup)
        , (1, genScopedFlags)
        ]
  where
    genGroup = do
      inner <- genAlt (depth - 1)
      suffix <- elements ["a", "b", "c", "d", "e", "f", "g", "h"]
      kind <-
        elements
          ["(", "(?:", "(?<g" <> suffix <> ">", "(?P<h" <> suffix <> ">"]
      pure (kind <> inner <> ")")
    genScopedFlags = do
      flags <- elements ["i", "m", "s", "x", "U", "im", "is"]
      inner <- genAlt (depth - 1)
      pure ("(?" <> flags <> ":" <> inner <> ")")

genLeaf :: Gen T.Text
genLeaf =
  frequency
    [ (6, elements ["a", "b", "c", "x", "é", "ß", " ", "1"])
    , (1, pure ".")
    , (2, genClass)
    , (2, elements ["\\d", "\\w", "\\s", "\\D", "\\W", "\\S"])
    , (1, elements ["\\p{L}", "\\p{Lu}", "\\p{Nd}", "\\P{L}", "\\p{Greek}"])
    , (1, elements ["^", "$", "\\A", "\\z", "\\b", "\\B"])
    , (1, elements ["\\.", "\\n", "\\t", "\\\\", "\\x61", "\\u{62}"])
    ]

genClass :: Gen T.Text
genClass =
  elements
    [ "[abc]"
    , "[^ab]"
    , "[a-c]"
    , "[a-cx-z]"
    , "[^a-c]"
    , "[\\d]"
    , "[\\w-]"
    , "[[:alpha:]]"
    , "[[:^digit:]]"
    , "[a-c&&b]"
    , "[a-c--b]"
    , "[a-c~~b]"
    , "[[a]b]"
    , "[éß]"
    , "[]a]"
    , "[a-]"
    , "[\\p{L}]"
    ]

-- | Texts over small alphabets, including Unicode mixes and
-- structured repetitions.
genText :: Gen T.Text
genText =
  frequency
    [ (4, fromAlphabet "ab" 12)
    , (3, fromAlphabet "abc \n" 16)
    , (2, fromAlphabet "abéß١٢xy" 12)
    , (1, structured)
    , (1, fromAlphabet "a1 \t" 10)
    ]
  where
    fromAlphabet alphabet maxLen = do
      n <- chooseInt (0, maxLen)
      T.pack <$> vectorOf n (elements alphabet)
    structured = do
      block <- elements ["ab", "aa", "abc", "aab", "éß"]
      n <- chooseInt (0, 6)
      suffix <- elements ["", "c", "b", "\n"]
      pure (T.concat (replicate n block) <> suffix)
