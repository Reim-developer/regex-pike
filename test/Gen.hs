-- | Grammar-based pattern and text generators shared by the
-- property tests and the differential harness.
module Gen
  ( genPattern
  , genText
  , genCase
  , genFoldCase
  , genFoldRunCase
  , genFoldPair
  , genCanonicalCase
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

-- | Cases for the FULLCASE differential: patterns and texts
-- over fold-rich alphabets. The pattern syntax is restricted
-- to the intersection of regex-pike and Python @regex@ with
-- @VERSION1|FULLCASE@, and most patterns carry @(?i)@ or
-- scoped case-insensitive groups.
genFoldCase :: Gen Case
genFoldCase = Case <$> genFoldPattern <*> genFoldText

-- | Fold cases whose patterns use only literal runs, the
-- dot, groups, alternation, and quantifiers (no character
-- classes). Class atoms consume exactly one segment, so a
-- class match in folded text can split a fold expansion
-- (class [f] matching half of ﬀ folded to ff) with no
-- counterpart in the original text; run atoms consume
-- feeds sequentially and do correspond. The fold
-- metamorphic property is stated over these cases.
genFoldRunCase :: Gen Case
genFoldRunCase = Case <$> genFoldRunPattern <*> genFoldText

genFoldRunPattern :: Gen T.Text
genFoldRunPattern = do
  body <- sized $ \size -> genFoldRunAlt (min size 5)
  pure ("(?i)" <> body)

genFoldRunAlt :: Int -> Gen T.Text
genFoldRunAlt depth = do
  n <- frequency [(7, pure 1), (2, pure 2), (1, pure 3)]
  branches <- vectorOf n (genFoldRunConcat depth)
  pure (T.intercalate "|" branches)

genFoldRunConcat :: Int -> Gen T.Text
genFoldRunConcat depth = do
  n <- chooseInt (0, 4)
  parts <- vectorOf n (genFoldRunRepeat depth)
  pure (T.concat parts)

genFoldRunRepeat :: Int -> Gen T.Text
genFoldRunRepeat depth = do
  atom <- genFoldRunAtom depth
  frequency
    [ (5, pure atom)
    , (2, pure (atom <> "*"))
    , (2, pure (atom <> "+"))
    , (1, pure (atom <> "?"))
    , (1, pure (atom <> "*?"))
    , (1, pure (atom <> "+?"))
    , (1, counted atom)
    ]
  where
    counted atom = do
      n <- chooseInt (0, 3)
      pure (atom <> "{" <> T.pack (show n) <> "," <> T.pack (show (n + 2)) <> "}")

genFoldRunAtom :: Int -> Gen T.Text
genFoldRunAtom depth
  | depth <= 0 = genFoldRunLeaf
  | otherwise =
      frequency
        [ (6, genFoldRunLeaf)
        , (2, genGroup)
        ]
  where
    genGroup = do
      inner <- genFoldRunAlt (depth - 1)
      kind <- elements ["(", "(?:", "(?i:", "(?s:"]
      pure (kind <> inner <> ")")

genFoldRunLeaf :: Gen T.Text
genFoldRunLeaf =
  frequency
    [ (6, elements foldAlphabet)
    , (1, pure ".")
    ]

-- | Pairs of short fold-alphabet strings for the caseless
-- run-matching law.
genFoldPair :: Gen (T.Text, T.Text)
genFoldPair = (,) <$> genShort <*> genShort
  where
    genShort = do
      n <- chooseInt (0, 3)
      T.concat <$> vectorOf n (elements foldAlphabet)

foldAlphabet :: [T.Text]
foldAlphabet =
  [ "s", "S", "ß", "ẞ", "ſ", "ﬀ", "f", "F", "ﬁ", "k", "K", "K"
  , "µ", "μ", "Μ", "Ω", "Ω", "ω", "Å", "Å", "å", "Σ", "σ", "ς"
  , "İ", "i", "I", "ı", "ǅ", "ǆ", "Ǆ", "և", "ե", "ւ", "a", "b"
  , "Ꭰ", "Ꭰ", "𐐀", "𐐨", "ﬀ", "ﬅ", "st", "ss", "SS"
  ]

genFoldPattern :: Gen T.Text
genFoldPattern = do
  body <- sized $ \size -> genFoldAlt (min size 5)
  wrap <-
    elements
      [ "(?i)" <> body
      , "(?i)" <> body
      , "(?i)" <> body
      , body
      , "(?i:" <> body <> ")"
      ]
  pure wrap

genFoldAlt :: Int -> Gen T.Text
genFoldAlt depth = do
  n <- frequency [(7, pure 1), (2, pure 2), (1, pure 3)]
  branches <- vectorOf n (genFoldConcat depth)
  pure (T.intercalate "|" branches)

genFoldConcat :: Int -> Gen T.Text
genFoldConcat depth = do
  n <- chooseInt (0, 4)
  parts <- vectorOf n (genFoldRepeat depth)
  pure (T.concat parts)

genFoldRepeat :: Int -> Gen T.Text
genFoldRepeat depth = do
  atom <- genFoldAtom depth
  frequency
    [ (5, pure atom)
    , (2, pure (atom <> "*"))
    , (2, pure (atom <> "+"))
    , (1, pure (atom <> "?"))
    , (1, pure (atom <> "*?"))
    , (1, pure (atom <> "+?"))
    , (1, counted atom)
    ]
  where
    counted atom = do
      n <- chooseInt (0, 3)
      pure (atom <> "{" <> T.pack (show n) <> "," <> T.pack (show (n + 2)) <> "}")

genFoldAtom :: Int -> Gen T.Text
genFoldAtom depth
  | depth <= 0 = genFoldLeaf
  | otherwise =
      frequency
        [ (6, genFoldLeaf)
        , (2, genGroup)
        , (1, genScoped)
        ]
  where
    genGroup = do
      inner <- genFoldAlt (depth - 1)
      -- Python regex accepts duplicate group names where
      -- Rust and regex-pike reject them; near-unique names
      -- keep the FULLCASE differential on matching
      -- semantics instead of that syntax divergence.
      suffix <- chooseInt (0, 999999)
      kind <-
        elements
          [ "("
          , "(?:"
          , "(?<g" <> T.pack (show suffix) <> ">"
          , "(?P<h" <> T.pack (show suffix) <> ">"
          ]
      pure (kind <> inner <> ")")
    genScoped = do
      flags <- elements ["i", "i", "-i", "is"]
      inner <- genFoldAlt (depth - 1)
      pure ("(?" <> flags <> ":" <> inner <> ")")

genFoldLeaf :: Gen T.Text
genFoldLeaf =
  frequency
    [ (6, elements foldAlphabet)
    , (1, pure ".")
    , (3, genFoldClass)
    , (1, elements ["^", "$"])
    ]

genFoldClass :: Gen T.Text
genFoldClass = do
  n <- chooseInt (1, 4)
  members <- vectorOf n (elements (filter (\t -> T.length t == 1) foldAlphabet))
  neg <- elements ["", "", "^"]
  pure ("[" <> neg <> T.concat members <> "]")

genFoldText :: Gen T.Text
genFoldText = do
  n <- chooseInt (0, 14)
  T.concat <$> vectorOf n (elements foldAlphabet)

-- | Cases for the canonical-equivalence differential:
-- patterns and texts over alphabets rich in precomposed and
-- decomposed forms, Hangul jamo and syllables, and combining
-- marks of several combining classes. Classes are explicit
-- member lists (the reference matcher implements those
-- exactly); anchors and word boundaries are excluded.
genCanonicalCase :: Gen Case
genCanonicalCase = Case <$> genCanonicalPattern <*> genCanonicalText

canonicalAlphabet :: [T.Text]
canonicalAlphabet =
  [ "é", "e", "́", "è", "̀", "á", "a", "Å", "̊", "A"
  , "Å", "q", "̧", "ộ", "o", "̣", "̂", "ế", "가", "ᄀ"
  , "ᅡ", "ᆨ", "각", "Ω", "Ω", "µ", "μ", "x", "b", "ç", "c"
  , "ñ", "n", "̃", "ü", "u", "̈", "ő", "o", "̋"
  ]

canonicalRuns :: [T.Text]
canonicalRuns =
  [ "é", "é", "è", "è", "á", "á", "Å", "Å", "Å", "q́"
  , "ộ", "ộ", "ộ", "ế", "ế", "가", "가", "각", "각"
  , "ç", "ç", "ñ", "ñ", "ü", "ü", "ő", "ő", "a", "e", "x"
  ]

genCanonicalPattern :: Gen T.Text
genCanonicalPattern = do
  body <- sized $ \size -> genCanonicalAlt (min size 5)
  wrap <-
    elements
      [ body
      , body
      , "(?i)" <> body
      , "(?i:" <> body <> ")"
      ]
  pure wrap

genCanonicalAlt :: Int -> Gen T.Text
genCanonicalAlt depth = do
  n <- frequency [(7, pure 1), (2, pure 2), (1, pure 3)]
  branches <- vectorOf n (genCanonicalConcat depth)
  pure (T.intercalate "|" branches)

genCanonicalConcat :: Int -> Gen T.Text
genCanonicalConcat depth = do
  n <- chooseInt (0, 4)
  parts <- vectorOf n (genCanonicalRepeat depth)
  pure (T.concat parts)

genCanonicalRepeat :: Int -> Gen T.Text
genCanonicalRepeat depth = do
  atom <- genCanonicalAtom depth
  frequency
    [ (5, pure atom)
    , (2, pure (atom <> "*"))
    , (2, pure (atom <> "+"))
    , (1, pure (atom <> "?"))
    , (1, pure (atom <> "*?"))
    , (1, counted atom)
    ]
  where
    counted atom = do
      n <- chooseInt (0, 3)
      pure (atom <> "{" <> T.pack (show n) <> "," <> T.pack (show (n + 2)) <> "}")

genCanonicalAtom :: Int -> Gen T.Text
genCanonicalAtom depth
  | depth <= 0 = genCanonicalLeaf
  | otherwise =
      frequency
        [ (6, genCanonicalLeaf)
        , (2, genGroup)
        ]
  where
    genGroup = do
      inner <- genCanonicalAlt (depth - 1)
      kind <- elements ["(", "(?:"]
      pure (kind <> inner <> ")")

genCanonicalLeaf :: Gen T.Text
genCanonicalLeaf =
  frequency
    [ (5, elements canonicalRuns)
    , (2, elements canonicalAlphabet)
    , (1, pure ".")
    , (3, genCanonicalClass)
    ]

genCanonicalClass :: Gen T.Text
genCanonicalClass = do
  n <- chooseInt (1, 4)
  members <-
    vectorOf
      n
      (elements (filter (\t -> T.length t == 1) canonicalAlphabet))
  pure ("[" <> T.concat members <> "]")

genCanonicalText :: Gen T.Text
genCanonicalText = do
  n <- chooseInt (0, 12)
  T.concat <$> vectorOf n (elements (canonicalRuns ++ canonicalAlphabet))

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
