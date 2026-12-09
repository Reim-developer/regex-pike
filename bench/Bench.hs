{-# LANGUAGE OverloadedStrings #-}

-- | Criterion benchmarks: regex-pike against regex-tdfa on
-- a log-like corpus, anchored capture extraction,
-- adversarial patterns, caseless and canonical workloads,
-- and pattern compilation.
--
-- Corpus construction and pattern compilation happen
-- outside the timed region (shared CAFs forced during
-- criterion warmup), except in the compilation group,
-- which measures compilation itself.
-- Every workload reduces to a checksum over match counts
-- and capture lengths, forced with 'nf', so capture
-- materialization is included in the measurement. The
-- corpus is ASCII, so byte and code-point offsets
-- coincide and checksums are comparable across engines.
-- VM step counts (machine-independent correctness
-- evidence) are asserted by the adversarial tests, not
-- measured here.
module Main (main) where

import Criterion.Main (bench, bgroup, defaultMain, nf, whnf)
import Data.Array (elems)
import qualified Data.Text as T
import qualified Data.Vector as V
import Text.Regex.Base.RegexLike (matchAllText, matchOnceText)
import Text.Regex.TDFA (Regex, makeRegex)
import Text.Regex.TDFA.Text ()

import qualified Text.Regex.Pike as P

-- | Deterministic log-like corpus: 11,000 blocks with two
-- dates and two emails per block (about 1.28 MB).
corpus :: T.Text
corpus = T.concat (map block [1 .. 11000])
  where
    block i =
      "2026-12-"
        <> pad (i `mod` 28 + 1)
        <> " INFO user"
        <> letters i
        <> "@example.com logged in from 10.0.0."
        <> T.pack (show (i `mod` 250))
        <> "\n2026-11-"
        <> pad (i `mod` 28 + 1)
        <> " WARN admin"
        <> letters (i * 7)
        <> "@example.org disk usage high\n"
    pad n = (if n < 10 then "0" else "") <> T.pack (show n)
    letters n =
      T.pack
        [ toEnum (97 + (n `div` k) `mod` 26)
        | k <- [1, 26, 676, 17576]
        ]

-- | Checksum over matches: match count scaled plus the sum
-- of all group lengths (group 0 is the whole match).
pikeChecksum :: [P.Match] -> Int
pikeChecksum ms =
  length ms * 1000003
    + sum
      [ P.spanEnd s - P.spanStart s
      | m <- ms
      , Just s <- V.toList (P.matchGroups m)
      ]

-- | Twenty patterns with distinct CCC classes.
cccPatterns :: [T.Text]
cccPatterns =
  [ "\\p{ccc=" <> T.pack (show n) <> "}"
  | n <-
      ( [ 230, 220, 202, 216, 232, 240, 233, 234, 222, 228
        , 1, 7, 9, 10, 27, 35, 36, 84, 91, 103
        ] ::
          [Int]
      )
  ]

compilePike :: T.Text -> P.Regex
compilePike pat = case P.compile pat of
  Left e -> error (T.unpack (P.errorMessage e))
  Right re -> re

-- Precompiled patterns shared across benchmark iterations.
-- Criterion's warmup runs absorb the one-time compilation
-- cost of these CAFs before measurement.
anchoredRe :: P.Regex
anchoredRe = compilePike "(\\d{4})-(\\d{2})-(\\d{2}) .*"

anchoredTdfaRe :: Regex
anchoredTdfaRe = makeRegex ("^([0-9]{4})-([0-9]{2})-([0-9]{2}) .*" :: String)

strasseRe :: P.Regex
strasseRe = compilePike "(?i)strasse"

canonicalRe :: P.Regex
canonicalRe = compilePike "é"

foldedClassRe :: P.Regex
foldedClassRe = compilePike "(?i)[^a]+"

main :: IO ()
main =
  defaultMain
    [ bgroup
        "find-all"
        [ workload "date" "\\d{4}-\\d{2}-\\d{2}" "[0-9]{4}-[0-9]{2}-[0-9]{2}"
        , workload
            "email"
            "[A-Za-z]+@[A-Za-z]+\\.[a-z]+"
            "[A-Za-z]+@[A-Za-z]+\\.[a-z]+"
        , workload "log search" "ERROR|WARN" "ERROR|WARN"
        , workload
            "capture extraction"
            "(\\d{4})-(\\d{2})-(\\d{2})"
            "([0-9]{4})-([0-9]{2})-([0-9]{2})"
        , workload "unicode words" "\\p{L}+" "[A-Za-z]+"
        ]
    , bgroup
        "anchored captures"
        [ bench "regex-pike" (nf (anchoredPike anchoredRe) corpusLines)
        , bench "regex-tdfa" (nf (anchoredTdfa anchoredTdfaRe) corpusLines)
        ]
    , bgroup
        "adversarial"
        [ adversarialBench "(a+)+$" 10000
        , adversarialBench "(a+)+$" 100000
        , adversarialBench "(x+x+)+y" 10000
        , adversarialBench "(a|aa)+$" 10000
        , adversarialBench "((a+)+)+$" 10000
        , adversarialBench "(a*)*b" 10000
        , adversarialBench "(?i)(ß|ss)+$" 5000
        , adversarialBench "[^a]+$" 5000
        ]
    , bgroup
        "caseless and canonical"
        [ bench "caseless strasse" (nf (countMatches strasseRe) caselessText)
        , bench "canonical é" (nf (countMatches canonicalRe) canonicalText)
        , bench
            "folded complement class"
            (nf (countMatches foldedClassRe) caselessText)
        ]
    , bgroup
        "compilation"
        [ bench "simple" (whnf compileChecksum "\\d{4}-\\d{2}-\\d{2}")
        , bench "unicode class" (whnf compileChecksum "\\p{L}+")
        , bench "complement class" (whnf compileChecksum "[^a]")
        , bench "folded complement class" (whnf compileChecksum "(?i)[^a]")
        , bench "caseless literal" (whnf compileChecksum "(?i)strasse")
        , bench "CCC class" (whnf compileChecksum "\\p{ccc=230}")
        , bench
            "twenty CCC classes"
            (nf (sum . map compileChecksum) cccPatterns)
        ]
    ]
  where
    corpusLines = T.lines corpus
    workload name pikePat tdfaPat =
      bgroup
        name
        [ bench "regex-pike" (nf (pikeChecksum . P.findAll pikeRe) corpus)
        , bench "regex-tdfa" (nf (tdfaChecksum . matchAllText tdfaRe) corpus)
        ]
      where
        pikeRe = compilePike pikePat
        tdfaRe = makeRegex (tdfaPat :: String) :: Regex
    tdfaChecksum ms =
      length ms * 1000003
        + sum
          [ l
          | m <- ms
          , (_, (o, l)) <- elems m
          , o >= 0
          ]
    anchoredPike re ls =
      sum
        [ maybe 0 (const 1) (P.fullMatch re l)
            + maybe 0 (pikeChecksum . (: [])) (P.fullMatch re l)
        | l <- ls
        ]
    anchoredTdfa re ls =
      sum
        [ case matchOnceText re l of
            Nothing -> 0
            Just (_, m, _) ->
              1 + sum [len | (_, (o, len)) <- elems m, o >= 0]
        | l <- ls
        ]
    adversarialBench pat n =
      bench (T.unpack pat ++ " n=" ++ show n) (nf (P.isMatch re) txt)
      where
        re = compilePike pat
        txt = adversarialText pat n
    adversarialText pat n
      | pat == "(x+x+)+y" = T.replicate n "x"
      | pat == "(a*)*b" = T.replicate n "a"
      | pat == "(?i)(ß|ss)+$" = T.replicate n "s" <> "b"
      | pat == "[^a]+$" = T.replicate n "é" <> "a"
      | otherwise = T.replicate n "a" <> "b"
    countMatches re txt = pikeChecksum (P.findAll re txt)
    caselessText = T.replicate 2000 "Die Straße ist lang. "
    canonicalText = T.replicate 2000 "café résumé naïve "
    compileChecksum pat = case P.compile pat of
      Left e -> error (T.unpack (P.errorMessage e))
      Right re -> length (show re) + P.groupCount re
