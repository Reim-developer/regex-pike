-- | UAX #29 segmentation: grapheme cluster, word, and
-- sentence boundaries.
--
-- Each function takes a code-point sequence and returns the
-- boundary flags for the @n+1@ positions around it: entry @i@
-- is 'True' when a boundary falls before code point @i@ (entry
-- @n@ is the end position). The implementations follow the
-- numbered rules of UAX #29 directly and are verified against
-- the UCD @GraphemeBreakTest@, @WordBreakTest@, and
-- @SentenceBreakTest@ files in the test suite.
module Text.Regex.Pike.Unicode.Segmentation
  ( graphemeBoundaries
  , wordBoundaries
  , sentenceBoundaries
  , gcbOf
  , wbOf
  , isExtendedPictographic
  ) where

import qualified Data.Text as T
import Data.Word (Word32)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as VU

import Text.Regex.Pike.Unicode.Ranges (Ranges, memberRanges, mkRanges)
import Text.Regex.Pike.Unicode.Tables.Segmentation
  ( extendedPictographicRanges
  , gcbTriples
  , gcbValues
  , incbTriples
  , incbValues
  , sbTriples
  , sbValues
  , wbTriples
  , wbValues
  )

-- Value lookup over sorted (lo, hi, valueIndex) triples.
data ValueMap = ValueMap
  { vmTriples :: !(VU.Vector (Word32, Word32, Word32))
  , vmNames :: !(V.Vector T.Text)
  }

valueIndex :: ValueMap -> Word32 -> Int
valueIndex vm cp = search 0 (VU.length (vmTriples vm) - 1)
  where
    search lo hi
      | lo > hi = -1
      | otherwise =
          let mid = (lo + hi) `div` 2
              (rlo, rhi, idx) = VU.unsafeIndex (vmTriples vm) mid
           in if cp < rlo
                then search lo (mid - 1)
                else
                  if cp > rhi
                    then search (mid + 1) hi
                    else fromIntegral idx

valueName :: ValueMap -> Word32 -> T.Text
valueName vm cp = case valueIndex vm cp of
  -1 -> "Other"
  i -> V.unsafeIndex (vmNames vm) i

gcbMap, wbMap, sbMap, incbMap :: ValueMap
gcbMap = ValueMap (VU.fromList gcbTriples) (V.fromList gcbValues)
wbMap = ValueMap (VU.fromList wbTriples) (V.fromList wbValues)
sbMap = ValueMap (VU.fromList sbTriples) (V.fromList sbValues)
incbMap = ValueMap (VU.fromList incbTriples) (V.fromList incbValues)

-- | Grapheme_Cluster_Break value name of a code point.
gcbOf :: Word32 -> T.Text
gcbOf = valueName gcbMap

-- | Word_Break value name of a code point.
wbOf :: Word32 -> T.Text
wbOf = valueName wbMap

sbOf :: Word32 -> T.Text
sbOf = valueName sbMap

incbOf :: Word32 -> T.Text
incbOf cp = case valueIndex incbMap cp of
  -1 -> "None"
  i -> V.unsafeIndex (vmNames incbMap) i

extPictRanges :: Ranges
extPictRanges = mkRanges extendedPictographicRanges

-- | Extended_Pictographic property test.
isExtendedPictographic :: Word32 -> Bool
isExtendedPictographic = memberRanges extPictRanges

-- ---------------------------------------------------------------- grapheme

data GbState = GbState
  { gbPrev :: !T.Text
  , gbRiCount :: !Int
  , gb11 :: !Int
  , gb9c :: !Int
  }

-- | Extended grapheme cluster boundaries (UAX #29 GB1-GB999).
graphemeBoundaries :: [Word32] -> [Bool]
graphemeBoundaries [] = [True]
graphemeBoundaries (c : cs) =
  True : go (initialState c) cs
  where
    initialState x =
      GbState
        { gbPrev = gcbOf x
        , gbRiCount = if gcbOf x == "Regional_Indicator" then 1 else 0
        , gb11 = if isExtendedPictographic x then 1 else 0
        , gb9c = if incbOf x == "Consonant" then 1 else 0
        }
    go _ [] = [True]
    go st (x : xs) =
      let brk = graphemeBreak st x
          st' = advance st x
       in brk : go st' xs
    advance st x =
      GbState
        { gbPrev = gcbOf x
        , gbRiCount =
            if gcbOf x == "Regional_Indicator"
              then gbRiCount st + 1
              else 0
        , gb11 = next11 (gb11 st) x
        , gb9c = next9c (gb9c st) x
        }
    next11 s x
      | isExtendedPictographic x = 1
      | gcbOf x == "ZWJ" = if s == 1 then 2 else 0
      | gcbOf x == "Extend" = if s == 1 then 1 else 0
      | otherwise = 0
    next9c s x = case incbOf x of
      "Consonant" -> 1
      "Linker" -> if s >= 1 then 2 else 0
      "Extend" -> s
      _ -> 0

graphemeBreak :: GbState -> Word32 -> Bool
graphemeBreak st x
  | prev == "CR" && cur == "LF" = False -- GB3
  | prev `elem` ["Control", "CR", "LF"] = True -- GB4
  | cur `elem` ["Control", "CR", "LF"] = True -- GB5
  | prev == "L" && cur `elem` ["L", "V", "LV", "LVT"] = False -- GB6
  | prev `elem` ["LV", "V"] && cur `elem` ["V", "T"] = False -- GB7
  | prev `elem` ["LVT", "T"] && cur == "T" = False -- GB8
  | cur `elem` ["Extend", "ZWJ"] = False -- GB9
  | cur == "SpacingMark" = False -- GB9a
  | prev == "Prepend" = False -- GB9b
  | gb9c st == 2 && incbOf x == "Consonant" = False -- GB9c
  | gb11 st == 2 && isExtendedPictographic x = False -- GB11
  | prev == "Regional_Indicator"
      && cur == "Regional_Indicator"
      && odd (gbRiCount st) =
      False -- GB12, GB13
  | otherwise = True -- GB999
  where
    prev = gbPrev st
    cur = gcbOf x

-- ---------------------------------------------------------------- word

-- Effective context for word rules: neighbouring code points
-- with Extend, Format, and ZWJ skipped (WB4), except that the
-- scan stops at CR, LF, Newline, and the text edges, where the
-- ignored characters count for themselves.
data WbContext = WbContext
  { wbPrevActual :: !(Maybe Word32)
  , wbPrevEff :: !(Maybe T.Text)
  , wbPrevEff2 :: !(Maybe T.Text)
  , wbCurEff :: !(Maybe T.Text)
  , wbNextEff :: !(Maybe T.Text)
  , wbRiOdd :: !Bool
  }

wbIgnored :: T.Text -> Bool
wbIgnored v = v `elem` ["Extend", "Format", "ZWJ"]

wbStop :: T.Text -> Bool
wbStop v = v `elem` ["CR", "LF", "Newline"]

-- | Default word boundaries (UAX #29 WB1-WB999).
wordBoundaries :: [Word32] -> [Bool]
wordBoundaries cps =
  [ wordBreakAt i | i <- [0 .. n] ]
  where
    n = length cps
    vec = V.fromList cps
    at i = V.unsafeIndex vec i
    val i = wbOf (at i)
    wordBreakAt i
      | i == 0 = True
      | i == n = True
      | otherwise =
          let ctx = context i
           in wordBreak ctx (at i)
    context i =
      WbContext
        { wbPrevActual = Just (at (i - 1))
        , wbPrevEff = effBack i 1
        , wbPrevEff2 = effBack i 2
        , wbCurEff = if wbIgnored (val i) then effFwd i 1 else Just (val i)
        , wbNextEff = effFwd i 2
        , wbRiOdd = odd (riRun i)
        }
    -- k-th non-ignored value strictly before position i.
    effBack :: Int -> Int -> Maybe T.Text
    effBack i k = go (i - 1) k
      where
        go j _
          | j < 0 = Nothing
        go j m
          | wbStop (val j) = if m == 1 then Just (val j) else Nothing
          | wbIgnored (val j) = go (j - 1) m
          | m == 1 = Just (val j)
          | otherwise = go (j - 1) (m - 1)
    -- k-th non-ignored value at or after position i.
    effFwd :: Int -> Int -> Maybe T.Text
    effFwd i k = go i k
      where
        go j _
          | j >= n = Nothing
        go j m
          | wbStop (val j) = if m == 1 then Just (val j) else Nothing
          | wbIgnored (val j) = go (j + 1) m
          | m == 1 = Just (val j)
          | otherwise = go (j + 1) (m - 1)
    -- Number of consecutive RI code points (ignoring WB4
    -- characters) ending before position i.
    riRun i = go (i - 1) (0 :: Int)
      where
        go j acc
          | j < 0 = acc
          | val j == "Regional_Indicator" = go (j - 1) (acc + 1)
          | wbIgnored (val j) = go (j - 1) acc
          | otherwise = acc

wordBreak :: WbContext -> Word32 -> Bool
wordBreak ctx curCp
  | prevActual == Just "CR" && cur == "LF" = False -- WB3
  | prevActual `elem` [Just "CR", Just "LF", Just "Newline"] = True -- WB3a
  | cur `elem` ["CR", "LF", "Newline"] = True -- WB3b
  | prevActual == Just "ZWJ" && isExtendedPictographic curCp = False -- WB3c
  | prevActual == Just "WSegSpace" && cur == "WSegSpace" = False -- WB3d
  | wbIgnored cur = False -- WB4
  | ah prevEff && ah curEff = False -- WB5
  | ah prevEff && mid curEff && ah nextEff = False -- WB6
  | ah prevEff2 && mid prevEff && ah curEff = False -- WB7
  | prevEff == Just "Hebrew_Letter" && curEff == Just "Single_Quote" = False -- WB7a
  | prevEff == Just "Hebrew_Letter"
      && curEff == Just "Double_Quote"
      && nextEff == Just "Hebrew_Letter" =
      False -- WB7b
  | prevEff2 == Just "Hebrew_Letter"
      && prevEff == Just "Double_Quote"
      && curEff == Just "Hebrew_Letter" =
      False -- WB7c
  | prevEff == Just "Numeric" && curEff == Just "Numeric" = False -- WB8
  | ah prevEff && curEff == Just "Numeric" = False -- WB9
  | prevEff == Just "Numeric" && ah curEff = False -- WB10
  | prevEff2 == Just "Numeric" && midNum prevEff && curEff == Just "Numeric" =
      False -- WB11
  | prevEff == Just "Numeric" && midNum curEff && nextEff == Just "Numeric" =
      False -- WB12
  | prevEff == Just "Katakana" && curEff == Just "Katakana" = False -- WB13
  | (ah prevEff
       || prevEff == Just "Numeric"
       || prevEff == Just "Katakana"
       || prevEff == Just "ExtendNumLet")
      && curEff == Just "ExtendNumLet" =
      False -- WB13a
  | prevEff == Just "ExtendNumLet"
      && (ah curEff
            || curEff == Just "Numeric"
            || curEff == Just "Katakana") =
      False -- WB13b
  | prevEff == Just "Regional_Indicator"
      && curEff == Just "Regional_Indicator"
      && wbRiOdd ctx =
      False -- WB15, WB16
  | otherwise = True -- WB999
  where
    prevActual = wbOf <$> wbPrevActual ctx
    prevEff = wbPrevEff ctx
    prevEff2 = wbPrevEff2 ctx
    curEff = wbCurEff ctx
    nextEff = wbNextEff ctx
    cur = wbOf curCp
    ah v = v == Just "ALetter" || v == Just "Hebrew_Letter"
    mid v =
      v == Just "MidLetter" || v == Just "MidNumLet" || v == Just "Single_Quote"
    midNum v =
      v == Just "MidNum" || v == Just "MidNumLet" || v == Just "Single_Quote"

-- ---------------------------------------------------------------- sentence

-- Sentence rules use the effective sequence with Extend and
-- Format removed (SB5). The SB8-SB11 rules scan backward over
-- Close and Sp runs and (for SB8) forward to the next
-- significant character; both scans are precomputed for all
-- positions in linear time, so boundary computation stays
-- linear on adversarial inputs such as long Close runs.
sbIgnored :: T.Text -> Bool
sbIgnored v = v `elem` ["Extend", "Format"]

sbStop :: T.Text -> Bool
sbStop v = v `elem` ["CR", "LF", "Sep"]

-- | Default sentence boundaries (UAX #29 SB1-SB12).
sentenceBoundaries :: [Word32] -> [Bool]
sentenceBoundaries cps =
  [ sentenceBreakAt i | i <- [0 .. n] ]
  where
    n = length cps
    vals = V.fromList (map sbOf cps)
    val i = V.unsafeIndex vals i
    -- termScanAt i: scanning backward from position i over
    -- Close and Sp values (and ignored values), the first
    -- other value when it is a terminator, paired with
    -- whether an Sp was skipped. SB9 requires Close* only;
    -- SB8, SB8a, SB10, and SB11 allow Close* Sp*.
    termScanAt :: V.Vector (Maybe (T.Text, Bool))
    termScanAt = V.fromList (scanl step Nothing [0 .. n - 1])
      where
        -- The suffix must match (STerm|ATerm) Close* Sp*:
        -- a Close after an Sp ends the match.
        step acc j
          | sbIgnored (val j) = acc
          | val j == "Close" = case acc of
              Just (_, False) -> acc
              _ -> Nothing
          | val j == "Sp" = fmap (\(t, _) -> (t, True)) acc
          | val j == "ATerm" || val j == "STerm" = Just (val j, False)
          | otherwise = Nothing
    -- lowerAheadAt i: scanning forward from position i over
    -- values that are not word or terminator values, whether
    -- the first significant value is Lower (SB8).
    lowerAheadAt :: V.Vector Bool
    lowerAheadAt =
      V.fromList (scanr step False [0 .. n - 1] ++ [False])
      where
        step j acc
          | sbIgnored (val j) = acc
          | val j == "Lower" = True
          | val j
              `elem` ["Upper", "OLetter", "STerm", "ATerm", "Sep", "CR", "LF"] =
              False
          | otherwise = acc
    -- The two nearest effective values before position i,
    -- stopping at stop characters.
    prevEffAt :: V.Vector (Maybe T.Text, Maybe T.Text)
    prevEffAt = V.fromList (scanl step (Nothing, Nothing) [0 .. n - 1])
      where
        step (p1, p2) j
          | sbIgnored (val j) = (p1, p2)
          | sbStop (val j) = (Just (val j), Nothing)
          | otherwise = (Just (val j), p1)
    sentenceBreakAt i
      | i == 0 = True -- SB1
      | i == n = True -- SB2
      | val (i - 1) == "CR" && val i == "LF" = False -- SB3
      | sbStop (val (i - 1)) = True -- SB4
      | sbIgnored (val i) = False -- SB5
      | otherwise = effBreak
      where
        (p1, p2) = V.unsafeIndex prevEffAt i
        c = val i
        term = V.unsafeIndex termScanAt i
        effBreak
          | p1 == Just "ATerm" && c == "Numeric" = False -- SB6
          | p1 == Just "ATerm"
              && (p2 == Just "Upper" || p2 == Just "Lower")
              && c == "Upper" =
              False -- SB7
          | term == Just ("ATerm", True) || term == Just ("ATerm", False)
              , V.unsafeIndex lowerAheadAt i =
              False -- SB8
          | isTerm term && c `elem` ["SContinue", "STerm", "ATerm"] =
              False -- SB8a
          | isTerm term
              && not (spSkipped term)
              && c `elem` ["Close", "Sp", "Sep", "CR", "LF"] =
              False -- SB9
          | isTerm term && c `elem` ["Sp", "Sep", "CR", "LF"] =
              False -- SB10
          | isTerm term = True -- SB11
          | otherwise = False -- SB12: otherwise, do not break
        isTerm (Just _) = True
        isTerm Nothing = False
        spSkipped (Just (_, sp)) = sp
        spSkipped Nothing = False
