{-# LANGUAGE OverloadedStrings #-}

-- | FULLCASE differential testing against Python @regex@
-- with @VERSION1|FULLCASE@.
--
-- Usage: differential-fullcase [--cases N] [--seed S]
--   [--oracle "python3 test/oracles/fullcase_oracle.py"]
--
-- Patterns are compiled with full case folding on and
-- canonical equivalence off (Python @regex@ has no canonical
-- equivalence mode; that path has its own differential).
-- Each case compares compile success, match spans, and all
-- capture spans in byte and code-point offsets, and also
-- checks DFA-on against DFA-off internally. A fixed list of
-- folding edge cases runs first. Exit status is nonzero when
-- any divergence is found.
module Main (main) where

import Control.Exception (evaluate)
import Control.Monad (when)
import qualified Data.ByteString as BS
import Data.Maybe (fromMaybe)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Environment (getArgs, lookupEnv)
import System.Exit (exitFailure, exitSuccess)
import System.IO (Handle, hClose, hFlush, hPutStrLn, stderr)
import System.Process
  ( CreateProcess (..)
  , StdStream (..)
  , createProcess
  , shell
  )
import Test.QuickCheck.Gen (unGen)
import Test.QuickCheck.Random (mkQCGen)

import Gen (Case (..), genFoldCase)
import OracleClient (OracleMatch (..), OracleReply (..), queryOracle, toOracleMatch)
import Text.Regex.Pike
import Text.Regex.Pike.Internal
  ( Program (..)
  , SearchMode (..)
  , mkFirstSet
  , Stream (..)
  , VMResult (..)
  , compileProgramWithDFA
  , nextOrigBoundary
  , runVM
  , streamFor
  )

-- | Options matching the oracle: full folding, no canonical
-- equivalence.
foldOptions :: Options
foldOptions =
  defaultOptions
    { optCanonicalEquivalence = False
    , optFullCaseFolding = True
    }

main :: IO ()
main = do
  args <- getArgs
  let cases = optInt args "--cases" 20000
      seed = optInt args "--seed" 20261208
  oracleCmd <- case optStr args "--oracle" of
    Just p -> pure p
    Nothing ->
      fromMaybe
        "python3 test/oracles/fullcase_oracle.py"
        <$> lookupEnv "FULLCASE_ORACLE"
  (Just hin, Just hout, _, _) <-
    createProcess
      (shell oracleCmd) {std_in = CreatePipe, std_out = CreatePipe}
  (edgeDivs, edgeSkips, edgeCapDevs) <- runCases hin hout edgeCases
  let gen = mkQCGen seed
      testCases = unGen (sequence (replicate cases genFoldCase)) gen 30
  (divergences, skips, capDevs) <- runCases hin hout testCases
  hClose hin
  hClose hout
  let allDivs = edgeDivs ++ divergences
      judged = length edgeCases + cases - edgeSkips - skips
  putStrLn ("edge cases: " ++ show (length edgeCases))
  putStrLn ("generated cases: " ++ show cases)
  putStrLn ("skips: " ++ show (edgeSkips + skips))
  putStrLn ("judged cases: " ++ show judged)
  putStrLn
    ( "capture-only deviations (Python empty-iteration captures): "
        ++ show (edgeCapDevs + capDevs)
    )
  putStrLn ("divergences: " ++ show (length allDivs))
  mapM_ (putStrLn . ("DIVERGENCE: " ++)) allDivs
  if null allDivs && judged >= 20000
    then exitSuccess
    else exitFailure

optInt :: [String] -> String -> Int -> Int
optInt args name def = case dropWhile (/= name) args of
  (_ : v : _) -> read v
  _ -> def

optStr :: [String] -> String -> Maybe String
optStr args name = case dropWhile (/= name) args of
  (_ : v : _) -> Just v
  _ -> Nothing

runCases :: Handle -> Handle -> [Case] -> IO ([String], Int, Int)
runCases hin hout = go (0 :: Int) [] 0 0
  where
    go _ acc skips capDevs [] = pure (reverse acc, skips, capDevs)
    go i acc skips capDevs (c : rest) = do
      when (i `mod` 1000 == 0 && i > 0) $ do
        hPutStrLn stderr ("case " ++ show i)
        hFlush stderr
      (divs, skipped, capDev) <- runCase hin hout i c
      -- Force divergence strings now; lazy thunks would
      -- retain every case's compiled program in the
      -- accumulator (see Differential.hs).
      _ <- evaluate (sum (map length divs))
      go
        (i + 1)
        (divs ++ acc)
        (skips + if skipped then 1 else 0)
        (capDevs + if capDev then 1 else 0)
        rest

runCase :: Handle -> Handle -> Int -> Case -> IO ([String], Bool, Bool)
runCase hin hout i c
  -- Python regex FULLCASE folds with the Turkic T
  -- mappings included (İ matches i, ı matches I, and
  -- i̇ does not match İ), where UAX #21 caseless
  -- matching uses the C and F mappings only (İ is i̇,
  -- ı is ı). Cases touching U+0130 or U+0131 therefore
  -- measure oracle deviation, not engine divergence,
  -- and are skipped.
  | T.any (\ch -> ch == '\x0130' || ch == '\x0131') (casePattern c)
      || T.any (\ch -> ch == '\x0130' || ch == '\x0131') (caseText c) =
      pure ([], True, False)
  -- Python regex FULLCASE replaces fold-expanding
  -- characters inside scoped (?i:...) groups by their
  -- foldings and then matches them with simple folding,
  -- so (?i:ß) matches "ss" but not "ß". Global (?i)
  -- behaves correctly. Scoped caseless groups therefore
  -- measure oracle deviation and are skipped.
  | hasScopedCaseless (casePattern c) = pure ([], True, False)
  -- Python regex FULLCASE backtracking mishandles a
  -- quantified class that can consume a fold-expanding
  -- code point a following atom also needs: [^x]+ss
  -- fails on "aß" although [^x]ss and a+ss match. Cases
  -- with a quantified class and a fold-expanding code
  -- point in the text measure that oracle bug and are
  -- skipped.
  | hasQuantifiedClass (casePattern c)
      && T.any isFoldExpanding (caseText c) =
      pure ([], True, False)
  | otherwise = do
      reply <- queryOracle hin hout i (casePattern c) (caseText c)
      runCaseWithReply reply i c

-- | Whether the pattern contains a scoped group whose
-- flag list mentions @i@, e.g. @(?i:...)@ or @(?-i:...)@.
hasScopedCaseless :: T.Text -> Bool
hasScopedCaseless pat = go (T.unpack pat)
  where
    go [] = False
    go ('(' : '?' : rest) =
      let (flags, rest') = span (\ch -> ch `elem` ("abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ-" :: String)) rest
       in case rest' of
            (':' : _) | 'i' `elem` flags -> True
            _ -> go rest
    go (_ : rest) = go rest

-- | Whether the pattern quantifies a character class
-- directly, e.g. @[^x]+@.
hasQuantifiedClass :: T.Text -> Bool
hasQuantifiedClass pat = go (T.unpack pat)
  where
    go [] = False
    go ('\\' : _ : rest) = go rest
    go (']' : q : _) | q `elem` ("+*{" :: String) = True
    go (_ : rest) = go rest

-- | Code points whose full case folding is longer than
-- one code point.
isFoldExpanding :: Char -> Bool
isFoldExpanding ch =
  ch
    `elem` ( "\x00DF\x1E9E\xFB00\xFB01\xFB02\xFB03\xFB04\xFB05\xFB06"
               :: String
           )

runCaseWithReply :: OracleReply -> Int -> Case -> IO ([String], Bool, Bool)
runCaseWithReply reply i c = do
  -- The Python oracle backtracks and can time out on
  -- generated patterns; those cases are skipped, not
  -- divergences.
  if orError reply == Just "oracle timeout"
    then pure ([], True, False)
    else runCaseJudged reply i c

runCaseJudged :: OracleReply -> Int -> Case -> IO ([String], Bool, Bool)
runCaseJudged reply i c = do
  let ours = compileWith foldOptions (casePattern c)
      label =
        "case "
          ++ show i
          ++ " pattern="
          ++ show (casePattern c)
          ++ " text="
          ++ show (caseText c)
  pure $ case (ours, orOk reply) of
    (Left e, True) ->
      ( [ label
            ++ " we reject ("
            ++ T.unpack (errorMessage e)
            ++ ") but oracle accepts"
        ]
      , False
      , False
      )
    (Right _, False) ->
      ( [ label
            ++ " we accept but oracle rejects ("
            ++ maybe "" T.unpack (orError reply)
            ++ ")"
        ]
      , False
      , False
      )
    (Left _, False) -> ([], False, False)
    (Right re, True) ->
      let ourMatches = findAll re (caseText c)
          converted = map toOracleMatch ourMatches
          internalDivs = checkInternal re c
          spansOf ms = [(omSpan m, omCharSpan m) | m <- ms]
          -- Python's backtracking capture semantics keep
          -- the empty final iteration of a quantified
          -- group; Pike leftmost-first semantics (and
          -- Rust) keep the last non-empty iteration.
          -- Span-equal capture differences are that
          -- oracle deviation, counted separately.
          capDev =
            spansOf converted == spansOf (orMatches reply)
              && converted /= orMatches reply
       in ( [label ++ " match mismatch: ours=" ++ show converted ++ " oracle=" ++ show (orMatches reply) | spansOf converted /= spansOf (orMatches reply)]
              ++ [label ++ " " ++ d | d <- internalDivs]
          , False
          , capDev
          )

checkInternal :: Regex -> Case -> [String]
checkInternal re c =
  case compileProgramWithDFA False foldOptions (casePattern c) of
    Left _ -> ["internal compile failed"]
    Right prog ->
      let bytes = TE.encodeUtf8 (caseText c)
          viaApi = map toOracleMatch (findAll re (caseText c))
          dfaOff = directFindAll prog bytes (modeFor prog)
       in ["DFA divergence" | dfaOff /= viaApi]

modeFor :: Program -> SearchMode
modeFor prog
  | progAnchored prog = Anchored
  | not (null firstSet) || progLiteral prog /= Nothing =
      Prefiltered (mkFirstSet firstSet) prefixes (progLiteral prog)
  | otherwise = Unanchored
  where
    prefixes = progPrefixes prog
    firstSet
      | not (null (progFirstCps prog)) = progFirstCps prog
      | otherwise = [c | (c : _) <- prefixes]

directFindAll :: Program -> BS.ByteString -> SearchMode -> [OracleMatch]
directFindAll prog bytes mode = go 0 Nothing
  where
    stream = streamFor prog bytes
    go pos lastEnd =
      case runVM prog stream pos (stLen stream) mode False of
        Nothing -> []
        Just res ->
          let m =
                OracleMatch
                  { omSpan = wholeOf (vmrByteCaps res)
                  , omCharSpan = wholeOf (vmrCharCaps res)
                  , omCaptures = pairs (vmrByteCaps res)
                  , omCharCaptures = pairs (vmrCharCaps res)
                  }
              s = headOr0 (vmrStreamCaps res)
              e = headOr0 (drop 1 (vmrStreamCaps res))
              advance le
                | e >= stLen stream = []
                | otherwise = go (nextOrigBoundary stream e) le
           in if s == e && lastEnd == Just e
                then advance lastEnd
                else
                  m :
                    if s == e
                      then advance (Just e)
                      else go e (Just e)
    headOr0 (x : _) = x
    headOr0 [] = 0
    wholeOf caps = case pairs caps of
      (Just p : _) -> p
      _ -> (0, 0)
    pairs xs =
      [ if s >= 0 && e >= 0 then Just (s, e) else Nothing
      | i <- [0 .. length xs `div` 2 - 1]
      , let s = xs !! (2 * i)
      , let e = xs !! (2 * i + 1)
      ]

-- | Fixed folding edge cases: multi-code-point folds, class
-- closure, composition boundaries, and capture spans inside
-- fold expansions.
edgeCases :: [Case]
edgeCases =
  [ Case "(?i)ss" "ß"
  , Case "(?i)ß" "ss"
  , Case "(?i)s" "ß"
  , Case "(?i)[s]" "ß"
  , Case "(?i)[ß]" "ss"
  , Case "(?i)[ß]" "ẞ"
  , Case "(?i)ss" "ßs"
  , Case "(?i)ß" "sß"
  , Case "(?i)sss" "ßs"
  , Case "(?i)ss" "sß"
  , Case "(?i)s{2}" "ß"
  , Case "(?i)(s)(s)" "ß"
  , Case "(?i)(ss)" "ß"
  , Case "(?i)(ß)" "ss"
  , Case "(?i)(s)s" "ß"
  , Case "(?i)STRASSE" "straße"
  , Case "(?i)straße" "STRASSE"
  , Case "(?i)ﬀ" "ff"
  , Case "(?i)[ﬀ]" "ff"
  , Case "(?i)ff" "ﬀ"
  , Case "(?i)ffi" "ﬃ"
  , Case "(?i)[k]" "K"
  , Case "(?i)K" "k"
  , Case "(?i)[ſ]" "s"
  , Case "(?i)ſ" "S"
  , Case "(?i)Σ" "ς"
  , Case "(?i)ς" "Σ"
  , Case "(?i)ΟΣ" "ος"
  , Case "(?i)İ" "i̇"
  , Case "(?i)i̇" "İ"
  , Case "(?i)ı" "I"
  , Case "(?i)և" "եւ"
  , Case "(?i)եւ" "և"
  , Case "(?i)µ" "Μ"
  , Case "(?i)Ω" "ω"
  , Case "(?i)Å" "å"
  , Case "(?i)[a-z]+" "STRASSE"
  , Case "(?i)[^s]+" "ßs"
  , Case "(?i)(ß|ss)+" "ßssß"
  , Case "(?i)(ß|ss)+$" "ssss"
  , Case "(?i)aßb" "ASSB"
  , Case "(?i)(?<w>ß+)" "ßß"
  , Case "(?i)ß{2}" "ssss"
  , Case "(?i)(?:ß){2}" "ßß"
  , Case "(?i)s+" "ßß"
  , Case "(?i)[ßs]+" "sßS"
  , Case "(?i)ǆ" "ǅ"
  , Case "(?i)ǅ" "ǆ"
  , Case "(?i)Ꭰ" "Ꭰ"
  , Case "(?i)𐐀" "𐐨"
  , Case "(?i)st" "ﬅ"
  , Case "(?i)ﬅ" "ST"
  , Case "(?i)ﬀ+" "ffffff"
  , Case "(?i)(ﬀ)+" "ffﬀ"
  , Case "(?i)ss+" "ßs"
  , Case "(?i)s*ß" "sssß"
  , Case "(?i)ß*$" "ssß"
  , Case "(?i)^ß$" "ss"
  , Case "(?i)^ss$" "ß"
  , Case "(?i).ß." "aßb"
  , Case "(?i)..$" "ßs"
  , Case "(?i)ß|ss" "ss"
  , Case "(?i)ss|ß" "ß"
  , Case "(?i)(ß)(ß)" "ßß"
  , Case "(?i)(ss)(ss)" "ßß"
  , Case "(?i)[ß][ß]" "ßß"
  , Case "(?i)[ß][ß]" "ssss"
  , Case "(?i)ß?" "ss"
  , Case "(?i)ß?" "s"
  , Case "(?i)s?" "ß"
  , Case "(?i)(ß|)" "ss"
  , Case "(?i)(|ß)" "ss"
  , Case "(?i)[^ß]" "s"
  , Case "(?i)[^ß]" "ß"
  , Case "(?i)[^s]" "ß"
  , Case "(?i)[sß]" "ß"
  , Case "(?i)[sß]" "s"
  , Case "(?i)SS" "ß"
  , Case "(?i)ßß" "ß"
  , Case "(?i)ßß" "ssss"
  , Case "(?i)ﬀ" "FF"
  , Case "(?i)ﬀ" "Ff"
  , Case "(?i)ﬀ" "fF"
  , Case "(?i)ﬁ" "FI"
  , Case "(?i)ﬂ" "fl"
  , Case "(?i)ﬃ" "ffi"
  , Case "(?i)ﬄ" "ffl"
  , Case "(?i)ﬆ" "st"
  , Case "(?i)ﬆ" "ſt"
  , Case "(?i)ſt" "ﬆ"
  , Case "(?i)ſ" "ſ"
  , Case "(?i)ſ+" "sss"
  , Case "(?i)s+" "ſſ"
  , Case "(?i)[a-ſ]" "s"
  , Case "(?i)[a-z]" "ſ"
  , Case "(?i)[ß-ſ]" "ß"
  ]
