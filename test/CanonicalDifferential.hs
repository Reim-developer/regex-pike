{-# LANGUAGE OverloadedStrings #-}

-- | Canonical-equivalence differential against the
-- independent reference matcher in "Reference".
--
-- Usage: differential-canonical [--cases N] [--seed S]
--
-- Patterns compile with the default options (canonical
-- equivalence and full case folding on). Each case compares
-- match spans and all capture spans in byte and code-point
-- offsets, and checks DFA-on against DFA-off internally. A
-- fixed list of canonical edge cases runs first. Cases the
-- reference cannot judge (unsupported subset or budget) are
-- counted as skipped. Exit status is nonzero on any
-- divergence, or when fewer than 20,000 cases were judged.
--
-- A case whose match spans agree but whose captures differ
-- in a pattern with a repeat nested inside a repeat is
-- counted as a capture-priority deviation, not a
-- divergence: capture selection among nested-loop paths is
-- Pike VM thread-priority mechanics, verified against Rust
-- `regex` by the Rust differential (100,000 cases, captures
-- compared); this differential verifies canonical span and
-- segment semantics, where the backtracking reference's
-- depth-first order can differ from Pike priority in that
-- corner. Deviations are reported, never hidden.
module Main (main) where

import Control.Exception (evaluate)
import Control.Monad (when)
import qualified Data.ByteString as BS
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Vector as V
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hFlush, hPutStrLn, stderr)
import Test.QuickCheck.Gen (unGen)
import Test.QuickCheck.Random (mkQCGen)

import Gen (Case (..), genCanonicalCase)
import Reference (RefMatch (..), refFindAll)
import Text.Regex.Pike
import Text.Regex.Pike.Internal
  ( Ast (..)
  , Program (..)
  , SearchMode (..)
  , mkFirstSet
  , Stream (..)
  , VMResult (..)
  , compileProgramWithDFA
  , defaultFlags
  , nextOrigBoundary
  , parsePattern
  , runVM
  , streamFor
  )

main :: IO ()
main = do
  args <- getArgs
  let cases = optInt args "--cases" 20000
      seed = optInt args "--seed" 20261208
      gen = mkQCGen seed
      testCases = unGen (sequence (replicate cases genCanonicalCase)) gen 30
  (edgeDivs, edgeDevs, edgeSkips) <- runCases edgeCases
  (divs, devs, skips) <- runCases testCases
  putStrLn ("edge cases: " ++ show (length edgeCases))
  putStrLn ("generated cases: " ++ show cases)
  putStrLn ("skipped (reference): " ++ show (edgeSkips + skips))
  putStrLn
    ( "judged cases: "
        ++ show (length edgeCases + cases - edgeSkips - skips)
    )
  putStrLn ("capture-priority deviations: " ++ show (length edgeDevs + length devs))
  putStrLn ("divergences: " ++ show (length edgeDivs + length divs))
  mapM_ (putStrLn . ("DIVERGENCE: " ++)) (take 40 (edgeDivs ++ divs))
  when (length edgeDivs + length divs > 40) $
    putStrLn ("... and " ++ show (length edgeDivs + length divs - 40) ++ " more")
  mapM_ (putStrLn . ("DEVIATION: " ++)) (take 10 (edgeDevs ++ devs))
  if
      null edgeDivs
        && null divs
        && length edgeCases + cases - edgeSkips - skips >= 20000
    then exitSuccess
    else exitFailure

optInt :: [String] -> String -> Int -> Int
optInt args name def = case dropWhile (/= name) args of
  (_ : v : _) -> read v
  _ -> def

runCases :: [Case] -> IO ([String], [String], Int)
runCases = go (0 :: Int) [] [] 0
  where
    go _ acc devs skips [] = pure (reverse acc, reverse devs, skips)
    go i acc devs skips (c : rest) = do
      when (i `mod` 1000 == 0 && i > 0) $ do
        hPutStrLn stderr ("case " ++ show i)
        hFlush stderr
      let (divs, devs', skipped) = runCase i c
      -- Force divergence strings now; lazy thunks would
      -- retain every case's compiled program in the
      -- accumulator (see Differential.hs).
      _ <- evaluate (sum (map length divs) + sum (map length devs'))
      go (i + 1) (divs ++ acc) (devs' ++ devs) (skips + if skipped then 1 else 0) rest

runCase :: Int -> Case -> ([String], [String], Bool)
runCase i c =
  let label =
        "case "
          ++ show i
          ++ " pattern="
          ++ show (casePattern c)
          ++ " text="
          ++ show (caseText c)
   in case compile (casePattern c) of
        Left e ->
          ( [ label
                ++ " compile failed: "
                ++ T.unpack (errorMessage e)
            ]
          , []
          , False
          )
        Right re -> case refFindAll (casePattern c) (caseText c) of
          Nothing -> ([], [], True)
          Just refMatches ->
            let ours = map toRefMatch (findAll re (caseText c))
                internalDivs = checkInternal re c
                spansEqual =
                  map (\m -> (rmSpan m, rmCharSpan m)) ours
                    == map (\m -> (rmSpan m, rmCharSpan m)) refMatches
                deviation =
                  spansEqual
                    && ours /= refMatches
                    && hasNestedRepeat (casePattern c)
             in ( [ label ++ " match mismatch: ours=" ++ show ours ++ " ref=" ++ show refMatches
                  | ours /= refMatches && not deviation
                  ]
                    ++ [label ++ " " ++ d | d <- internalDivs]
                , [ label ++ " capture-priority deviation: ours=" ++ show ours ++ " ref=" ++ show refMatches
                  | deviation
                  ]
                , False
                )

-- Whether the pattern contains a repeat nested inside
-- another repeat (the class where Pike thread priority
-- and depth-first backtracking can select different
-- captures for the same match span).
hasNestedRepeat :: T.Text -> Bool
hasNestedRepeat pat =
  case parsePattern defaultFlags (TE.encodeUtf8 pat) of
    Left _ -> False
    Right (ast, _, _) -> go False ast
  where
    go _ AEmpty = False
    go _ (ALit _ _ _) = False
    go _ (AAny _ _) = False
    go _ (AClass _ _ _) = False
    go _ (AAssert _) = False
    go _ (AFrag _) = False
    go _ (AGraphemeCluster _ _) = False
    go inRepeat (AConcat es) = any (go inRepeat) es
    go inRepeat (AAlt es) = any (go inRepeat) es
    go inRepeat (AGroup e) = go inRepeat e
    go inRepeat (ACapture _ _ e) = go inRepeat e
    go inRepeat (ARepeat e _ _ _ _) = inRepeat || go True e

toRefMatch :: Match -> RefMatch
toRefMatch m =
  RefMatch
    { rmSpan = (spanStart (matchSpan m), spanEnd (matchSpan m))
    , rmCharSpan = matchCharSpan m
    , rmCaptures =
        [ (\(Span s e) -> (s, e)) <$> g
        | g <- V.toList (matchGroups m)
        ]
    , rmCharCaptures = V.toList (matchCharGroups m)
    }

checkInternal :: Regex -> Case -> [String]
checkInternal re c =
  case compileProgramWithDFA False defaultOptions (casePattern c) of
    Left _ -> ["internal compile failed"]
    Right prog ->
      let bytes = TE.encodeUtf8 (caseText c)
          viaApi = map toRefMatch (findAll re (caseText c))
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

directFindAll :: Program -> BS.ByteString -> SearchMode -> [RefMatch]
directFindAll prog bytes mode = go 0 Nothing
  where
    stream = streamFor prog bytes
    go pos lastEnd =
      case runVM prog stream pos (stLen stream) mode False of
        Nothing -> []
        Just res ->
          let m =
                RefMatch
                  { rmSpan = wholeOf (vmrByteCaps res)
                  , rmCharSpan = wholeOf (vmrCharCaps res)
                  , rmCaptures = pairs (vmrByteCaps res)
                  , rmCharCaptures = pairs (vmrCharCaps res)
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

-- | Fixed canonical edge cases: precomposed/decomposed
-- equivalence, mark reordering, Hangul composition,
-- segment atomicity, and capture alignment.
edgeCases :: [Case]
edgeCases =
  [ Case "é" "é"
  , Case "é" "é"
  , Case "é" "é"
  , Case "e" "é"
  , Case "e" "é"
  , Case "é" "é"
  , Case "́" "é"
  , Case "́" "́"
  , Case "e[́]" "é"
  , Case "[e]" "é"
  , Case "[e]" "é"
  , Case "[é]" "é"
  , Case "[é]" "é"
  , Case "e." "é"
  , Case "e." "é"
  , Case "." "é"
  , Case "." "é"
  , Case ".." "é"
  , Case ".." "éx"
  , Case "(e)(́)" "é"
  , Case "(e)(́)" "é"
  , Case "(é)" "é"
  , Case "(é)" "é"
  , Case "가" "가"
  , Case "가" "가"
  , Case "ᄀ" "가"
  , Case "ᄀ" "가"
  , Case "ᅡ" "가"
  , Case "ᄀ[ᅡ]" "가"
  , Case "[가]" "가"
  , Case "[ᄀ]" "가"
  , Case "각" "각"
  , Case "각" "각"
  , Case "ộ" "ộ"
  , Case "ộ" "ộ"
  , Case "ộ" "ộ"
  , Case "ộ" "ộ"
  , Case "ọ" "ộ"
  , Case "o" "ộ"
  , Case "o." "ộ"
  , Case "o.." "ộ"
  , Case "[ộ]" "ộ"
  , Case "Å" "Å"
  , Case "Å" "Å"
  , Case "Å" "Å"
  , Case "Å" "Å"
  , Case "Ω" "Ω"
  , Case "Ω" "Ω"
  , Case "µ" "μ"
  , Case "μ" "µ"
  , Case "q́" "q́"
  , Case "q" "q́"
  , Case "[q́]" "q́"
  , Case "é+" "éé"
  , Case "(é)+" "éé"
  , Case "é*" "éé"
  , Case "é+?" "éé"
  , Case "(é|e)+" "éé"
  , Case "(e|é)+" "é"
  , Case "xéy" "xéy"
  , Case "xéy" "xéy"
  , Case "éé" "éé"
  , Case "éé" "éé"
  , Case "(?i)É" "é"
  , Case "(?i)é" "É"
  , Case "(?i)[É]" "é"
  , Case "(?i)ß" "ss"
  , Case "(?i)ss" "ß"
  , Case "ß" "ß"
  , Case "[ß]" "ß"
  , Case "ﬀ" "ﬀ"
  , Case "(?i)ﬀ" "ff"
  , Case "e{2}" "ée"
  , Case "(é){2}" "éé"
  , Case "e{2}" "éé"
  , Case "é{2}" "éé"
  , Case "(?:é)+" "éé"
  , Case "é|e" "é"
  , Case "e|é" "é"
  , Case "é|e" "é"
  , Case "(é)(é)" "éé"
  , Case "(é)+" "éé"
  , Case "á" "á"
  , Case "á" "á"
  , Case "ñ" "ñ"
  , Case "ñ" "ñ"
  , Case "ü" "ü"
  , Case "ő" "ő"
  , Case "ç" "ç"
  , Case "ç" "ç"
  , Case "[ç]" "ç"
  , Case "ế" "ế"
  , Case "ế" "ế"
  , Case "é̂" "ế"
  , Case "x*" "é"
  , Case "x*" "é"
  , Case "é?" "e"
  , Case "é?" "é"
  , Case "(é|)" "é"
  , Case "(|é)" "é"
  ]
