{-# LANGUAGE OverloadedStrings #-}

-- | Differential testing against the Rust @regex@ oracle.
--
-- Usage: differential [--cases N] [--seed S] [--oracle PATH]
--
-- Patterns are compiled with Rust-matching options (simple
-- case folding, no canonical equivalence): the oracle cannot
-- judge the UAX #21 paths, which have their own differentials.
-- Each generated case runs in find-all mode on both engines
-- and compares compile success, match spans, and all capture
-- spans in byte and code-point offsets. Every case also runs
-- through the plain VM with the DFA disabled and with the
-- prefilter disabled, and both must agree with the public
-- API. A fixed list of invalid patterns checks
-- compile-failure agreement. Exit status is nonzero when any
-- divergence is found.
module Main (main) where

import Control.Monad (when)
import qualified Data.ByteString as BS
import Data.Maybe (fromMaybe)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Control.Exception (evaluate)
import System.Environment (getArgs, lookupEnv)
import System.Exit (exitFailure, exitSuccess)
import System.IO (Handle, hClose, hFlush, hPutStrLn, stderr)
import System.Process
  ( CreateProcess (..)
  , StdStream (..)
  , createProcess
  , proc
  )
import Test.QuickCheck.Gen (unGen)
import Test.QuickCheck.Random (mkQCGen)

import Gen (Case (..), genCase)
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

-- | Options matching Rust @regex@ semantics.
rustOptions :: Options
rustOptions =
  defaultOptions
    { optCanonicalEquivalence = False
    , optFullCaseFolding = False
    }

main :: IO ()
main = do
  args <- getArgs
  let cases = optInt args "--cases" 20000
      seed = optInt args "--seed" 20261207
  oraclePath <- case optStr args "--oracle" of
    Just p -> pure p
    Nothing ->
      fromMaybe
        "/home/hatch/workspace/haskell-regex-oracle/target/release/haskell-regex-oracle"
        <$> lookupEnv "ORACLE_BIN"
  (Just hin, Just hout, _, _) <-
    createProcess
      (proc oraclePath [])
        {std_in = CreatePipe, std_out = CreatePipe}
  let gen = mkQCGen seed
      testCases = unGen (sequence (replicate cases genCase)) gen 30
  divergences <- runCases hin hout testCases
  errDivs <- runErrorCases hin hout
  hClose hin
  hClose hout
  let allDivs = divergences ++ errDivs
  putStrLn ("cases: " ++ show cases)
  putStrLn ("error-pattern cases: " ++ show (length errorPatterns))
  putStrLn ("divergences: " ++ show (length allDivs))
  mapM_ (putStrLn . ("DIVERGENCE: " ++)) (take 40 allDivs)
  when (length allDivs > 40) $
    putStrLn ("... and " ++ show (length allDivs - 40) ++ " more")
  if null allDivs then exitSuccess else exitFailure

optInt :: [String] -> String -> Int -> Int
optInt args name def = case dropWhile (/= name) args of
  (_ : v : _) -> read v
  _ -> def

optStr :: [String] -> String -> Maybe String
optStr args name = case dropWhile (/= name) args of
  (_ : v : _) -> Just v
  _ -> Nothing

runCases ::
  Handle -> Handle -> [Case] -> IO [String]
runCases hin hout = go (0 :: Int) []
  where
    go _ acc [] = pure (reverse acc)
    go i acc (c : rest) = do
      when (i `mod` 1000 == 0) $ do
        hPutStrLn stderr ("case " ++ show i)
        hFlush stderr
      divs <- runCase hin hout i c
      -- Force the divergence strings now: left lazy, each
      -- case's thunks retain its compiled program and match
      -- lists in the accumulator, which grows without bound
      -- over tens of thousands of cases.
      _ <- evaluate (sum (map length divs))
      go (i + 1) (divs ++ acc) rest

runCase :: Handle -> Handle -> Int -> Case -> IO [String]
runCase hin hout i c = do
  reply <- queryOracle hin hout i (casePattern c) (caseText c)
  let ours = compileWith rustOptions (casePattern c)
      label =
        "case "
          ++ show i
          ++ " pattern="
          ++ show (casePattern c)
          ++ " text="
          ++ show (caseText c)
  pure $ case (ours, orOk reply) of
    (Left e, True) ->
      [ label
          ++ " we reject ("
          ++ T.unpack (errorMessage e)
          ++ ") but oracle accepts"
      ]
    (Right _, False) ->
      [ label
          ++ " we accept but oracle rejects ("
          ++ maybe "" T.unpack (orError reply)
          ++ ")"
      ]
    (Left _, False) -> []
    (Right re, True) ->
      let ourMatches = findAll re (caseText c)
          converted = map toOracleMatch ourMatches
          internalDivs = checkInternal re c
          isMatchDiv =
            isMatch re (caseText c) /= not (null ourMatches)
       in [label ++ " match mismatch: ours=" ++ show converted ++ " oracle=" ++ show (orMatches reply) | converted /= orMatches reply]
            ++ [label ++ " " ++ d | d <- internalDivs]
            ++ [label ++ " isMatch divergence" | isMatchDiv]

-- | Compare the public API against direct VM searches with
-- the DFA disabled and with the prefilter disabled.
checkInternal :: Regex -> Case -> [String]
checkInternal re c =
  case compileProgramWithDFA False rustOptions (casePattern c) of
    Left _ -> ["internal compile failed"]
    Right prog ->
      let bytes = TE.encodeUtf8 (caseText c)
          viaApi = map toOracleMatch (findAll re (caseText c))
          dfaOff = directFindAll prog bytes (modeFor prog)
          progNoPrefilter =
            prog {progPrefixes = [], progFirstCps = [], progLiteral = Nothing}
          prefilterOff =
            directFindAll progNoPrefilter bytes (modeFor progNoPrefilter)
       in ["DFA divergence" | dfaOff /= viaApi]
            ++ ["prefilter divergence" | prefilterOff /= viaApi]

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

errorPatterns :: [T.Text]
errorPatterns =
  [ "["
  , "("
  , "a{2,1}"
  , "\\1"
  , "(?=a)"
  , "(?<=a)"
  , "(?<!a)"
  , "\\Z"
  , "(?<n>a)(?<n>b)"
  , "\\p{Foo}"
  , "[a-\\d]"
  , "*a"
  , "a{"
  , "\\x{110000}"
  , "(?q)"
  , "[z-a]"
  , "\\b{foo}"
  , "(?>a)"
  , "(?(1)a|b)"
  , "[\\b]"
  , "\\k<n>"
  , "(?P<n>a)(?P=n)"
  , "a\\"
  , "[a"
  , "(?<1a>x)"
  , "(?-u)\\p{L}"
  ]

runErrorCases :: Handle -> Handle -> IO [String]
runErrorCases hin hout = go 0 errorPatterns
  where
    go _ [] = pure []
    go i (p : rest) = do
      reply <- queryOracle hin hout (1000000 + i) p "abc"
      let ours = compileWith rustOptions p
          divs = case (ours, orOk reply) of
            (Right _, False) ->
              ["error-pattern " ++ show p ++ ": we accept, oracle rejects"]
            (Left _, True) ->
              ["error-pattern " ++ show p ++ ": we reject, oracle accepts"]
            _ -> []
      rest' <- go (i + 1) rest
      pure (divs ++ rest')
