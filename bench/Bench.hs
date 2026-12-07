{-# LANGUAGE OverloadedStrings #-}

-- | Benchmarks against regex-tdfa on named workloads, plus
-- adversarial-pattern timings and VM step counts.
--
-- Method: a deterministic 1.42 MB log-like corpus (11,000 blocks,
-- 2 dates and 2 emails per block) is split into 5 line-aligned
-- chunks; each chunk's find-all is timed with a monotonic clock
-- and fully forced, including capture spans; times are summed.
-- MB/s is corpus bytes over total time. Match counts and capture
-- checksums are cross-checked between engines (the corpus is
-- ASCII, so byte and code-point offsets coincide). The anchored
-- workload runs a full-line match with captures on every line.
-- Adversarial patterns report wall-clock time and the VM
-- thread-step count, which is machine-independent.
module Main (main) where

import Control.DeepSeq (force)
import Control.Exception (evaluate)
import Control.Monad (forM_)
import Data.Array (elems)
import qualified Data.ByteString as BS
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import qualified Data.Vector as V
import Text.Printf (printf)
import Text.Regex.Base.RegexLike (matchAllText, matchOnceText)
import Text.Regex.TDFA (Regex, makeRegex)
import Text.Regex.TDFA.Text ()

import qualified Text.Regex.Pike as P
import Text.Regex.Pike.Internal
  ( SearchMode (..)
  , VMResult (..)
  , compileProgram
  , programSize
  , runVM
  )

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

chunks :: [T.Text]
chunks =
  let ls = T.lines corpus
      per = length ls `div` 5
   in [ T.unlines (take per (drop (i * per) ls)) | i <- [0 .. 4] ]

timeIt :: IO Int -> IO (Int, Double)
timeIt action = do
  start <- getCurrentTime
  n <- action >>= evaluate . force
  end <- getCurrentTime
  pure (n, realToFrac (diffUTCTime end start))

-- | Checksum over matches: whole-match lengths plus group
-- lengths, forcing capture materialization.
pikeChecksum :: [P.Match] -> Int
pikeChecksum ms =
  sum
    [ (P.spanEnd (P.matchSpan m) - P.spanStart (P.matchSpan m))
        + sum
          [ P.spanEnd s - P.spanStart s
          | Just s <- V.toList (P.matchGroups m)
          ]
    | m <- ms
    ]

benchPike :: T.Text -> IO (Int, Int, Double)
benchPike pat = case P.compile pat of
  Left e -> error (T.unpack (P.errorMessage e))
  Right re -> do
    results <-
      mapM
        ( \c ->
            timeIt
              ( pure
                  ( let ms = P.findAll re c
                     in length ms * 1000003 + pikeChecksum ms
                  )
              )
        )
        chunks
    let counts = [n `div` 1000003 | (n, _) <- results]
        checks = [n `mod` 1000003 | (n, _) <- results]
    pure (sum counts, sum checks, sum (map snd results))

benchTdfa :: String -> IO (Int, Int, Double)
benchTdfa pat = do
  let re = makeRegex pat :: Regex
  results <-
    mapM
      ( \c ->
          timeIt
            ( pure
                ( let ms = matchAllText re c
                   in length ms * 1000003
                        + sum
                          [ l
                          | m <- ms
                          , (_, (o, l)) <- elems m
                          , o >= 0
                          ]
                )
            )
      )
      chunks
  let counts = [n `div` 1000003 | (n, _) <- results]
      checks = [n `mod` 1000003 | (n, _) <- results]
  pure (sum counts, sum checks, sum (map snd results))

mbps :: Double -> Double
mbps secs =
  fromIntegral (BS.length (TE.encodeUtf8 corpus)) / secs / 1000000

workload :: String -> T.Text -> String -> IO ()
workload name pikePat tdfaPat = do
  (pn, pc, pt) <- benchPike pikePat
  (tn, tc, tt) <- benchTdfa tdfaPat
  printf
    "%-28s regex-pike %8.2f MB/s (%d matches, checksum %d)   regex-tdfa %8.2f MB/s (%d matches, checksum %d)%s\n"
    name
    (mbps pt)
    pn
    pc
    (mbps tt)
    tn
    tc
    (if pn == tn && pc == tc then "" else "  <-- MISMATCH" :: String)

-- | Anchored workload: full-line match with captures on every
-- corpus line.
anchoredWorkload :: IO ()
anchoredWorkload = do
  let ls = T.lines corpus
      pikePat = "(\\d{4})-(\\d{2})-(\\d{2}) .*"
      tdfaPat = "^([0-9]{4})-([0-9]{2})-([0-9]{2}) .*" :: String
  (pc, pt) <- case P.compile pikePat of
    Left e -> error (T.unpack (P.errorMessage e))
    Right re ->
      timeIt
        ( pure
            ( sum
                [ maybe 0 (const 1) (P.fullMatch re l)
                    + maybe 0 (pikeChecksum . (: [])) (P.fullMatch re l)
                | l <- ls
                ]
            )
        )
  let tre = makeRegex tdfaPat :: Regex
  (tc, tt) <-
    timeIt
      ( pure
          ( sum
              [ case matchOnceText tre l of
                  Nothing -> 0
                  Just (_, m, _) ->
                    1 + sum [l | (_, (o, l)) <- elems m, o >= 0]
              | l <- ls
              ]
          )
      )
  printf
    "%-28s regex-pike %8.2f MB/s (checksum %d)   regex-tdfa %8.2f MB/s (checksum %d)%s\n"
    ("anchored captures" :: String)
    (mbps pt)
    pc
    (mbps tt)
    tc
    (if pc == tc then "" else "  <-- MISMATCH" :: String)

adversarial :: T.Text -> T.Text -> IO ()
adversarial pat txt = case P.compile pat of
  Left e -> error (T.unpack (P.errorMessage e))
  Right re -> do
    (_, t) <- timeIt (pure (if P.isMatch re txt then 1 else 0))
    let steps = case compileProgram P.defaultOptions pat of
          Left _ -> -1
          Right prog ->
            case runVM prog (TE.encodeUtf8 txt) 0 0 Unanchored False of
              Just res -> vmrSteps res
              Nothing -> -1
        m = case compileProgram P.defaultOptions pat of
          Left _ -> 0
          Right prog -> programSize prog
        n = T.length txt
        bound = 2 * (n + 1) * m
    printf
      "%-28s n=%-7d %8.2f ms   steps=%d (bound %d, m=%d)\n"
      (T.unpack pat)
      n
      (t * 1000)
      steps
      bound
      m

main :: IO ()
main = do
  putStrLn ("corpus bytes: " ++ show (BS.length (TE.encodeUtf8 corpus)))
  workload "date find-all" "\\d{4}-\\d{2}-\\d{2}" "[0-9]{4}-[0-9]{2}-[0-9]{2}"
  workload "email extraction" "[A-Za-z]+@[A-Za-z]+\\.[a-z]+" "[A-Za-z]+@[A-Za-z]+\\.[a-z]+"
  workload "log search" "ERROR|WARN" "ERROR|WARN"
  workload "capture extraction" "(\\d{4})-(\\d{2})-(\\d{2})" "([0-9]{4})-([0-9]{2})-([0-9]{2})"
  workload "unicode words" "\\p{L}+" "[A-Za-z]+"
  anchoredWorkload
  putStrLn "adversarial:"
  forM_ [1000, 10000, 100000] $ \n -> do
    adversarial "(a+)+$" (T.replicate n "a" <> "b")
    adversarial "(x+x+)+y" (T.replicate n "x")
    adversarial "(a|aa)+$" (T.replicate n "a" <> "b")
    adversarial "((a+)+)+$" (T.replicate n "a" <> "b")
    adversarial "(a*)*b" (T.replicate n "a")
