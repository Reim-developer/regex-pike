{-# LANGUAGE OverloadedStrings #-}

-- | Benchmarks against regex-tdfa on named workloads, plus
-- adversarial-pattern timings and VM step counts.
--
-- Method: a deterministic 1.28 MB log-like corpus (11,000 blocks,
-- 2 dates and 2 emails per block) is split into 5 line-aligned
-- chunks; each chunk's find-all is timed with a monotonic clock
-- and fully forced, including capture spans; times are summed.
-- MB/s is corpus bytes over total time. Each workload runs once
-- untimed (warmup, forcing the corpus) and then three times;
-- the best (minimum) total time is reported, for both engines.
-- Match counts and capture
-- checksums are cross-checked between engines (the corpus is
-- ASCII, so byte and code-point offsets coincide). The anchored
-- workload runs a full-line match with captures on every line.
-- Adversarial patterns report wall-clock time (best of five)
-- and the VM thread-step count, which is machine-independent.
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
  , compileProgram
  , programSize
  , runVMCounted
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

-- | Run a computation once untimed, then three times timed;
-- return the result and the best (minimum) time. The
-- computation takes the run index so each run is a fresh
-- evaluation: a shared pure thunk would be memoized after
-- the warmup and time as zero.
bestOf3 :: (Int -> Int) -> IO (Int, Double)
bestOf3 compute = do
  _ <- evaluate (force (compute 0))
  rs <- mapM (\i -> timeIt (pure (compute i))) [1 .. 3 :: Int]
  pure (case rs of (r : _) -> fst r; [] -> 0, minimum (map snd rs))

-- | Rotate a list by the run index; used to keep timed
-- computations index-dependent.
rotate :: Int -> [a] -> [a]
rotate i xs = drop k xs ++ take k xs
  where
    k = if null xs then 0 else i `mod` length xs

-- | Checksum over matches: sum of all group lengths (group 0
-- is the whole match), forcing capture materialization.
pikeChecksum :: [P.Match] -> Int
pikeChecksum ms =
  sum
    [ P.spanEnd s - P.spanStart s
    | m <- ms
    , Just s <- V.toList (P.matchGroups m)
    ]

benchPike :: T.Text -> IO (Int, Int, Double)
benchPike pat = case P.compile pat of
  Left e -> error (T.unpack (P.errorMessage e))
  Right re -> do
    (n, t) <- bestOf3 (pikeWorkload re)
    pure (n `div` 1000003, n `mod` 1000003, t)

{-# NOINLINE pikeWorkload #-}
pikeWorkload :: P.Regex -> Int -> Int
pikeWorkload re i =
  sum
    [ let ms = P.findAll re c
       in length ms * 1000003 + pikeChecksum ms
    | c <- rotate i chunks
    ]

benchTdfa :: String -> IO (Int, Int, Double)
benchTdfa pat = do
  let re = makeRegex pat :: Regex
  (n, t) <- bestOf3 (tdfaWorkload re)
  pure (n `div` 1000003, n `mod` 1000003, t)

{-# NOINLINE tdfaWorkload #-}
tdfaWorkload :: Regex -> Int -> Int
tdfaWorkload re i =
  sum
    [ let ms = matchAllText re c
       in length ms * 1000003
            + sum
              [ l
              | m <- ms
              , (_, (o, l)) <- elems m
              , o >= 0
              ]
    | c <- rotate i chunks
    ]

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
    Right re -> bestOf3 (anchoredPike re ls)
  let tre = makeRegex tdfaPat :: Regex
  (tc, tt) <- bestOf3 (anchoredTdfa tre ls)
  printf
    "%-28s regex-pike %8.2f MB/s (checksum %d)   regex-tdfa %8.2f MB/s (checksum %d)%s\n"
    ("anchored captures" :: String)
    (mbps pt)
    pc
    (mbps tt)
    tc
    (if pc == tc then "" else "  <-- MISMATCH" :: String)

{-# NOINLINE anchoredPike #-}
anchoredPike :: P.Regex -> [T.Text] -> Int -> Int
anchoredPike re ls i =
  sum
    [ maybe 0 (const 1) (P.fullMatch re l)
        + maybe 0 (pikeChecksum . (: [])) (P.fullMatch re l)
    | l <- rotate i ls
    ]

{-# NOINLINE anchoredTdfa #-}
anchoredTdfa :: Regex -> [T.Text] -> Int -> Int
anchoredTdfa tre ls i =
  sum
    [ case matchOnceText tre l of
        Nothing -> 0
        Just (_, m, _) ->
          1 + sum [len | (_, (o, len)) <- elems m, o >= 0]
    | l <- rotate i ls
    ]

{-# NOINLINE adversarialOnce #-}
adversarialOnce :: P.Regex -> T.Text -> Int -> Int
adversarialOnce re txt i =
  if P.isMatch re (T.drop (i `div` 1000000) txt) then 1 else 0

adversarial :: T.Text -> T.Text -> IO ()
adversarial pat txt = case P.compile pat of
  Left e -> error (T.unpack (P.errorMessage e))
  Right re -> do
    ts <-
      mapM
        (\i -> snd <$> timeIt (pure (adversarialOnce re txt i)))
        [1 .. 5 :: Int]
    let t = minimum ts
    let (steps, m) = case compileProgram P.defaultOptions pat of
          Left _ -> (-1, 0)
          Right prog ->
            ( snd (runVMCounted prog (TE.encodeUtf8 txt) 0 0 Unanchored False)
            , programSize prog
            )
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
