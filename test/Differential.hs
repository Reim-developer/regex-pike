{-# LANGUAGE OverloadedStrings #-}

-- | Differential testing against the Rust @regex@ oracle.
--
-- Usage: differential [--cases N] [--seed S] [--oracle PATH]
--
-- Each generated case runs in find-all mode on both engines and
-- compares compile success, match spans, and all capture spans in
-- byte and code-point offsets. Every case also runs with the
-- prefilter disabled (direct VM search) and compares against the
-- public API result. A fixed list of invalid patterns checks
-- compile-failure agreement. Exit status is nonzero when any
-- divergence is found.
module Main (main) where

import Control.Monad (when)
import Data.Aeson (Value (..), decode, encode, object, (.=))
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC
import qualified Data.ByteString.Lazy as BL
import Data.Maybe (fromMaybe)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Vector as V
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
import Text.Regex.Pike
import Text.Regex.Pike.Internal (Program (..), SearchMode (..), VMResult (..), compileProgram, runVM)

data OracleMatch = OracleMatch
  { omSpan :: (Int, Int)
  , omCharSpan :: (Int, Int)
  , omCaptures :: [Maybe (Int, Int)]
  , omCharCaptures :: [Maybe (Int, Int)]
  }
  deriving (Eq, Show)

data OracleReply = OracleReply
  { orOk :: Bool
  , orMatches :: [OracleMatch]
  , orError :: Maybe T.Text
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
      go (i + 1) (divs ++ acc) rest

runCase :: Handle -> Handle -> Int -> Case -> IO [String]
runCase hin hout i c = do
  reply <- queryOracle hin hout i (casePattern c) (caseText c)
  let ours = compile (casePattern c)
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
          prefilterDiv = checkPrefilterOff re c
       in [label ++ " match mismatch: ours=" ++ show converted ++ " oracle=" ++ show (orMatches reply) | converted /= orMatches reply]
            ++ [label ++ " prefilter divergence" | prefilterDiv]

toOracleMatch :: Match -> OracleMatch
toOracleMatch m =
  OracleMatch
    { omSpan = (spanStart (matchSpan m), spanEnd (matchSpan m))
    , omCharSpan = matchCharSpan m
    , omCaptures =
        [ (\(Span s e) -> (s, e)) <$> g
        | g <- V.toList (matchGroups m)
        ]
    , omCharCaptures = V.toList (matchCharGroups m)
    }

-- | Compare the public API against a direct VM search with the
-- prefilter disabled.
checkPrefilterOff :: Regex -> Case -> Bool
checkPrefilterOff re c =
  case compileProgram defaultOptions (casePattern c) of
    Left _ -> False
    Right prog ->
      let prog' = prog {progPrefixes = [], progFirstBytes = []}
          bytes = TE.encodeUtf8 (caseText c)
          direct = directFindAll prog' bytes
          viaApi = map toOracleMatch (findAll re (caseText c))
       in direct /= viaApi

directFindAll :: Program -> BS.ByteString -> [OracleMatch]
directFindAll prog bytes = go 0 0 Nothing
  where
    go posB posC lastEnd =
      case runVM prog bytes posB posC Unanchored False of
        Nothing -> []
        Just res ->
          let caps = pairs (vmrByteCaps res)
              ccaps = pairs (vmrCharCaps res)
              whole = case caps of (c : _) -> c; [] -> Nothing
              cwhole = case ccaps of (c : _) -> c; [] -> Nothing
              m =
                OracleMatch
                  { omSpan = maybe (0, 0) id whole
                  , omCharSpan = maybe (0, 0) id cwhole
                  , omCaptures = caps
                  , omCharCaptures = ccaps
                  }
              (s, e) = omSpan m
              (_, ce) = omCharSpan m
              advance le =
                if e >= BS.length bytes
                  then []
                  else go (e + cpLenAt e) (ce + 1) le
           in if s == e && lastEnd == Just e
                then advance lastEnd
                else
                  m :
                    if s == e
                      then advance (Just e)
                      else go e ce (Just e)
    pairs xs =
      [ if s >= 0 && e >= 0 then Just (s, e) else Nothing
      | i <- [0 .. length xs `div` 2 - 1]
      , let s = xs !! (2 * i)
      , let e = xs !! (2 * i + 1)
      ]
    cpLenAt pos =
      let b = BS.index bytes pos
       in if b < 0x80 then 1 else if b < 0xE0 then 2 else if b < 0xF0 then 3 else 4

queryOracle ::
  Handle -> Handle -> Int -> T.Text -> T.Text -> IO OracleReply
queryOracle hin hout i pat txt = do
  let req =
        encode
          ( object
              [ "id" .= i
              , "pattern" .= pat
              , "text" .= txt
              , "mode" .= ("find_all" :: T.Text)
              ]
          )
  BSC.hPutStrLn hin (BL.toStrict req)
  hFlush hin
  line <- BSC.hGetLine hout
  case decode (BL.fromStrict line) of
    Just v -> pure (parseReply v)
    Nothing -> pure (OracleReply False [] (Just "unparsable oracle reply"))

parseReply :: Value -> OracleReply
parseReply (Object o) =
  OracleReply
    { orOk = KM.lookup "ok" o == Just (Bool True)
    , orMatches = case KM.lookup "matches" o of
        Just (Array ms) -> map parseMatch (V.toList ms)
        _ -> []
    , orError = case KM.lookup "error" o of
        Just (String t) -> Just t
        _ -> Nothing
    }
parseReply _ = OracleReply False [] (Just "bad reply")

parseMatch :: Value -> OracleMatch
parseMatch (Object o) =
  OracleMatch
    { omSpan = pairOf "span"
    , omCharSpan = pairOf "char_span"
    , omCaptures = capsOf "captures"
    , omCharCaptures = capsOf "char_captures"
    }
  where
    pairOf k = case KM.lookup k o of
      Just (Array v) -> (num (v V.! 0), num (v V.! 1))
      _ -> (0, 0)
    capsOf k = case KM.lookup k o of
      Just (Array v) -> map capOf (V.toList v)
      _ -> []
    capOf (Array v) = Just (num (v V.! 0), num (v V.! 1))
    capOf _ = Nothing
    num (Number n) = floor n
    num _ = 0
parseMatch _ = OracleMatch (0, 0) (0, 0) [] []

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
      let ours = compile p
          divs = case (ours, orOk reply) of
            (Right _, False) ->
              ["error-pattern " ++ show p ++ ": we accept, oracle rejects"]
            (Left _, True) ->
              ["error-pattern " ++ show p ++ ": we reject, oracle accepts"]
            _ -> []
      rest' <- go (i + 1) rest
      pure (divs ++ rest')

