{-# LANGUAGE OverloadedStrings #-}

-- | Client for the JSON-lines differential oracles (Rust
-- @regex@ and Python @regex@). Both oracles speak the same
-- protocol: one JSON request per line, one JSON reply per
-- line.
module OracleClient
  ( OracleMatch (..)
  , OracleReply (..)
  , queryOracle
  , toOracleMatch
  ) where

import Data.Aeson (Value (..), decode, encode, object, (.=))
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Char8 as BSC
import qualified Data.ByteString.Lazy as BL
import qualified Data.Text as T
import qualified Data.Vector as V
import System.IO (Handle, hFlush)

import Text.Regex.Pike (Match (..), Span (..))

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
