{-# LANGUAGE OverloadedStrings #-}

-- Replacement: templates with $1 and ${name} references, and
-- function-based replacement.
module Main (main) where

import qualified Data.Text.IO as TIO
import Text.Regex.Pike

main :: IO ()
main =
  case compile "(\\d{4})-(\\d{2})-(\\d{2})" of
    Left e -> putStrLn ("compile error: " ++ show (errorMessage e))
    Right re -> do
      TIO.putStrLn (replace re "$3/$2/$1" "date: 2026-12-07")
      TIO.putStrLn
        (replaceWith re (\m -> "[" <> matchText m <> "]") "date: 2026-12-07")
