-- Finding all matches: findAll enumerates non-overlapping matches
-- left to right; the list is lazy.
module Main (main) where

import Text.Regex.Pike

main :: IO ()
main =
  case compile "\\d{4}-\\d{2}-\\d{2}" of
    Left e -> putStrLn ("compile error: " ++ show (errorMessage e))
    Right re ->
      mapM_
        (putStrLn . show . matchText)
        (findAll re "from 2026-12-07 to 2027-01-15")
