-- UAX #21 caseless matching with full case folding:
-- (?i)strasse matches straße because ß folds to ss, and
-- caseFoldText exposes the same fold as a function.
module Main (main) where

import Text.Regex.Pike

main :: IO ()
main = do
  case compile "(?i)strasse" of
    Left e -> putStrLn ("compile error: " ++ show (errorMessage e))
    Right re ->
      putStrLn
        ("strasse/straße: " ++ show (map matchText (findAll re "Die Straße ist lang")))
  case compile "(?i)ß" of
    Left e -> putStrLn ("compile error: " ++ show (errorMessage e))
    Right re ->
      putStrLn ("ß/ss: " ++ show (map matchText (findAll re "SS ss ß")))
  putStrLn ("caseFoldText: " ++ show (caseFoldText "Straße"))
