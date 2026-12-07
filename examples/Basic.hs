-- Basic matching: compile a pattern and find the leftmost-first
-- match in a text.
module Main (main) where

import Text.Regex.Pike

main :: IO ()
main = do
  case compile "a|ab" of
    Left e -> putStrLn ("compile error: " ++ show (errorMessage e))
    Right re ->
      case find re "ab" of
        Just m -> putStrLn ("matched: " ++ show (matchText m))
        Nothing -> putStrLn "no match"
