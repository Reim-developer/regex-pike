-- Capture groups: numbered and named groups, with byte and
-- code-point spans.
module Main (main) where

import Text.Regex.Pike

main :: IO ()
main =
  case compile "(?<user>\\w+)@(?<host>[\\w.]+)" of
    Left e -> putStrLn ("compile error: " ++ show (errorMessage e))
    Right re ->
      case find re "mail user@example.com today" of
        Just m -> do
          putStrLn ("whole: " ++ show (matchText m))
          putStrLn ("user: " ++ show (namedGroupText m "user"))
          putStrLn ("host: " ++ show (namedGroupText m "host"))
          putStrLn ("host char span: " ++ show (groupCharSpan m 2))
        Nothing -> putStrLn "no match"
