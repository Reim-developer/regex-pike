-- Flags: inline flag groups (?i), (?m), (?s), (?x), scoped flags
-- (?i:...), and the Options record.
module Main (main) where

import Text.Regex.Pike

main :: IO ()
main = do
  case compile "(?i)hello" of
    Left e -> putStrLn ("compile error: " ++ show (errorMessage e))
    Right re -> putStrLn ("(?i)hello: " ++ show (isMatch re "say HELLO"))
  case compile "(?m)^b" of
    Left e -> putStrLn ("compile error: " ++ show (errorMessage e))
    Right re -> putStrLn ("(?m)^b: " ++ show (isMatch re "a\nb"))
  case compileWith defaultOptions {optCaseInsensitive = True} "abc" of
    Left e -> putStrLn ("compile error: " ++ show (errorMessage e))
    Right re -> putStrLn ("options i: " ++ show (isMatch re "ABC"))
