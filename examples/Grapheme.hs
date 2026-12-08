-- Grapheme-cluster mode (UTS #18 section 2.2.1): match
-- boundaries fall on extended grapheme cluster
-- boundaries (UAX #29) and dot matches one whole
-- cluster, so a flag sequence (two regional indicators)
-- is one dot.
module Main (main) where

import Text.Regex.Pike

main :: IO ()
main = do
  case compileWith defaultOptions {optGraphemeClusters = True} "." of
    Left e -> putStrLn ("compile error: " ++ show (errorMessage e))
    Right re ->
      putStrLn ("grapheme dot: " ++ show (map matchText (findAll re "a🇻🇳b")))
  putStrLn ("graphemeClusters: " ++ show (graphemeClusters "a🇻🇳b"))
