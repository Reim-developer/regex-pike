-- Canonical-equivalence-insensitive matching: the
-- precomposed pattern å (U+00E5) matches a + combining
-- ring (U+0061 U+030A) in the text, and the reported
-- span covers the original code points.
module Main (main) where

import Text.Regex.Pike

main :: IO ()
main = do
  case compile "\229" of
    Left e -> putStrLn ("compile error: " ++ show (errorMessage e))
    Right re ->
      putStrLn
        ( "å on a+ring: "
            ++ show [(matchText m, matchCharSpan m) | m <- findAll re "a\778ngström"]
        )
  case compile "a\778" of
    Left e -> putStrLn ("compile error: " ++ show (errorMessage e))
    Right re ->
      putStrLn
        ( "a+ring on å: "
            ++ show [(matchText m, matchCharSpan m) | m <- findAll re "\229ngström"]
        )
