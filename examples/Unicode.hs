-- Unicode classes and Unicode matching: \p{...}
-- properties, Unicode \d and \w, and spans in byte and
-- code-point offsets. Caseless, canonical, and grapheme
-- modes have their own examples.
module Main (main) where

import Text.Regex.Pike

main :: IO ()
main = do
  case compile "\\p{L}+" of
    Left e -> putStrLn ("compile error: " ++ show (errorMessage e))
    Right re ->
      mapM_
        ( \m ->
            putStrLn
              ( show (matchText m)
                  ++ " bytes="
                  ++ show (matchSpan m)
                  ++ " chars="
                  ++ show (matchCharSpan m)
              )
        )
        (findAll re "héllo wörld 123")
  case compile "\\d+" of
    Left e -> putStrLn ("compile error: " ++ show (errorMessage e))
    Right re ->
      putStrLn ("digits: " ++ show (map matchText (findAll re "a١٢٣b45")))
