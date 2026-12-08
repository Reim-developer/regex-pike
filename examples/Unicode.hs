-- Unicode classes and Unicode matching modes: \p{...}
-- properties, Unicode \d and \w, spans in byte and
-- code-point offsets, UAX #21 caseless matching with full
-- case folding, canonical-equivalence-insensitive matching,
-- grapheme-cluster mode, and the caseFoldText and
-- graphemeClusters functions.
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
  -- Full case folding: ß folds to ss, so caseless matching
  -- equates them in both directions.
  case compile "(?i)strasse" of
    Left e -> putStrLn ("compile error: " ++ show (errorMessage e))
    Right re ->
      putStrLn ("strasse/straße: " ++ show (map matchText (findAll re "Die Straße ist lang")))
  putStrLn ("caseFoldText: " ++ show (caseFoldText "Straße"))
  -- Canonical equivalence: precomposed å matches a + ring,
  -- and the span covers the original code points.
  case compile "\229" of
    Left e -> putStrLn ("compile error: " ++ show (errorMessage e))
    Right re ->
      putStrLn
        ( "å on a+ring: "
            ++ show [(matchText m, matchCharSpan m) | m <- findAll re "a\778ngström"]
        )
  -- Grapheme-cluster mode: dot matches a whole cluster, so
  -- a flag sequence (two regional indicators) is one dot.
  case compileWith defaultOptions {optGraphemeClusters = True} "." of
    Left e -> putStrLn ("compile error: " ++ show (errorMessage e))
    Right re ->
      putStrLn ("grapheme dot: " ++ show (map matchText (findAll re "a🇻🇳b")))
  putStrLn ("graphemeClusters: " ++ show (graphemeClusters "a🇻🇳b"))
