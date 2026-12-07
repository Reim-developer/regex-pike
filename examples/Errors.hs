-- Error handling: compilation failures are values with spans,
-- kinds, and hints; renderError underlines the offending span.
module Main (main) where

import qualified Data.Text.IO as TIO
import Text.Regex.Pike

main :: IO ()
main = do
  case compile "(a+)\\1" of
    Left e -> TIO.putStrLn (renderError "(a+)\\1" e)
    Right _ -> putStrLn "compiled"
  case compile "a[" of
    Left e -> TIO.putStrLn (renderError "a[" e)
    Right _ -> putStrLn "compiled"
