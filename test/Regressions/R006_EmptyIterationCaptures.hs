-- Regression 006: empty star iterations lost captures and
-- priority.
--
-- Bug: a star compiled to a single split with a jump back.
-- When the body matched empty, the loop-back thread reached
-- the already-visited split and died, so the exit branch
-- kept pre-iteration captures and lower priority than the
-- body. Group participation for an empty iteration was
-- lost, and a lazy body inside a greedy star outranked the
-- continuation.
--
-- Failing behavior: "()*" reported group 1 as not
-- participating; "(a*)*" on "aa" and "(?i:[^ab]??){2,}\\s"
-- on " \\n..." diverged from the reference engine.
--
-- Fix: a star compiles to an entry split plus a loop split
-- at the body's fall-through, so a completed empty
-- iteration takes the exit branch with its captures and
-- priority.
module Regressions.R006_EmptyIterationCaptures (tests) where

import qualified Data.Text as T
import qualified Data.Vector as V
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase)

import Text.Regex.Pike

groupSpans :: Match -> [Maybe (Int, Int)]
groupSpans m =
  [ fmap (\s -> (spanStart s, spanEnd s)) g
  | g <- V.toList (matchGroups m)
  ]

expectGroups :: T.Text -> T.Text -> [Maybe (Int, Int)] -> IO ()
expectGroups pat txt expected =
  case compile pat of
    Left e -> error (show e)
    Right re -> case find re txt of
      Nothing -> error "expected a match"
      Just m -> assertEqual "" expected (groupSpans m)

tests :: TestTree
tests =
  testGroup
    "006 empty iteration captures"
    [ testCase "()* group participates" $
        expectGroups "()*" "a" [Just (0, 0), Just (0, 0)]
    , testCase "(a*)* keeps last consuming iteration" $
        expectGroups "(a*)*" "aa" [Just (0, 2), Just (0, 2)]
    , testCase "(a*)+ on b group participates" $
        expectGroups "(a*)+" "b" [Just (0, 0), Just (0, 0)]
    , testCase "lazy quest in greedy star yields to continuation" $ do
        case compile "(?i:[^ab]??){2,}\\s" of
          Left e -> error (show e)
          Right re ->
            assertEqual
              ""
              (Just (0, 1))
              (fmap (\m -> (spanStart (matchSpan m), spanEnd (matchSpan m))) (find re " \naca"))
    ]
