module Regressions (regressionTests) where
import Test.Tasty (TestTree, testGroup)
import qualified Regressions.R001_ReversedProgramOrder as R001
regressionTests :: TestTree
regressionTests =
  testGroup
    "regressions"
    [R001.tests]
