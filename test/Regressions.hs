module Regressions (regressionTests) where
import Test.Tasty (TestTree, testGroup)
import qualified Regressions.R001_ReversedProgramOrder as R001
import qualified Regressions.R002_StarLoopBack as R002
regressionTests :: TestTree
regressionTests =
  testGroup
    "regressions"
    [R001.tests, R002.tests]
