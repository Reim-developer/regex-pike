module Regressions (regressionTests) where
import Test.Tasty (TestTree, testGroup)
import qualified Regressions.R001_ReversedProgramOrder as R001
import qualified Regressions.R002_StarLoopBack as R002
import qualified Regressions.R003_PrefilterQuadratic as R003
import qualified Regressions.R004_FindAllEmptyAfterMatch as R004
import qualified Regressions.R005_WordBoundaryBraceQuantifier as R005
regressionTests :: TestTree
regressionTests =
  testGroup
    "regressions"
    [R001.tests, R002.tests, R003.tests, R004.tests, R005.tests]
