module Regressions (regressionTests) where
import Test.Tasty (TestTree, testGroup)
import qualified Regressions.R001_ReversedProgramOrder as R001
import qualified Regressions.R002_StarLoopBack as R002
import qualified Regressions.R003_PrefilterQuadratic as R003
import qualified Regressions.R004_FindAllEmptyAfterMatch as R004
import qualified Regressions.R005_WordBoundaryBraceQuantifier as R005
import qualified Regressions.R006_EmptyIterationCaptures as R006
import qualified Regressions.R007_LoopSplitPlacement as R007
import qualified Regressions.R008_MatchTextReencode as R008
import qualified Regressions.R009_FirstBytesStarBody as R009
import qualified Regressions.R010_ClassResolutionCache as R010
import qualified Regressions.R011_CaptureBankMixing as R011
import qualified Regressions.R012_PlusEmptyIteration as R012
import qualified Regressions.R013_ZeroRepeatGroups as R013
import qualified Regressions.R014_StarEntrySplit as R014
import qualified Regressions.R015_TemplateEmptyRef as R015
import qualified Regressions.R016_AsciiFoldClose as R016
regressionTests :: TestTree
regressionTests =
  testGroup
    "regressions"
    [R001.tests, R002.tests, R003.tests, R004.tests, R005.tests, R006.tests, R007.tests, R008.tests, R009.tests, R010.tests, R011.tests, R012.tests, R013.tests, R014.tests, R015.tests, R016.tests]
