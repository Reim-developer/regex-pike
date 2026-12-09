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
import qualified Regressions.R017_AutomatonEntryFallthrough as R017
import qualified Regressions.R018_ComplementClassCompile as R018
import qualified Regressions.R019_CanonicalBoundaries as R019
import qualified Regressions.R020_DeterminizeCap as R020
import qualified Regressions.R021_PropertyValueResolution as R021
import qualified Regressions.R022_DfaEnvQuadratic as R022
import qualified Regressions.R023_SegmentationRules as R023
import qualified Regressions.R024_HangulComposition as R024
import qualified Regressions.R025_StreamBuildQuadratic as R025
import qualified Regressions.R026_DotHangulUnit as R026
import qualified Regressions.R027_RepeatCountCap as R027
import qualified Regressions.R028_RepeatCountSaturation as R028
import qualified Regressions.R029_PosixAscii as R029
import qualified Regressions.R030_NegatedFoldClass as R030
import qualified Regressions.R031_ClassSinglesPriority as R031
import qualified Regressions.R032_DotUnitOverconsume as R032
import qualified Regressions.R033_HangulUnitChain as R033
import qualified Regressions.R034_CanonicalMarkOrder as R034
import qualified Regressions.R035_PrefilterBoundarySkip as R035
import qualified Regressions.R036_XModeLazyMarker as R036
import qualified Regressions.R037_FoldedComplementCompileTime as R037
import qualified Regressions.R038_EmptyLiteralAlternation as R038
import qualified Regressions.R039_SegmentSuffixMarks as R039
import qualified Regressions.R040_DfaCacheSizeQuadratic as R040
import qualified Regressions.R041_CounterSemantics as R041
import qualified Regressions.R042_FragmentSuffixInterning as R042
import qualified Regressions.R043_LazyCounterMaxLoop as R043
import qualified Regressions.R044_LiteralScanQuadratic as R044
import qualified Regressions.R045_FirstSetDuplicates as R045
import qualified Regressions.R046_CounterIntervalStates as R046
import qualified Regressions.R047_DfaEmptyStartState as R047
import qualified Regressions.R048_CccLookupScan as R048
regressionTests :: TestTree
regressionTests =
  testGroup
    "regressions"
    [R001.tests, R002.tests, R003.tests, R004.tests, R005.tests, R006.tests, R007.tests, R008.tests, R009.tests, R010.tests, R011.tests, R012.tests, R013.tests, R014.tests, R015.tests, R016.tests, R017.tests, R018.tests, R019.tests, R020.tests, R021.tests, R022.tests, R023.tests, R024.tests, R025.tests, R026.tests, R027.tests, R028.tests, R029.tests, R030.tests, R031.tests, R032.tests, R033.tests, R034.tests, R035.tests, R036.tests, R037.tests, R038.tests, R039.tests, R040.tests, R041.tests, R042.tests, R043.tests, R044.tests, R045.tests, R046.tests, R047.tests, R048.tests]
