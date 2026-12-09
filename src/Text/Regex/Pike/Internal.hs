-- | Internal interfaces for testing and benchmarking.
--
-- /Warning:/ this module is internal. It is not part of the
-- stable API surface, carries no stability guarantee, and its
-- contents may change or be removed in any release, including
-- patch releases. It exposes the compiled program, the input
-- stream, and the VM step counter so that the linear-time
-- bound can be asserted directly in tests.
module Text.Regex.Pike.Internal
  ( Program (..)
  , Inst (..)
  , AssertKind (..)
  , Class
  , decodeInst
  , VMResult (..)
  , SearchMode (..)
  , FirstSet
  , mkFirstSet
  , firstSetMember
  , isCandidateAt
  , findCandidate
  , findCandidateCounted
  , LiteralInfo (..)
  , Needs (..)
  , Stream (..)
  , DFAEnv
  , mkDFAEnv
  , searchWithDFA
  , dfaWork
  , dfaSteps
  , dfaCacheWork
  , dfaFwdStateCount
  , dfaRevStateCount
  , dfaFwdTransitionCount
  , dfaRevTransitionCount
  , dfaPointCount
  , runVM
  , runVMCounted
  , VMWorkspace
  , newVMWorkspace
  , runVMWith
  , runVMCountedWith
  , compileProgram
  , compileProgramWithDFA
  , streamFor
  , programSize
  , programConfigCount
  , CounterInfo (..)
  , CounterKind (..)
  , Dispatch (..)
  , nextOrigBoundary
  , streamPosOfChar
  , isCanonicalBoundary
  , isOrigBoundary
  , Ast (..)
  , ClassExpr (..)
  , Greed (..)
  , Flags (..)
  , defaultFlags
  , parsePattern
  , rangesToList
  , Pipeline (..)
  , cccOf
  , cccValueRanges
  , decomposeCp
  , pipelineCp
  , normalizeNFD
  , normalizeNFC
  , normalizeNFKD
  , normalizeNFKC
  , foldChar
  , fullFold
  , lookupName
  , graphemeBoundaries
  , wordBoundaries
  , sentenceBoundaries
  , buildSegmentAutomaton
  , Automaton (..)
  , AutoStateInfo (..)
  , seqSegments
  , FoldMode (..)
  , pipelineNonidentity
  , Ranges
  , mkRanges
  , emptyRanges
  , rangesPairs
  , unionRanges
  , intersectRanges
  , complementRanges
  , memberRanges
  , decodeWords
  , decodePairs
  , decodeTriples
  , decodeWordLists
  , segmentsOf
  , Segment (..)
  ) where

import qualified Data.ByteString as BS
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE

import Text.Regex.Pike (Options (..))
import Text.Regex.Pike.AST
  ( AssertKind (..)
  , Ast (..)
  , ClassExpr (..)
  , Flags (..)
  , Greed (..)
  , defaultFlags
  )
import Text.Regex.Pike.AST (FoldMode (..))
import Text.Regex.Pike.Compiler.Fragment
  ( AutoStateInfo (..)
  , Automaton (..)
  , buildSegmentAutomaton
  )
import Text.Regex.Pike.Transform (seqSegments)
import Text.Regex.Pike.Unicode.Folding (foldChar, fullFold)
import Text.Regex.Pike.Unicode.Names (lookupName)
import Text.Regex.Pike.Unicode.Normalization
  ( Pipeline (..)
  , cccOf
  , decomposeCp
  , normalizeNFC
  , normalizeNFD
  , normalizeNFKC
  , normalizeNFKD
  , pipelineCp
  , pipelineNonidentity
  )
import Text.Regex.Pike.Unicode.Segmentation
  ( graphemeBoundaries
  , sentenceBoundaries
  , wordBoundaries
  )
import Text.Regex.Pike.Unicode.Normalization (Segment (..), segmentsOf)
import Text.Regex.Pike.Unicode.Properties (cccValueRanges)
import Text.Regex.Pike.Unicode.Ranges
  ( Ranges
  , complementRanges
  , emptyRanges
  , intersectRanges
  , memberRanges
  , mkRanges
  , rangesPairs
  , rangesToList
  , unionRanges
  )
import Text.Regex.Pike.Unicode.Tables.Decode
  ( decodePairs
  , decodeTriples
  , decodeWordLists
  , decodeWords
  )
import Text.Regex.Pike.Compiler (CompileParams (..), compileAst)
import Text.Regex.Pike.DFA
  ( DFAEnv
  , dfaCacheWork
  , dfaFwdStateCount
  , dfaFwdTransitionCount
  , dfaPointCount
  , dfaRevStateCount
  , dfaRevTransitionCount
  , dfaSteps
  , dfaWork
  , mkDFAEnv
  , searchWithDFA
  )
import Text.Regex.Pike.Error (Error)
import Text.Regex.Pike.Parser (parsePattern)
import Text.Regex.Pike.Prefilter (FirstSet, LiteralInfo (..), findCandidate, findCandidateCounted, firstSetMember, isCandidateAt, mkFirstSet)
import Text.Regex.Pike.Program
  ( Class
  , CounterInfo (..)
  , CounterKind (..)
  , Dispatch (..)
  , Inst (..)
  , Program (..)
  , decodeInst
  , programConfigCount
  , programSize
  )
import Text.Regex.Pike.Stream
  ( Needs (..)
  , Stream (..)
  , buildStream
  , isCanonicalBoundary
  , isOrigBoundary
  , nextOrigBoundary
  , streamPosOfChar
  )
import Text.Regex.Pike.Transform (transformPattern)
import Text.Regex.Pike.VM
  ( SearchMode (..)
  , VMResult (..)
  , VMWorkspace
  , newVMWorkspace
  , runVM
  , runVMCounted
  , runVMCountedWith
  , runVMWith
  )

-- | Compile a pattern directly to a program.
compileProgram :: Options -> T.Text -> Either Error Program
compileProgram = compileProgramWithDFA True

-- | Compile a pattern directly to a program, choosing
-- whether the program carries DFA acceleration data. The
-- DFA-off form exists so tests can assert that DFA search
-- and plain VM search agree.
compileProgramWithDFA :: Bool -> Options -> T.Text -> Either Error Program
compileProgramWithDFA dfa opts pat = do
  let bytes = TE.encodeUtf8 pat
  (ast, groups, names) <- parsePattern (flagsOf opts) bytes
  let (ast', canonical) =
        transformPattern
          (optFullCaseFolding opts)
          (optCanonicalEquivalence opts)
          (optGraphemeClusters opts)
          ast
  compileAst
    CompileParams
      { cpCap = optMaxProgramSize opts
      , cpLongest = optLongestMatch opts
      , cpGroups = groups
      , cpNames = names
      , cpPatLen = BS.length bytes
      , cpCanonical = canonical
      , cpGraphemeMode = optGraphemeClusters opts
      , cpDFA = dfa
      , cpFullFold = optFullCaseFolding opts
      , cpDepth = 0
      }
    ast'
  where
    flagsOf o =
      defaultFlags
        { fCaseInsensitive = optCaseInsensitive o
        , fMultiLine = optMultiLine o
        , fDotAll = optDotAll o
        , fIgnoreWhitespace = optIgnoreWhitespace o
        , fSwapGreed = optSwapGreed o
        , fUnicode = optUnicode o
        , fCRLF = optCRLF o
        }

-- | Build the input stream a program expects.
streamFor :: Program -> BS.ByteString -> Stream
streamFor prog bytes =
  buildStream
    (progCanonical prog)
    Needs
      { needGrapheme = progNeedsGrapheme prog
      , needWord = progNeedsWord prog
      , needSentence = progNeedsSentence prog
      }
    bytes
