-- | Internal interfaces for testing and benchmarking.
--
-- /Warning:/ this module is internal. It is not part of the
-- stable API surface, carries no stability guarantee, and its
-- contents may change or be removed in any release, including
-- patch releases. It exposes the compiled program and the VM
-- step counter so that the linear-time bound can be
-- asserted directly in tests.
module Text.Regex.Pike.Internal
  ( Program (..)
  , Inst (..)
  , AssertKind (..)
  , Class
  , decodeInst
  , VMResult (..)
  , SearchMode (..)
  , runVM
  , runVMCounted
  , compileProgram
  , programSize
  ) where

import qualified Data.ByteString as BS
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE

import Text.Regex.Pike (Options (..))
import Text.Regex.Pike.AST (AssertKind (..), Flags (..), defaultFlags)
import Text.Regex.Pike.Compiler (compileAst)
import Text.Regex.Pike.Error (Error)
import Text.Regex.Pike.Parser (parsePattern)
import Text.Regex.Pike.Program
  ( Class
  , Inst (..)
  , Program (..)
  , decodeInst
  , programSize
  )
import Text.Regex.Pike.VM (SearchMode (..), VMResult (..), runVM, runVMCounted)

-- | Compile a pattern directly to a program.
compileProgram :: Options -> T.Text -> Either Error Program
compileProgram opts pat = do
  let bytes = TE.encodeUtf8 pat
  (ast, groups, names) <- parsePattern (flagsOf opts) bytes
  compileAst
    (optMaxProgramSize opts)
    (optLongestMatch opts)
    groups
    names
    (BS.length bytes)
    ast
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
