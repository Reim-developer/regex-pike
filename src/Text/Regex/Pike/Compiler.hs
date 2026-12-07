-- | Compilation from AST to program.
--
-- Emission is continuation-style over labels: each node is compiled
-- with the label control flows to when the node finishes, and
-- returns its entry label. Instructions are prepended to the code
-- list, so a node's fall-through lands on the continuation emitted
-- before it. Labels are resolved to program counters in a final
-- pass. Counted repetitions are desugared to nested optionals,
-- which preserves greedy and lazy priority exactly.
module Text.Regex.Pike.Compiler
  ( compileAst
  , resolveClass
  ) where

import Control.Monad.Except (ExceptT, runExceptT, throwError)
import Control.Monad.State.Strict (State, get, modify', runState)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as VU
import Data.Word (Word32, Word64)

import Text.Regex.Pike.AST
import Text.Regex.Pike.Error
import Text.Regex.Pike.Program
import Text.Regex.Pike.Unicode

type Label = Int

data EInst
  = EChar !Word32
  | EAny !Bool !Bool
  | EClass !Int
  | ESplit !Label !Label
  | EJmp !Label
  | ESave !Int
  | EAssert !AssertKind
  | EMatch

data CState = CState
  { cCode :: ![(Maybe Label, EInst)]
  , cNextLabel :: !Label
  , cClasses :: ![Class]
  , cClassMap :: !(Map.Map Ranges Int)
  , cAliases :: !(Map.Map Label Label)
  , cClassCache :: !(Map.Map (ClassExpr, Bool, Bool) Ranges)
  }

type C a = ExceptT Error (State CState) a

-- | Compile an AST. Arguments: program-size cap, longest-match
-- mode, group count, group names, pattern byte length (for error
-- spans), and the AST.
compileAst ::
  Int -> Bool -> Int -> [Maybe T.Text] -> Int -> Ast -> Either Error Program
compileAst cap longest groups names patLen ast
  | estimated > cap =
      Left
        ProgramTooLarge
          { eCap = cap
          , eEstimated = estimated
          , eSpan = maybe (Span 0 patLen) id (largestRepeatSpan cap ast)
          }
  | otherwise =
      case runState (runExceptT build) initialState of
        (Left e, _) -> Left e
        (Right insts, st) ->
          Right
            Program
              { progInsts = insts
              , progClasses = V.fromList (reverse (cClasses st))
              , progSlots = 2 * (groups + 1)
              , progGroupNames = V.fromList (Nothing : names)
              , progAnchored = anchoredAst ast
              , progNullable = nullable ast
              , progPrefixes = maybe [] id (literalPrefixes ast)
              , progFirstBytes = firstBytes ast
              , progLongest = longest
              }
  where
    estimated = astSize cap ast
    initialState =
      CState
        { cCode = []
        , cNextLabel = 0
        , cClasses = []
        , cClassMap = Map.empty
        , cAliases = Map.empty
        , cClassCache = Map.empty
        }
    build = do
      matchLabel <- emitLabeled EMatch
      _ <- compileNode (ACapture 0 Nothing ast) matchLabel
      st <- get
      pure (resolve st)

resolve :: CState -> VU.Vector Word64
resolve st =
  let -- The code list is built by prepending, continuation first,
      -- so its head is the program entry.
      code = cCode st
      labelPc =
        Map.fromList
          [ (l, pc)
          | (pc, (Just l, _)) <- zip [0 ..] code
          ]
   in VU.fromList (map (encodeInst . convert labelPc . snd) code)
  where
    convert m einst = case einst of
      EChar c -> IChar c
      EAny d crlf -> IAny d crlf
      EClass i -> IClass i
      ESplit x y -> ISplit (pcOf m x) (pcOf m y)
      EJmp x -> IJmp (pcOf m x)
      ESave s -> ISave s
      EAssert k -> IAssert k
      EMatch -> IMatch
    pcOf m l = Map.findWithDefault 0 (follow l) m
      where
        follow x = case Map.lookup x (cAliases st) of
          Just y -> follow y
          Nothing -> x

freshLabel :: C Label
freshLabel = do
  st <- get
  let l = cNextLabel st
  modify' (\s -> s {cNextLabel = l + 1})
  pure l

emitLabeled :: EInst -> C Label
emitLabeled einst = do
  l <- freshLabel
  emitAt l einst
  pure l

emitAt :: Label -> EInst -> C ()
emitAt l einst = modify' (\s -> s {cCode = (Just l, einst) : cCode s})

-- | Record that label @a@ denotes the same program counter as
-- label @b@. Used when an instruction must be emitted before
-- the entry label it references is known.
aliasLabel :: Label -> Label -> C ()
aliasLabel a b = modify' (\s -> s {cAliases = Map.insert a b (cAliases s)})

classIndex :: Ranges -> C Int
classIndex rs = do
  st <- get
  case Map.lookup rs (cClassMap st) of
    Just i -> pure i
    Nothing -> do
      let i = length (cClasses st)
      modify'
        ( \s ->
            s
              { cClasses = makeClass rs : cClasses s
              , cClassMap = Map.insert rs i (cClassMap s)
              }
        )
      pure i

splitOrder :: Greed -> Label -> Label -> (Label, Label)
splitOrder Greedy body next = (body, next)
splitOrder Lazy body next = (next, body)

compileNode :: Ast -> Label -> C Label
compileNode AEmpty next = pure next
compileNode (ALit c ci uni) _
  | not ci = emitLabeled (EChar c)
  | otherwise =
      case orbit of
        [_] -> emitLabeled (EChar c)
        _ -> do
          i <- classIndex [(x, x) | x <- orbit]
          emitLabeled (EClass i)
  where
    orbit = if uni then foldOrbit c else asciiOrbit c
compileNode (AAny dotAll crlf) _ = emitLabeled (EAny dotAll crlf)
compileNode (AClass expr ci uni) _ = do
  rs <- resolveClass expr ci uni
  case rs of
    [(lo, hi)] | lo == hi -> emitLabeled (EChar lo)
    _ -> do
      i <- classIndex rs
      emitLabeled (EClass i)
compileNode (AAssert kind) _ = emitLabeled (EAssert kind)
compileNode (ACapture idx _ e) _next = do
  endSave <- emitLabeled (ESave (2 * idx + 1))
  _ <- compileNode e endSave
  emitLabeled (ESave (2 * idx))
compileNode (AConcat es) next =
  foldr (\e acc -> acc >>= compileNode e) (pure next) es
compileNode (AAlt []) next = pure next
compileNode (AAlt [e]) next = compileNode e next
compileNode (AAlt es) next = do
  entries <- mapM compileBranch es
  emitSplits entries
  where
    compileBranch e = do
      jmpLabel <- emitLabeled (EJmp next)
      compileNode e jmpLabel
    emitSplits [] = pure next
    emitSplits [entry] = pure entry
    emitSplits (entry : rest) = do
      restEntry <- emitSplits rest
      let (x, y) = (entry, restEntry)
      emitLabeled (ESplit x y)
compileNode (ARepeat e 0 Nothing greed _) next = do
  -- A star has two splits: an entry split and a loop split.
  -- The body falls through to the loop split. With a single
  -- split, a body that matches empty would loop back to an
  -- already-visited split and die, giving the exit branch
  -- lower priority than the body and discarding the empty
  -- iteration's captures. The loop split lets the exit
  -- branch of a completed empty iteration keep its priority
  -- and captures.
  --
  -- The entry split branches to the body directly only
  -- when the body can match empty. When the body always
  -- consumes input, the entry split branches to the loop
  -- split instead: re-entering the body through the entry
  -- split then finds the loop split already visited and
  -- dies, instead of committing a body thread ahead of
  -- the loop split's own body branch and stealing its
  -- captures.
  --
  -- Emission prepends, so the loop split must be emitted
  -- before the body for the body's fall-through to land on
  -- it. Its body target is a placeholder label aliased to
  -- the body's entry once the body is compiled.
  loopLabel <- freshLabel
  bodyLabel <- freshLabel
  let (x, y) = splitOrder greed bodyLabel next
  emitAt loopLabel (ESplit x y)
  bodyEntry <- compileNode e loopLabel
  aliasLabel bodyLabel bodyEntry
  let entryTarget = if nullable e then bodyLabel else loopLabel
      (ex, ey) = splitOrder greed entryTarget next
  emitLabeled (ESplit ex ey)
compileNode (ARepeat e 0 (Just 1) greed _) next = do
  bodyEntry <- compileNode e next
  let (x, y) = splitOrder greed bodyEntry next
  emitLabeled (ESplit x y)
compileNode (ARepeat e 1 Nothing greed _) next = do
  -- A plus is a single loop split: the body falls through to
  -- it and it branches back to the body or onward. Compiling
  -- @e{1,}@ as @e@ followed by a star would add an entry
  -- split whose body branch reaches the loop split through a
  -- completed empty iteration, letting that iteration's
  -- captures override the previous iteration's. With one
  -- split, the returning empty iteration finds the split
  -- already visited and dies, preserving the captures of
  -- the last consuming iteration.
  loopLabel <- freshLabel
  bodyLabel <- freshLabel
  let (x, y) = splitOrder greed bodyLabel next
  emitAt loopLabel (ESplit x y)
  bodyEntry <- compileNode e loopLabel
  aliasLabel bodyLabel bodyEntry
  pure bodyEntry
compileNode (ARepeat e n Nothing greed sp) next
  | n >= 2 =
      compileNode
        ( AConcat
            (replicate (n - 1) e ++ [ARepeat e 1 Nothing greed sp])
        )
        next
compileNode (ARepeat e n mx greed _) next =
  compileNode (desugarRepeat e n mx greed) next

asciiOrbit :: Word32 -> [Word32]
asciiOrbit c
  | c >= 65 && c <= 90 = [c, c + 32]
  | c >= 97 && c <= 122 = [c, c - 32]
  | otherwise = [c]

-- | Desugar a counted repetition. @e{n,m}@ becomes @n@ copies of
-- @e@ followed by @m-n@ nested optionals; @e{n,}@ becomes @n@
-- copies followed by a star.
desugarRepeat :: Ast -> Int -> Maybe Int -> Greed -> Ast
desugarRepeat e n mx greed =
  case mx of
    Nothing -> concatAst (replicate n e ++ [starOf e])
    Just m -> concatAst (replicate n e ++ [nestedOptional (m - n)])
  where
    starOf x = ARepeat x 0 Nothing greed (Span 0 0)
    questOf x = ARepeat x 0 (Just 1) greed (Span 0 0)
    nestedOptional 0 = AEmpty
    nestedOptional k = questOf (concatAst [e, nestedOptional (k - 1)])
    concatAst [] = AEmpty
    concatAst [x] = x
    concatAst xs = AConcat xs

-- | Resolve a class expression to ranges. Case folding closes
-- leaf range sets before set operations and negation apply.
-- Results are cached: counted-repetition desugaring compiles
-- the same class expression many times.
resolveClass :: ClassExpr -> Bool -> Bool -> C Ranges
resolveClass expr ci uni = do
  st <- get
  case Map.lookup (expr, ci, uni) (cClassCache st) of
    Just rs -> pure rs
    Nothing -> do
      rs <- resolveClassUncached expr ci uni
      modify'
        (\s -> s {cClassCache = Map.insert (expr, ci, uni) rs (cClassCache s)})
      pure rs

resolveClassUncached :: ClassExpr -> Bool -> Bool -> C Ranges
resolveClassUncached expr ci uni = go expr
  where
    go :: ClassExpr -> C Ranges
    fold rs
      | ci && uni = foldClose rs
      | ci = foldCloseAscii rs
      | otherwise = rs
    go (CERanges rs) = pure (fold rs)
    go (CEProperty name) =
      case lookupProperty name of
        Just rs -> pure (fold rs)
        Nothing ->
          throwError (ParseError (Span 0 0) (BadProperty name))
    go (CEPosix name neg) =
      case posixClass name of
        Just rs ->
          pure (if neg then complementRanges (fold rs) else fold rs)
        Nothing ->
          throwError
            ( ParseError
                (Span 0 0)
                (BadProperty ("unrecognized POSIX character class: " <> name))
            )
    go (CEUnion es) = mergeRanges . concat <$> mapM go es
    go (CEInter a b) = intersectRanges <$> go a <*> go b
    go (CEDiff a b) = diffRanges <$> go a <*> go b
    go (CESymDiff a b) = symDiffRanges <$> go a <*> go b
    go (CENeg e) = complementRanges <$> go e
