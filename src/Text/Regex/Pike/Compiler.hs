-- | Compilation from AST to program.
--
-- Compilation runs in three phases. First, property value
-- regexes (@\\p{gc=/.../}@) are compiled so class
-- resolution can match them against value strings. Second,
-- every distinct class expression is resolved to ranges and
-- split into singles and fragment automata
-- ("Text.Regex.Pike.Compiler.Class"), which also yields the
-- size bounds used to reject oversized programs before any
-- instruction is emitted. Third, emission runs
-- continuation-style over labels: each node is compiled with
-- the label control flows to when the node finishes, and
-- returns its entry label. Instructions are prepended to
-- the code list, so a node's fall-through lands on the
-- continuation emitted before it. Labels are resolved to
-- program counters in a final pass.
--
-- Counted repetitions are desugared to nested optionals,
-- which preserves greedy and lazy priority exactly. A final
-- check compares the emitted size against the cap, so the
-- bound is enforced even if an estimate is ever optimistic.
module Text.Regex.Pike.Compiler
  ( CompileParams (..)
  , compileAst
  ) where

import Control.Monad.Except (ExceptT, runExceptT)
import Control.Monad.State.Strict (State, get, modify', runState)
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as VU
import Data.Word (Word32, Word64)

import Text.Regex.Pike.AST
import Text.Regex.Pike.Compiler.Class
  ( ClassInfo (..)
  , buildClassInfo
  , resolveClassExpr
  )
import Text.Regex.Pike.Compiler.Fragment
  ( AutoStateInfo (..)
  , Automaton (..)
  , Transition (..)
  , automatonBound
  , automatonFirstCps
  , automatonMaxLen
  , buildFragmentAutomaton
  )
import Text.Regex.Pike.Error
import Text.Regex.Pike.Parser (parsePattern)
import Text.Regex.Pike.Prefilter (LiteralInfo (..))
import Text.Regex.Pike.Program
import Text.Regex.Pike.Stream (buildStream, noNeeds, stLen)
import Text.Regex.Pike.Transform (runToFragWith, transformPattern)
import Text.Regex.Pike.Unicode.Folding (foldClose)
import Text.Regex.Pike.Unicode.Properties (propertyRegexValues)
import Text.Regex.Pike.Unicode.Ranges
  ( Ranges
  , complementRanges
  , mkRanges
  , nullRanges
  , rangesPairs
  )
import Text.Regex.Pike.VM (SearchMode (..), VMResult (..), runVM)

-- | Compilation parameters.
data CompileParams = CompileParams
  { -- | Maximum program size in instructions.
    cpCap :: !Int
  , -- | Longest-match mode.
    cpLongest :: !Bool
  , -- | Number of capture groups.
    cpGroups :: !Int
  , -- | Group names in group order (excluding group 0).
    cpNames :: ![Maybe T.Text]
  , -- | Pattern byte length, for error spans.
    cpPatLen :: !Int
  , -- | Whether the input stream is canonically decomposed.
    cpCanonical :: !Bool
  , -- | Grapheme-cluster mode.
    cpGraphemeMode :: !Bool
  , -- | Whether the DFA search layer may be used.
    cpDFA :: !Bool
  , -- | Full case folding enabled.
    cpFullFold :: !Bool
  , -- | Property-regex nesting depth (recursion guard).
    cpDepth :: !Int
  }
  deriving (Show)

type Label = Int

data EInst
  = EChar !Word32
  | EAny !Bool !Bool
  | EClass !Int
  | EDispatch !Int
  | ESplit !Label !Label
  | EJmp !Label
  | ESave !Int
  | EAssert !AssertKind
  | EMatch
  | ECount !Int

data CState = CState
  { cCode :: ![(Maybe Label, EInst)]
  , cNextLabel :: !Label
  , cClasses :: ![Class]
  , cClassMap :: !(Map.Map Ranges Int)
  , cDispatches :: ![Dispatch]
  , cNextDispatch :: !Int
  , cAliases :: !(Map.Map Label Label)
  , cParams :: !CompileParams
  , cClassInfos :: !(Map.Map (ClassExpr, Bool, Bool) ClassInfo)
  , cFragAutos :: !(Map.Map FragData Automaton)
  , cCounters :: ![CounterInfo]
  , cCountersEnabled :: !Bool
  }

type C a = ExceptT Error (State CState) a

-- | Compile a transformed AST to a program.
compileAst :: CompileParams -> Ast -> Either Error Program
compileAst params ast = do
  propMap <- compilePropertyRegexes params ast
  let matcher rtxt vtxt = case Map.lookup rtxt propMap of
        Just prog -> anchoredFullMatch prog vtxt
        Nothing -> False
  classInfos <- resolveClasses params matcher ast
  let fragAutos =
        Map.fromList
          [ (fd, buildFragmentAutomaton (cpCanonical params) fd)
          | fd <- collectFrags params ast
          ]
      fragAutoOf fd =
        Map.findWithDefault
          (buildFragmentAutomaton (cpCanonical params) fd)
          fd
          fragAutos
      classSize expr ci uni =
        maybe 1000000000 ciBound (Map.lookup (expr, ci, uni) classInfos)
      fragB fd = automatonBound (fragAutoOf fd)
      counterOk = counterEligible params classInfos
      countersEnabled = counterSlotTotal counterOk ast <= 2000000
      sizeOk = if countersEnabled then counterOk else const False
      estimated = astSize classSize fragB sizeOk (cpCap params) ast
      tooLarge est =
        ProgramTooLarge
          { eCap = cpCap params
          , eEstimated = est
          , eSpan =
              maybe
                (Span 0 (cpPatLen params))
                id
                (largestRepeatSpan classSize fragB sizeOk (cpCap params) ast)
          }
  if estimated > cpCap params
    then Left (tooLarge estimated)
    else do
      let initialState =
            CState
              { cCode = []
              , cNextLabel = 0
              , cClasses = []
              , cClassMap = Map.empty
              , cDispatches = []
              , cNextDispatch = 0
              , cAliases = Map.empty
              , cParams = params
              , cClassInfos = classInfos
              , cFragAutos = fragAutos
              , cCounters = []
              , cCountersEnabled = countersEnabled
              }
          build = do
            matchLabel <- emitLabeled EMatch
            _ <- compileNode (ACapture 0 Nothing ast) matchLabel
            st <- get
            pure (resolve st)
      case runState (runExceptT build) initialState of
        (Left e, _) -> Left e
        (Right (insts, dispatches, counterData), st)
          | VU.length insts > cpCap params ->
              Left (tooLarge (VU.length insts))
          | otherwise ->
              Right
                Program
                  { progInsts = insts
                  , progClasses = V.fromList (reverse (cClasses st))
                  , progDispatches = dispatches
                  , progSlots = 2 * (cpGroups params + 1)
                  , progGroupNames = V.fromList (Nothing : cpNames params)
                  , progAnchored = anchoredAst ast
                  , progNullable = nullable ast
                  , progPrefixes = streamPrefixes (cpCanonical params) ast
                  , progFirstCps =
                      firstCps (atomFirst params classInfos fragAutos) ast
                  , progLiteral =
                      fmap
                        (\(lits, mn, mx) -> LiteralInfo lits mn mx)
                        ( requiredLiteral
                            (cpCanonical params)
                            (classMaxOf classInfos)
                            (fragMaxOf params fragAutos)
                            (classLitOf classInfos)
                            ast
                        )
                  , progLongest = cpLongest params
                  , progCanonical = cpCanonical params
                  , progNeedsGrapheme = needsGrapheme params ast
                  , progNeedsWord = needsKind isWordUax ast
                  , progNeedsSentence = needsKind isSentence ast
                  , progGraphemeMode = cpGraphemeMode params
                  , progDFA = cpDFA params
                  , progMatchPc = matchPcOf insts
                  , progCounters = cdCounters counterData
                  , progCounterOffsets = cdOffsets counterData
                  , progConfigPc = cdConfigPc counterData
                  , progConfigCount = cdConfigCount counterData
                  , progCounterBaseByPc = cdBaseByPc counterData
                  , progCounterMinByPc = cdMinByPc counterData
                  , progCounterMaxByPc = cdMaxByPc counterData
                  , progCounterGreedyByPc = cdGreedyByPc counterData
                  , progCounterKindByPc = cdKindByPc counterData
                  , progCounterValByPc = cdValByPc counterData
                  }

matchPcOf :: VU.Vector Word64 -> Int
matchPcOf insts =
  maybe 0 id (VU.findIndex (\w -> decodeInst w == IMatch) insts)

-- ---------------------------------------------------------- property regexes

compilePropertyRegexes ::
  CompileParams -> Ast -> Either Error (Map.Map T.Text Program)
compilePropertyRegexes params ast = do
  entries <- traverse compileSpec (collectPropertySpecs ast)
  pure (Map.fromList (concat entries))
  where
    compileSpec (spec, sp) =
      traverse
        (\rtxt -> (,) rtxt <$> compileValueRegex params sp spec rtxt)
        (propertyRegexValues spec)

compileValueRegex ::
  CompileParams -> Span -> T.Text -> T.Text -> Either Error Program
compileValueRegex params sp spec rtxt
  | cpDepth params >= 4 = Left (ParseError sp (BadProperty spec))
  | otherwise = do
      let bytes = TE.encodeUtf8 rtxt
      (ast2, groups2, names2) <-
        case parsePattern defaultFlags bytes of
          Left _ -> Left (ParseError sp (BadProperty spec))
          Right parsed -> Right parsed
      let (ast2', _) = transformPattern False False False ast2
      case compileAst
        params
          { cpLongest = True
          , cpGroups = groups2
          , cpNames = names2
          , cpPatLen = BS.length bytes
          , cpCanonical = False
          , cpGraphemeMode = False
          , cpDFA = False
          , cpFullFold = False
          , cpDepth = cpDepth params + 1
          }
        ast2' of
        Left _ -> Left (ParseError sp (BadProperty spec))
        Right prog -> Right prog

anchoredFullMatch :: Program -> T.Text -> Bool
anchoredFullMatch prog vtxt =
  let stream = buildStream False noNeeds (TE.encodeUtf8 vtxt)
   in case runVM prog stream 0 (stLen stream) Anchored True of
        Just res -> vmrStreamCaps res == [0, stLen stream]
        Nothing -> False

collectPropertySpecs :: Ast -> [(T.Text, Span)]
collectPropertySpecs = go
  where
    go (AClass expr _ _) = goExpr expr
    go (AConcat es) = concatMap go es
    go (AAlt es) = concatMap go es
    go (ARepeat e _ _ _ _) = go e
    go (ACapture _ _ e) = go e
    go (AGroup e) = go e
    go _ = []
    goExpr (CEProperty spec sp) = [(spec, sp)]
    goExpr (CEUnion es) = concatMap goExpr es
    goExpr (CEInter a b) = goExpr a ++ goExpr b
    goExpr (CEDiff a b) = goExpr a ++ goExpr b
    goExpr (CESymDiff a b) = goExpr a ++ goExpr b
    goExpr (CENeg e) = goExpr e
    goExpr _ = []

-- ---------------------------------------------------------- class resolution

resolveClasses ::
  CompileParams ->
  (T.Text -> T.Text -> Bool) ->
  Ast ->
  Either Error (Map.Map (ClassExpr, Bool, Bool) ClassInfo)
resolveClasses params matcher ast = do
  entries <- traverse resolveOne (Map.keys keys)
  pure (Map.fromList entries)
  where
    keys =
      Map.fromList
        [((expr, ci, uni), ()) | (expr, ci, uni) <- collectClasses ast]
    resolveOne key@(expr, ci, uni) = do
      (ranges, strings, positiveRanges) <-
        resolveClassExpr matcher (cpFullFold params) expr ci uni
      let info =
            buildClassInfo
              (cpCanonical params)
              (cpFullFold params)
              ci
              uni
              ranges
              positiveRanges
              strings
      pure (key, info)

collectClasses :: Ast -> [(ClassExpr, Bool, Bool)]
collectClasses = go
  where
    go (AClass expr ci uni) = [(expr, ci, uni)]
    go (AConcat es) = concatMap go es
    go (AAlt es) = concatMap go es
    go (ARepeat e _ _ _ _) = go e
    go (ACapture _ _ e) = go e
    go (AGroup e) = go e
    go _ = []

-- | Fragment automata are built once per distinct
-- fragment and shared by size estimation, first-set
-- analysis, literal extraction, and emission: building
-- them per use multiplied the cost of large classes.
collectFrags :: CompileParams -> Ast -> [FragData]
collectFrags params = go
  where
    go (AFrag fd) = [fd]
    go (ALit c ci uni) =
      [ runToFragWith
          (cpFullFold params)
          (cpCanonical params)
          [c]
          ci
          uni
      ]
    go (AConcat es) = concatMap go es
    go (AAlt es) = concatMap go es
    go (ARepeat e _ _ _ _) = go e
    go (ACapture _ _ e) = go e
    go (AGroup e) = go e
    go _ = []

fragAutoLookup ::
  CompileParams -> Map.Map FragData Automaton -> FragData -> Automaton
fragAutoLookup params autos fd =
  Map.findWithDefault
    (buildFragmentAutomaton (cpCanonical params) fd)
    fd
    autos

atomFirst ::
  CompileParams ->
  Map.Map (ClassExpr, Bool, Bool) ClassInfo ->
  Map.Map FragData Automaton ->
  Ast ->
  Maybe [Word32]
atomFirst params _ autos (AFrag fd) =
  automatonFirstCps (fragAutoLookup params autos fd)
atomFirst params _ autos (ALit c ci uni) =
  automatonFirstCps
    ( fragAutoLookup
        params
        autos
        (runToFragWith (cpFullFold params) (cpCanonical params) [c] ci uni)
    )
atomFirst _ infos _ (AClass expr ci uni) =
  ciFirstCps =<< Map.lookup (expr, ci, uni) infos
atomFirst _ _ _ _ = Nothing

classMaxOf ::
  Map.Map (ClassExpr, Bool, Bool) ClassInfo ->
  ClassExpr ->
  Bool ->
  Bool ->
  Maybe Int
classMaxOf infos expr ci uni =
  ciMaxLen =<< Map.lookup (expr, ci, uni) infos

classLitOf ::
  Map.Map (ClassExpr, Bool, Bool) ClassInfo ->
  ClassExpr ->
  Bool ->
  Bool ->
  Maybe [Word32]
classLitOf infos expr ci uni =
  ciLiteral =<< Map.lookup (expr, ci, uni) infos

fragMaxOf ::
  CompileParams -> Map.Map FragData Automaton -> FragData -> Maybe Int
fragMaxOf params autos fd =
  automatonMaxLen (fragAutoLookup params autos fd)

-- ---------------------------------------------------------- stream needs

needsGrapheme :: CompileParams -> Ast -> Bool
needsGrapheme params ast =
  cpGraphemeMode params || needsKind isGrapheme ast || hasCluster ast
  where
    hasCluster (AGraphemeCluster _ _) = True
    hasCluster (AConcat es) = any hasCluster es
    hasCluster (AAlt es) = any hasCluster es
    hasCluster (ARepeat e _ _ _ _) = hasCluster e
    hasCluster (ACapture _ _ e) = hasCluster e
    hasCluster (AGroup e) = hasCluster e
    hasCluster _ = False

isGrapheme :: AssertKind -> Bool
isGrapheme AGraphemeBoundary = True
isGrapheme ANotGraphemeBoundary = True
isGrapheme _ = False

isWordUax :: AssertKind -> Bool
isWordUax AWordBoundaryUax = True
isWordUax ANotWordBoundaryUax = True
isWordUax _ = False

isSentence :: AssertKind -> Bool
isSentence ASentenceBoundary = True
isSentence ANotSentenceBoundary = True
isSentence _ = False

needsKind :: (AssertKind -> Bool) -> Ast -> Bool
needsKind p = go
  where
    go (AAssert k) = p k
    go (AConcat es) = any go es
    go (AAlt es) = any go es
    go (ARepeat e _ _ _ _) = go e
    go (ACapture _ _ e) = go e
    go (AGroup e) = go e
    go _ = False

-- ---------------------------------------------------------- emission

data CounterData = CounterData
  { cdCounters :: !(V.Vector CounterInfo)
  , cdOffsets :: !(VU.Vector Int)
  , cdConfigPc :: !(VU.Vector Int)
  , cdConfigCount :: !(VU.Vector Int)
  , cdBaseByPc :: !(VU.Vector Int)
  , cdMinByPc :: !(VU.Vector Int)
  , cdMaxByPc :: !(VU.Vector Int)
  , cdGreedyByPc :: !(VU.Vector Int)
  , cdKindByPc :: !(VU.Vector Int)
  , cdValByPc :: !(VU.Vector Int)
  }

resolve :: CState -> (VU.Vector Word64, V.Vector Dispatch, CounterData)
resolve st =
  let -- The code list is built by prepending, continuation first,
      -- so its head is the program entry.
      code = cCode st
      labelPc =
        Map.fromList
          [ (l, pc)
          | (pc, (Just l, _)) <- zip [0 ..] code
          ]
      insts = VU.fromList (map (encodeInst . convert labelPc . snd) code)
      dispatches =
        V.fromList
          [ Dispatch
              ( V.map
                  (\(cl, g, t) -> (cl, g, pcOf labelPc t))
                  (dspEntries d)
              )
          | d <- reverse (cDispatches st)
          ]
      counters = V.fromList (reverse (cCounters st))
      offsets =
        VU.fromList (scanl (+) 0 (map counterSlots (V.toList counters)))
      counterPcOf idx =
        maybe
          0
          id
          (VU.findIndex (\w -> decodeInst w == ICount idx) insts)
      counterPcs = V.generate (V.length counters) counterPcOf
      configPcs =
        VU.concat
          ( VU.enumFromN 0 (VU.length insts)
              : [ VU.replicate
                    (counterSlots (V.unsafeIndex counters i))
                    (V.unsafeIndex counterPcs i)
                | i <- [0 .. V.length counters - 1]
                ]
          )
      configCounts =
        VU.concat
          ( VU.replicate (VU.length insts) (-1)
              : [ VU.enumFromN 0 (counterSlots (V.unsafeIndex counters i))
                | i <- [0 .. V.length counters - 1]
                ]
          )
      byPc f =
        VU.generate
          (VU.length insts)
          ( \pc -> case decodeInst (VU.unsafeIndex insts pc) of
              ICount idx -> f idx (V.unsafeIndex counters idx)
              _ -> 0
          )
      counterData =
        CounterData
          { cdCounters = counters
          , cdOffsets = offsets
          , cdConfigPc = configPcs
          , cdConfigCount = configCounts
          , cdBaseByPc =
              byPc (\idx _ -> VU.length insts + VU.unsafeIndex offsets idx)
          , cdMinByPc = byPc (\_ info -> cntMin info)
          , cdMaxByPc = byPc (\_ info -> cntMax info)
          , cdGreedyByPc = byPc (\_ info -> if cntGreedy info then 1 else 0)
          , cdKindByPc =
              byPc
                ( \_ info -> case cntKind info of
                    CounterChar _ -> 0
                    CounterClass _ -> 1
                )
          , cdValByPc =
              byPc
                ( \_ info -> case cntKind info of
                    CounterChar c -> fromIntegral c
                    CounterClass ci -> ci
                )
          }
   in (insts, dispatches, counterData)
  where
    convert m einst = case einst of
      EChar c -> IChar c
      EAny d crlf -> IAny d crlf
      EClass i -> IClass i
      EDispatch i -> IDispatch i
      ESplit x y -> ISplit (pcOf m x) (pcOf m y)
      EJmp x -> IJmp (pcOf m x)
      ESave s -> ISave s
      EAssert k -> IAssert k
      EMatch -> IMatch
      ECount i -> ICount i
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

emitConsumeRanges :: Ranges -> C Label
emitConsumeRanges rs = case rangesPairs rs of
  [(lo, hi)]
    | lo == hi -> emitLabeled (EChar lo)
  _ -> do
    i <- classIndex rs
    emitLabeled (EClass i)

-- A dead end: a jump to itself. Epsilon closure marks the
-- pc seen, pushes it once more, finds it seen, and the
-- thread dies.
emitDead :: C Label
emitDead = do
  l <- freshLabel
  emitAt l (EJmp l)
  pure l

compileNode :: Ast -> Label -> C Label
compileNode AEmpty next = pure next
compileNode (ALit c ci uni) next = do
  st <- get
  let params = cParams st
  compileNode
    ( AFrag
        ( runToFragWith
            (cpFullFold params)
            (cpCanonical params)
            [c]
            ci
            uni
        )
    )
    next
compileNode (AFrag fd) next = do
  st <- get
  emitAutomaton
    (fragAutoLookup (cParams st) (cFragAutos st) fd)
    next
compileNode (AAny dotAll crlf) next = emitDot dotAll crlf next
compileNode (AGraphemeCluster dotAll crlf) next =
  emitCluster dotAll crlf next
compileNode (AClass expr ci uni) next = do
  st <- get
  case Map.lookup (expr, ci, uni) (cClassInfos st) of
    Just info -> emitClass info next
    Nothing -> emitDead
compileNode (AAssert kind) _ = emitLabeled (EAssert kind)
compileNode (AGroup e) next = compileNode e next
compileNode (ACapture idx _ e) _next = do
  st <- get
  let canonical = cpCanonical (cParams st)
  endSave <- emitLabeled (ESave (2 * idx + 1))
  endEntry <-
    if canonical
      then do
        origL <- emitLabeled (EAssert AOrigBoundary)
        if idx == 0
          then emitLabeled (EAssert ACanonicalBoundary)
          else pure origL
      else pure endSave
  _ <- compileNode e endEntry
  startSave <- emitLabeled (ESave (2 * idx))
  if canonical
    then do
      origL <- emitLabeled (EAssert AOrigBoundary)
      if idx == 0
        then emitLabeled (EAssert ACanonicalBoundary)
        else pure origL
    else pure startSave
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
      emitLabeled (ESplit entry restEntry)
compileNode (ARepeat e n mx greed sp) next = do
  st <- get
  if cCountersEnabled st
    && counterEligible (cParams st) (cClassInfos st) e
    then do
      kind <- counterKindOf e
      idx <-
        registerCounter
          (CounterInfo kind n (maybe maxBound id mx) (greed == Greedy))
      _ <- emitLabeled (EJmp next)
      emitLabeled (ECount idx)
    else compileRepeatExpanded e n mx greed sp next

compileRepeatExpanded :: Ast -> Int -> Maybe Int -> Greed -> Span -> Label -> C Label
compileRepeatExpanded e 0 Nothing greed _ next = do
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
compileRepeatExpanded e 0 (Just 1) greed _ next = do
  bodyEntry <- compileNode e next
  let (x, y) = splitOrder greed bodyEntry next
  emitLabeled (ESplit x y)
compileRepeatExpanded e 1 Nothing greed _ next = do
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
compileRepeatExpanded e n Nothing greed sp next
  | n >= 2 =
      compileNode
        ( AConcat
            (replicate (n - 1) e ++ [ARepeat e 1 Nothing greed sp])
        )
        next
compileRepeatExpanded e n mx greed _ next =
  compileNode (desugarRepeat e n mx greed) next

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

-- ---------------------------------------------------------- counters

-- | Whether a repetition body is a single atom consuming
-- exactly one stream code point per iteration, with no
-- captures or assertions: the shape a counter instruction
-- can replace. Case-insensitive literals and fragment
-- classes are excluded when their matches may span
-- several stream code points; dot is eligible only on
-- the identity stream, where it consumes exactly one
-- code point.
counterEligible ::
  CompileParams -> Map.Map (ClassExpr, Bool, Bool) ClassInfo -> Ast -> Bool
counterEligible params infos = go
  where
    go (AGroup e) = go e
    go (ALit c ci uni) =
      fragEligible
        (runToFragWith (cpFullFold params) (cpCanonical params) [c] ci uni)
    go (AFrag fd) = fragEligible fd
    go (AClass expr ci uni) = case Map.lookup (expr, ci, uni) infos of
      Just info -> ciAutomaton info == Nothing
      Nothing -> False
    go (AAny _ _) = not (cpCanonical params)
    go _ = False

fragEligible :: FragData -> Bool
fragEligible (FragExact [alts]) = not (null alts)
fragEligible (FragExact _) = False
fragEligible (FragSegments [seg] mode _) = case (mode, seg) of
  (FoldFull, _) -> False
  (_, FragSegment (Just _) []) -> True
  (_, FragSegment Nothing [_]) -> True
  _ -> False
fragEligible (FragSegments _ _ _) = False

-- | Total counter configurations the pattern needs,
-- saturated above the enabling cap. Ineligible
-- repetitions multiply their body's total by the number
-- of copies expansion emits.
counterSlotTotal :: (Ast -> Bool) -> Ast -> Int
counterSlotTotal counterOk = go
  where
    cap = 2000001
    add a b = min cap (a + b)
    mul a b
      | a == 0 || b == 0 = 0
      | a > cap `div` b = cap
      | otherwise = min cap (a * b)
    go (ARepeat e n mx greed _)
      | counterOk e =
          counterSlots
            (CounterInfo (CounterChar 0) n (maybe maxBound id mx) (greed == Greedy))
      | otherwise = mul (go e) (copies n mx)
    go (AConcat es) = foldl add 0 (map go es)
    go (AAlt es) = foldl add 0 (map go es)
    go (ACapture _ _ e) = go e
    go (AGroup e) = go e
    go _ = 0
    copies n mx = case mx of
      Nothing -> max 1 n
      Just m -> m

registerCounter :: CounterInfo -> C Int
registerCounter info = do
  st <- get
  let idx = length (cCounters st)
  modify' (\s -> s {cCounters = info : cCounters s})
  pure idx

counterKindOf :: Ast -> C CounterKind
counterKindOf (AGroup e) = counterKindOf e
counterKindOf (ALit c ci uni) = do
  st <- get
  kindOfFrag
    ( runToFragWith
        (cpFullFold (cParams st))
        (cpCanonical (cParams st))
        [c]
        ci
        uni
    )
counterKindOf (AFrag fd) = kindOfFrag fd
counterKindOf (AClass expr ci uni) = do
  st <- get
  case Map.lookup (expr, ci, uni) (cClassInfos st) of
    Just info -> CounterClass <$> classIndex (ciSingles info)
    Nothing -> CounterClass <$> classIndex (mkRanges [])
counterKindOf (AAny dotAll crlf) =
  CounterClass <$> classIndex firstRanges
  where
    firstRanges
      | dotAll = allScalars
      | otherwise =
          complementRanges (mkRanges ([(10, 10)] ++ [(13, 13) | crlf]))
counterKindOf _ = pure (CounterChar 0)

kindOfFrag :: FragData -> C CounterKind
kindOfFrag (FragExact [alts]) = charsKind alts
kindOfFrag (FragSegments [FragSegment (Just c) []] FoldNone _) =
  pure (CounterChar c)
kindOfFrag (FragSegments [FragSegment Nothing [m]] FoldNone _) =
  pure (CounterChar m)
kindOfFrag (FragSegments [FragSegment (Just c) []] FoldSimple _) =
  CounterClass <$> classIndex (foldClose (mkRanges [(c, c)]))
kindOfFrag (FragSegments [FragSegment Nothing [m]] FoldSimple _) =
  CounterClass <$> classIndex (foldClose (mkRanges [(m, m)]))
kindOfFrag _ = pure (CounterChar 0)

charsKind :: [Word32] -> C CounterKind
charsKind [c] = pure (CounterChar c)
charsKind cs =
  CounterClass <$> classIndex (mkRanges [(c, c) | c <- cs])

-- ---------------------------------------------------------- automata and atoms

-- Emit a fragment automaton. Transitions are tried before
-- the accept exit, so longer fragment matches win (the
-- UTS #18 string rule). Boundary alignment of match and
-- capture endpoints is asserted at saves and at the match
-- instruction, not at atom exits: under canonical matching
-- an atom may end inside a combining sequence as long as
-- the enclosing match and capture boundaries align.
emitAutomaton :: Automaton -> Label -> C Label
emitAutomaton auto next = do
  acceptL <- emitLabeled (EJmp next)
  stateLabels <- V.fromList <$> mapM (const freshLabel) (auStates auto)
  mapM_ (emitState acceptL stateLabels) (zip [0 ..] (auStates auto))
  -- The entry jump is emitted last so it is physically
  -- first in the block: predecessors that fall through
  -- (assertions, saves) reach the start state, not
  -- whichever state block happens to be first.
  emitLabeled (EJmp (V.unsafeIndex stateLabels (auStart auto)))
  where
    -- Each state emits one dispatch instruction over its
    -- merged transitions; accepting states split to the
    -- accept exit behind the dispatch, preserving the
    -- transitions-over-accept priority of a split chain.
    emitState acceptL stateLabels (i, info) = do
      dIdx <- registerDispatch (mergeTransitions (asiTransitions info)) stateLabels
      dL <- emitLabeled (EDispatch dIdx)
      entry <-
        if asiAccept info
          then emitLabeled (ESplit dL acceptL)
          else pure dL
      aliasLabel (V.unsafeIndex stateLabels i) entry
    registerDispatch :: [Transition] -> V.Vector Label -> C Int
    registerDispatch transitions stateLabels = do
      st <- get
      let idx = cNextDispatch st
          disp =
            Dispatch
              ( V.fromList
                  [ ( makeClass (trRanges tr)
                    , trGuard tr
                    , V.unsafeIndex stateLabels (trTarget tr)
                    )
                  | tr <- transitions
                  ]
              )
      modify'
        ( \s ->
            s
              { cDispatches = disp : cDispatches s
              , cNextDispatch = idx + 1
              }
        )
      pure idx
    -- Transitions to the same target under the same guard
    -- merge into one entry over the union of their ranges:
    -- full folding produces many feed transitions per state
    -- that differ only in their ranges.
    mergeTransitions transitions =
      [ Transition (mconcat ranges) guard target
      | ((guard, target), ranges) <-
          Map.toList
            ( Map.fromListWith
                (++)
                [ ((trGuard tr, trTarget tr), [trRanges tr])
                | tr <- transitions
                ]
            )
      ]

-- Emit a class atom: fragment alternatives first (longer
-- matches win), then the singles class.
emitClass :: ClassInfo -> Label -> C Label
emitClass info next = do
  singlesEntry <-
    if nullRanges (ciSingles info)
      then pure Nothing
      else do
        _ <- emitLabeled (EJmp next)
        entry <- emitConsumeRanges (ciSingles info)
        pure (Just entry)
  fragEntry <- case ciAutomaton info of
    Just auto -> Just <$> emitAutomaton auto next
    Nothing -> pure Nothing
  case (fragEntry, singlesEntry) of
    -- Singles take priority over fragment targets: a
    -- class atom prefers a single-code-point match, and
    -- multi-code-point fold spans match only when no
    -- single-code-point match leads to an overall match.
    (Just f, Just s) -> emitLabeled (ESplit s f)
    (Just f, Nothing) -> pure f
    (Nothing, Just s) -> pure s
    (Nothing, Nothing) -> emitDead

allScalars :: Ranges
allScalars = mkRanges [(0, 0xD7FF), (0xE000, 0x10FFFF)]

-- Dot: consume one original code point. The first stream
-- code point is restricted by the dot-all and CRLF flags;
-- the remainder of the original code point's decomposition
-- is consumed unconditionally up to the original boundary.
-- In canonical mode the dot consumes one canonical unit:
-- stream code points up to the next position that is both
-- a unit and an original boundary, so a starter and its
-- combining marks (and a Hangul jamo sequence) match as
-- one character in composed and decomposed text alike.
emitDot :: Bool -> Bool -> Label -> C Label
emitDot dotAll crlf next = do
  st <- get
  if cpCanonical (cParams st)
    then do
      _ <- emitLabeled (EJmp next)
      _ <- emitLabeled (EAssert AOrigBoundary)
      exitL <- emitLabeled (EAssert AUnitBoundary)
      loopL <- freshLabel
      _ <- emitLabeled (EJmp loopL)
      _ <- emitConsumeRanges allScalars
      -- The continuation branch is guarded by the
      -- not-unit assertion: without it, a thread that
      -- consumed past the first unit boundary survives
      -- and the dot matches more than one canonical unit
      -- whenever the shorter match fails later.
      contL <- emitLabeled (EAssert ANotUnitBoundary)
      emitAt loopL (ESplit contL exitL)
      emitConsumeRanges firstRanges
    else do
      _ <- emitLabeled (EJmp next)
      exitL <- emitLabeled (EAssert AOrigBoundary)
      loopL <- freshLabel
      _ <- emitLabeled (EJmp loopL)
      _ <- emitConsumeRanges allScalars
      contL <- emitLabeled (EAssert ANotOrigBoundary)
      emitAt loopL (ESplit contL exitL)
      emitConsumeRanges firstRanges
  where
    firstRanges
      | dotAll = allScalars
      | otherwise =
          complementRanges (mkRanges ([(10, 10)] ++ [(13, 13) | crlf]))

-- A grapheme cluster: consume original code points until
-- the next grapheme boundary. The first code point is
-- restricted by the dot-all and CRLF flags (for @\\X@ both
-- are permissive).
emitCluster :: Bool -> Bool -> Label -> C Label
emitCluster dotAll crlf next = do
  _ <- emitLabeled (EJmp next)
  exitL <- emitLabeled (EAssert AGraphemeBoundary)
  loopL <- freshLabel
  contBody <- emitDot True False loopL
  _ <- pure contBody
  contL <- emitLabeled (EAssert ANotGraphemeBoundary)
  emitAt loopL (ESplit contL exitL)
  emitDot dotAll crlf loopL
