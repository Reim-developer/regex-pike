-- | Segment automata for literal fragments and class
-- string alternatives.
--
-- A fragment matches a sequence of normalization segments
-- against the stream. The automaton state records, per
-- target, the current segment and the marks still owed.
-- Marks are consumed in any order (multiset matching) on
-- the canonical stream and in written order on the identity
-- stream. Under full case folding a stream code point is
-- matched by feeding its fold sequence into the automaton,
-- which is what enforces UAX #21 composition boundaries: a
-- feed that overshoots the segment fails, so @s@ does not
-- match @ß@.
--
-- Automata are determinized over sets of configurations, so
-- emission is one dispatch instruction per state and the
-- Pike VM explores at most one thread per state. Transition
-- classes are disjoint ranges, so transition priority never
-- affects the result.
{-# LANGUAGE CPP #-}
module Text.Regex.Pike.Compiler.Fragment
  ( Transition (..)
  , AutoStateInfo (..)
  , Automaton (..)
  , buildSegmentAutomaton
  , buildExactAutomaton
  , buildFragmentAutomaton
  , automatonBound
  , automatonFirstCps
  , automatonMaxLen
  , fragBound
  , fragmentFirstCps
  ) where

import Data.Bits (xor)
import Data.List (sortBy)
#if !MIN_VERSION_base(4,20,0)
import Data.List (foldl')
#endif
import qualified Data.IntSet as IntSet
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Vector as V
import Data.Word (Word32)

import Text.Regex.Pike.AST
  ( AssertKind (..)
  , FoldMode (..)
  , FragData (..)
  , FragSegment (..)
  )
import Text.Regex.Pike.Unicode.Folding (foldChar, foldOrbit)
import Text.Regex.Pike.Unicode.Normalization
  ( decomposeCp
  , feedGroupList
  , feedSeqOf
  )
import Text.Regex.Pike.Unicode.Ranges (Ranges, emptyRanges, mkRanges, rangesPairs)

-- | One automaton transition: consume a stream code point in
-- the ranges (after the optional guard assertion) and move
-- to the target state.
data Transition = Transition
  { trRanges :: !Ranges
  , trGuard :: !(Maybe AssertKind)
  , trTarget :: !Int
  }
  deriving (Eq, Show)

-- | One determinized state.
data AutoStateInfo = AutoStateInfo
  { asiTransitions :: ![Transition]
  , asiAccept :: !Bool
  }
  deriving (Eq, Show)

-- | A determinized fragment automaton. Accepting states
-- continue to the fragment's continuation through an
-- original-boundary assertion emitted by the compiler.
data Automaton = Automaton
  { auStates :: ![AutoStateInfo]
  , auStart :: !Int
  , -- | Determinization stopped at the state cap; the
    -- automaton is incomplete and must never be emitted.
    -- Its bound exceeds every program-size cap, so size
    -- estimation rejects the pattern first.
    auTruncated :: !Bool
  }
  deriving (Eq, Show)

-- | Upper bound on the instruction count of emitting an
-- automaton: one dispatch per state, plus one split for
-- accepting states, plus two for the shared accept exit
-- and entry jump.
automatonBound :: Automaton -> Int
automatonBound auto
  | auTruncated auto = 1000000000
  | otherwise =
      2
        + sum
          [ 1 + (if asiAccept st then 1 else 0)
          | st <- auStates auto
          ]

-- | First stream code points of an automaton, when the set
-- is small enough for prefiltering.
automatonFirstCps :: Automaton -> Maybe [Word32]
automatonFirstCps auto = case auStates auto of
  [] -> Nothing
  states ->
    let start = states !! auStart auto
        ranges = concatMap (rangesPairs . trRanges) (asiTransitions start)
        total = sum [fromIntegral (hi - lo + 1) :: Int | (lo, hi) <- ranges]
     in if null ranges || total > 256
          then Nothing
          else Just (concatMap (\(lo, hi) -> [lo .. hi]) ranges)

-- | Longest stream sequence an automaton accepts, in
-- transitions, when the automaton is acyclic. Segment
-- and exact automata progress through configurations, so
-- they are acyclic; a cycle (or truncation) yields
-- 'Nothing'.
automatonMaxLen :: Automaton -> Maybe Int
automatonMaxLen auto
  | auTruncated auto = Nothing
  | otherwise = fst (go (auStart auto) Set.empty Map.empty)
  where
    states = V.fromList (auStates auto)
    go i visiting memo
      | Set.member i visiting = (Nothing, memo)
      | otherwise = case Map.lookup i memo of
          Just v -> (v, memo)
          Nothing ->
            let info = V.unsafeIndex states i
                visiting' = Set.insert i visiting
                step (acc, m) tr = case acc of
                  Nothing -> (Nothing, m)
                  Just accBest -> case go (trTarget tr) visiting' m of
                    (Just sub, m') -> (Just (max accBest (sub + 1)), m')
                    (Nothing, m') -> (Nothing, m')
                (best, memo') =
                  foldl'
                    step
                    (Just (if asiAccept info then 0 else -1), memo)
                    (asiTransitions info)
                result = case best of
                  Just v | v >= 0 -> Just v
                  _ -> Nothing
             in (result, Map.insert i result memo')

-- | Instruction bound of a fragment.
fragBound :: Bool -> FragData -> Int
fragBound canonical fd = automatonBound (buildFragmentAutomaton canonical fd)

-- | First stream code points of a fragment.
fragmentFirstCps :: Bool -> FragData -> Maybe [Word32]
fragmentFirstCps canonical fd =
  automatonFirstCps (buildFragmentAutomaton canonical fd)

-- | Build the automaton for a fragment. The boolean selects
-- the canonical stream alphabet.
buildFragmentAutomaton :: Bool -> FragData -> Automaton
buildFragmentAutomaton canonical fd = case fd of
  FragSegments segments mode ordered ->
    buildSegmentAutomaton mode ordered canonical [segments]
  FragExact positions -> buildExactAutomaton canonical [positions]

-- ---------------------------------------------------------------- determinization

-- Determinize a configuration machine. The step function
-- maps a set of configurations to disjoint transitions.
-- Determinization stops at 'maxAutomatonStates' states: a
-- segment with many distinct marks has exponentially many
-- mark-subset configurations, and an uncapped determinization
-- would make compilation itself the denial of service. A
-- truncated automaton carries an over-cap bound, so size
-- estimation rejects the pattern with 'ProgramTooLarge'.
maxAutomatonStates :: Int
maxAutomatonStates = 20000

-- | Feed-group indexes shared by every determinization:
-- feed sequence to producing ranges, feed sequence to
-- matched ranges, and head code point to feed sequences.
feedGroupMaps ::
  Bool ->
  ( Map.Map [Word32] Ranges
  , Map.Map [Word32] Ranges
  , Map.Map Word32 [[Word32]]
  )
feedGroupMaps True = feedGroupMapsCanonical
feedGroupMaps False = feedGroupMapsIdentity

feedGroupMapsCanonical ::
  ( Map.Map [Word32] Ranges
  , Map.Map [Word32] Ranges
  , Map.Map Word32 [[Word32]]
  )
feedGroupMapsCanonical = buildFeedGroupMaps True

feedGroupMapsIdentity ::
  ( Map.Map [Word32] Ranges
  , Map.Map [Word32] Ranges
  , Map.Map Word32 [[Word32]]
  )
feedGroupMapsIdentity = buildFeedGroupMaps False

buildFeedGroupMaps ::
  Bool ->
  ( Map.Map [Word32] Ranges
  , Map.Map [Word32] Ranges
  , Map.Map Word32 [[Word32]]
  )
buildFeedGroupMaps canonical =
  (feedGroups, feedRanges, feedsByHead)
  where
    feedGroups = Map.fromList (feedGroupList canonical)
    feedRanges =
      Map.fromList
        [ (fs, rangesForFeed fs)
        | fs <- Map.keys feedGroups
        ]
    feedsByHead =
      Map.fromListWith
        (++)
        [ (h, [fs])
        | fs@(h : _) <- Map.keys feedGroups
        ]
    rangesForFeed fs =
      mkRanges
        ( rangesPairs (Map.findWithDefault emptyRanges fs feedGroups)
            ++ case fs of
              [c]
                | feedSeqOf canonical c == [c] -> [(c, c)]
              _ -> []
        )

determinize ::
  Ord cfg =>
  (cfg -> Bool) ->
  ([cfg] -> [(Ranges, Maybe AssertKind, [cfg])]) ->
  [cfg] ->
  Automaton
determinize isAccept step startCfgs = Automaton states 0 truncated
  where
    -- Configurations are interned to small integers and
    -- states are 'IntSet's of configuration ids: comparing
    -- sets of tuples with lists is the determinization hot
    -- spot for classes with thousands of targets.
    (startState, intern0) = internAll (Map.empty, Map.empty) startCfgs
    (states, truncated) =
      build
        (Map.singleton (stateKey startState) [(startState, 0)])
        1
        [startState]
        []
        []
        intern0
    -- States are keyed by (size, hash) buckets: comparing
    -- large configuration sets lexicographically on every
    -- map lookup dominates determinization for classes with
    -- thousands of targets.
    stateKey set =
      ( IntSet.size set
      , IntSet.foldl' (\h i -> (h * 1099511628211) `xor` i) 1469598103934665603 set
      )
    lookupState ids set =
      case Map.lookup (stateKey set) ids of
        Nothing -> Nothing
        Just bucket -> lookup set bucket
    insertState ids set i =
      Map.insertWith (++) (stateKey set) [(set, i)] ids
    internAll intern cfgs = foldl' internStep (IntSet.empty, intern) cfgs
      where
        internStep (!set, !intern') cfg =
          let (i, intern'') = internOne intern' cfg
           in (IntSet.insert i set, intern'')
    internOne (ids, byId) cfg = case Map.lookup cfg ids of
      Just i -> (i, (ids, byId))
      Nothing ->
        let i = Map.size ids
         in (i, (Map.insert cfg i ids, Map.insert i cfg byId))
    -- The work queue is a front list plus a reversed back
    -- list, and every step forces its results: lazy queue
    -- appends and transition thunks retain the whole build
    -- history, which turns determinization of a complement
    -- class into gigabytes of GC work.
    build ids stateCount front back acc intern
      | stateCount > maxAutomatonStates =
          ( reverse acc
              ++ replicate
                (stateCount - length acc)
                (AutoStateInfo [] False)
          , True
          )
      | otherwise = case front of
          [] -> case back of
            [] -> (reverse acc, False)
            _ -> build ids stateCount (reverse back) [] acc intern
          (current : front') ->
            let byId = snd intern
                cfgs =
                  [ byId Map.! i | i <- IntSet.toList current ]
                transitions =
                  [ (ranges, guard, targetCfgs)
                  | (ranges, guard, targetCfgs) <- step cfgs
                  , not (null targetCfgs)
                  ]
                (ids', stateCount', back', intern', transRev) =
                  foldl'
                    assignTarget
                    (ids, stateCount, back, intern, [])
                    transitions
                info =
                  AutoStateInfo
                    { asiTransitions = reverse transRev
                    , asiAccept = any isAccept cfgs
                    }
             in info `seq`
                  build ids' stateCount' front' back' (info : acc) intern'
    assignTarget (!ids, !stateCount, !back, !intern, !transRev) (ranges, guard, targetCfgs) =
      let (target, intern1) = internAll intern targetCfgs
          (targetId, ids1, stateCount1, back1) =
            case lookupState ids target of
              Just i -> (i, ids, stateCount, back)
              Nothing ->
                ( stateCount
                , insertState ids target stateCount
                , stateCount + 1
                , target : back
                )
       in ( ids1
          , stateCount1
          , back1
          , intern1
          , Transition ranges guard targetId : transRev
          )

-- ---------------------------------------------------------------- segment automata

-- (target, segment, marks still owed, starter consumed)
type SegConfig = (Int, Int, [Word32], Bool)

-- | Build a segment automaton over a list of targets, each
-- a list of segments. Arguments: fold mode, ordered marks,
-- canonical stream (for feed sequences), targets.
buildSegmentAutomaton ::
  FoldMode -> Bool -> Bool -> [[FragSegment]] -> Automaton
buildSegmentAutomaton mode ordered canonical targetLists =
  determinize acceptConfig step startSet
  where
    -- Targets are indexed constantly during determinization;
    -- a vector keeps indexing O(1) when a complement class
    -- carries thousands of targets.
    targets = V.fromList (map V.fromList targetLists)
    targetCount = V.length targets
    segAt t i = V.unsafeIndex (V.unsafeIndex targets t) i
    segCount t = V.length (V.unsafeIndex targets t)
    startSet :: [SegConfig]
    startSet =
      [ normalizeConfig (t, 0, marksOf t 0, False)
      | t <- [0 .. targetCount - 1]
      ]
    marksOf t i =
      if i < segCount t then fragMarks (segAt t i) else []
    acceptConfig :: SegConfig -> Bool
    acceptConfig (t, i, _, _) = i >= segCount t
    normalizeConfig :: SegConfig -> SegConfig
    normalizeConfig cfg@(t, i, owed, done)
      | acceptConfig cfg = (t, i, [], True)
      | not done && fragStarter (segAt t i) == Nothing =
          normalizeConfig (t, i, owed, True)
      | done && null owed = normalizeConfig (t, i + 1, marksOf t (i + 1), False)
      | otherwise = cfg
    neededCps cfg@(t, i, owed, done)
      | acceptConfig cfg = []
      | not done = case fragStarter (segAt t i) of
          Just s -> [s]
          Nothing -> []
      | ordered = take 1 owed
      | otherwise = distinct owed
    stepExact cfg@(t, i, owed, done) c
      | acceptConfig cfg = []
      | not done = case fragStarter (segAt t i) of
          Just s
            | c == s -> [normalizeConfig (t, i, owed, True)]
          _ -> []
      | ordered = case owed of
          (m : rest)
            | c == m -> [normalizeConfig (t, i, rest, True)]
          _ -> []
      | c `elem` owed = [normalizeConfig (t, i, removeOne c owed, True)]
      | otherwise = []
    stepSimple cfg@(t, i, owed, done) f
      | acceptConfig cfg = []
      | not done = case fragStarter (segAt t i) of
          Just s
            | foldChar s == f -> [normalizeConfig (t, i, owed, True)]
          _ -> []
      | ordered = case owed of
          (m : rest)
            | foldChar m == f -> [normalizeConfig (t, i, rest, True)]
          _ -> []
      | otherwise =
          [ normalizeConfig (t, i, removeOne m owed, True)
          | m <- distinct owed
          , foldChar m == f
          ]
    stepFeed cfg fs = foldl stepOne [cfg] fs
      where
        stepOne cfgs c = concatMap (\cfg' -> stepExact cfg' c) cfgs
    -- Feed groups, feed ranges, and the by-head feed index
    -- are shared top-level values (see feedGroupMaps):
    -- rebuilding them per determinization dominated
    -- FoldFull compilation of large classes.
    (feedGroups, feedRanges, feedsByHead) = feedGroupMaps canonical
    rangesForFeed fs =
      mkRanges
        ( rangesPairs (Map.findWithDefault emptyRanges fs feedGroups)
            ++ case fs of
              [c]
                | feedSeqOf canonical c == [c] -> [(c, c)]
              _ -> []
        )
    rangesOfFeed fs = case Map.lookup fs feedRanges of
      Just rs -> rs
      Nothing -> rangesForFeed fs
    step configs = case mode of
      FoldNone ->
        [ (mkRanges [(c, c)], Nothing, target)
        | (c, cfgs) <- Map.toList byNeeded
        , let target = concatMap (\cfg -> stepExact cfg c) cfgs
        , not (null target)
        ]
      FoldSimple ->
        [ (ranges, Nothing, target)
        | (f, (rep, cfgs)) <- Map.toList byFold
        , let target = concatMap (\cfg -> stepSimple cfg f) cfgs
        , not (null target)
        , let ranges =
                mkRanges
                  [ (x, x)
                  | x <- foldOrbit rep
                  ]
        ]
      FoldFull ->
        [ (rangesOfFeed fs, Nothing, target)
        | fs <- candidateFeeds configs
        , let target =
                concatMap
                  (\cfg -> stepFeed cfg fs)
                  (Map.findWithDefault [] (headOf fs) byNeeded)
        , not (null target)
        ]
        where
          headOf (h : _) = h
          headOf [] = 0
      where
        -- A candidate code point (or feed) can only progress
        -- configurations whose next needed code point it
        -- matches, so group configurations by needed code
        -- point instead of trying every candidate against
        -- every configuration (complement classes carry
        -- thousands of targets).
        byNeeded =
          Map.fromListWith
            (++)
            [ (c, [cfg])
            | cfg <- configs
            , c <- neededCps cfg
            ]
        byFold =
          Map.fromListWith
            (\(rep, cfgs) (_, cfgs') -> (rep, cfgs ++ cfgs'))
            [ (foldChar c, (c, [cfg]))
            | cfg <- configs
            , c <- neededCps cfg
            ]
    candidateFeeds configs =
      let needed = distinct (concatMap neededCps configs)
       in distinct
            ( [[c] | c <- needed]
                ++ concatMap
                  (\h -> Map.findWithDefault [] h feedsByHead)
                  needed
            )

removeOne :: Word32 -> [Word32] -> [Word32]
removeOne _ [] = []
removeOne x (y : ys)
  | x == y = ys
  | otherwise = y : removeOne x ys

distinct :: Ord a => [a] -> [a]
distinct = Set.toList . Set.fromList

-- ---------------------------------------------------------------- exact automata

-- (target, position, chosen alternative and offset in its
-- stream sequence)
type ExactConfig = (Int, Int, Maybe (Word32, Int))

-- | Build an exact-code-point automaton over targets, each a
-- list of positions with acceptable original code points.
-- Position starts require an original boundary; sequence
-- interiors require its absence, so an alternative matches
-- exactly one original code point.
buildExactAutomaton :: Bool -> [[[Word32]]] -> Automaton
buildExactAutomaton canonical targetLists =
  determinize acceptConfig step startSet
  where
    targets = V.fromList (map V.fromList targetLists)
    seqOf alt = if canonical then decomposeCp alt else [alt]
    startSet :: [ExactConfig]
    startSet =
      [ normalizeConfig (t, 0, Nothing)
      | t <- [0 .. V.length targets - 1]
      ]
    acceptConfig :: ExactConfig -> Bool
    acceptConfig (t, pos, _) =
      pos >= V.length (V.unsafeIndex targets t)
    normalizeConfig :: ExactConfig -> ExactConfig
    normalizeConfig cfg@(t, pos, malt)
      | acceptConfig cfg = (t, pos, Nothing)
      | otherwise = case malt of
          Just (alt, off)
            | off >= length (seqOf alt) ->
                normalizeConfig (t, pos + 1, Nothing)
          _ -> cfg
    stepConfig cfg@(t, pos, malt) x
      | acceptConfig cfg = []
      | otherwise = case malt of
          Nothing ->
            [ ( AOrigBoundary
              , normalizeConfig (t, pos, Just (alt, 1))
              )
            | alt <- V.unsafeIndex (V.unsafeIndex targets t) pos
            , case seqOf alt of
                (h : _) -> h == x
                [] -> False
            ]
          Just (alt, off) ->
            let seq' = seqOf alt
             in if off < length seq' && seq' !! off == x
                  then
                    [ ( ANotOrigBoundary
                      , normalizeConfig (t, pos, Just (alt, off + 1))
                      )
                    ]
                  else []
    nextCps cfg@(t, pos, malt)
      | acceptConfig cfg = []
      | otherwise = case malt of
          Nothing ->
            [ h
            | alt <- V.unsafeIndex (V.unsafeIndex targets t) pos
            , (h : _) <- [seqOf alt]
            ]
          Just (alt, off) ->
            let seq' = seqOf alt
             in if off < length seq' then [seq' !! off] else []
    step configs =
      [ (mkRanges [(x, x)], Just guard, target)
      | x <- distinct (concatMap nextCps configs)
      , guard <- [AOrigBoundary, ANotOrigBoundary]
      , let target =
              [ cfg'
              | cfg <- configs
              , (g, cfg') <- stepConfig cfg x
              , g == guard
              ]
      , not (null target)
      ]
