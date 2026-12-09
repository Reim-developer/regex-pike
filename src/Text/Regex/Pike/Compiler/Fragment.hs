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
#if !MIN_VERSION_base(4,20,0)
import Data.List (foldl')
#endif
import qualified Data.IntMap.Strict as IntMap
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
        (IntMap.singleton (stateKey startState) [(startState, 0)])
        1
        [startState]
        []
        []
        intern0
    -- States are keyed by hash buckets: comparing large
    -- configuration sets lexicographically on every map
    -- lookup dominates determinization for classes with
    -- thousands of targets.
    stateKey set =
      let (size, hash) =
            IntSet.foldl'
              (\(sz, h) i -> (sz + 1, (h * 1099511628211) `xor` i))
              (0, 1469598103934665603)
              set
       in hash * 31 + size
    lookupState ids set =
      case IntMap.lookup (stateKey set) ids of
        Nothing -> Nothing
        Just bucket -> lookup set bucket
    insertState ids set i =
      IntMap.insertWith (++) (stateKey set) [(set, i)] ids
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

-- Intern every suffix of every target list by cons
-- structure: suffix id 0 is the empty suffix, and every
-- other suffix id is keyed by (head item, tail suffix
-- id), assigned bottom-up. Key comparisons are O(1) in
-- the suffix length, so interning n suffixes costs
-- O(n log n); keying suffixes by the lists themselves
-- made compilation quadratic in the fragment length.
-- Returns the start suffix id of each target, the head
-- item of each suffix id, and the tail suffix id of
-- each suffix id.
internSuffixes ::
  Ord a => [[a]] -> ([Int], V.Vector (Maybe a), V.Vector Int)
internSuffixes targetLists =
  (reverse startIdsRev, headsVec, tailsVec)
  where
    (startIdsRev, _, entriesRev) =
      foldl' addTarget ([], Map.empty, []) targetLists
    entries = reverse entriesRev
    headsVec =
      V.fromList (Nothing : [Just item | (_, item, _) <- entries])
    tailsVec = V.fromList (0 : [t | (_, _, t) <- entries])
    addTarget (starts, table, entriesRev') items =
      let (sid, table', entriesRev'') =
            foldl' internStep (0, table, entriesRev') (reverse items)
       in (sid : starts, table', entriesRev'')
    internStep (tailId, table, entriesRev') item =
      case Map.lookup (item, tailId) table of
        Just i -> (i, table, entriesRev')
        Nothing ->
          let i = Map.size table + 1
           in ( i
              , Map.insert (item, tailId) i table
              , (i, item, tailId) : entriesRev'
              )

-- ---------------------------------------------------------------- segment automata

-- (remaining-segment suffix, marks still owed, starter
-- consumed). Configurations carry the suffix of segments
-- still to match rather than a target index: targets that
-- share a suffix (Hangul syllables sharing vowel and tail
-- jamo, classes sharing mark sets) produce identical
-- configurations, so determinization merges their states
-- instead of keeping one state chain per target. When the
-- starter is consumed the suffix advances past the current
-- segment, since the starter's identity no longer affects
-- future behaviour.
type SegConfig = (Int, [Word32], Bool)

-- | Build a segment automaton over a list of targets, each
-- a list of segments. Arguments: fold mode, ordered marks,
-- canonical stream (for feed sequences), targets.
buildSegmentAutomaton ::
  FoldMode -> Bool -> Bool -> [[FragSegment]] -> Automaton
buildSegmentAutomaton mode ordered canonical targetLists =
  determinize acceptConfig step startSet
  where
    -- Every suffix of every target, interned once:
    -- configurations reference suffixes by id and advance
    -- through the head/tail vectors.
    (startIds, segHeads, segTails) = internSuffixes targetLists
    emptySid = 0
    headSeg sid = V.unsafeIndex segHeads sid
    tailSid sid = V.unsafeIndex segTails sid
    startSet :: [SegConfig]
    startSet =
      [ normalizeConfig (sid, marksOfSid sid, False)
      | sid <- startIds
      ]
    marksOfSid sid = case headSeg sid of
      Just seg -> fragMarks seg
      Nothing -> []
    acceptConfig :: SegConfig -> Bool
    acceptConfig (sid, owed, _) = sid == emptySid && null owed
    normalizeConfig :: SegConfig -> SegConfig
    normalizeConfig cfg@(sid, owed, done)
      | acceptConfig cfg = (emptySid, [], True)
      | not done = case headSeg sid of
          Just seg
            | fragStarter seg == Nothing ->
                normalizeConfig (tailSid sid, owed, True)
          _ -> cfg
      | null owed = normalizeConfig (sid, marksOfSid sid, False)
      | otherwise = cfg
    neededCps cfg@(sid, owed, done)
      | acceptConfig cfg = []
      | not done = case headSeg sid of
          Just seg -> case fragStarter seg of
            Just s -> [s]
            Nothing -> []
          Nothing -> []
      | ordered = take 1 owed
      | otherwise = distinct owed
    stepExact cfg@(sid, owed, done) c
      | acceptConfig cfg = []
      | not done = case headSeg sid of
          Just seg -> case fragStarter seg of
            Just s
              | c == s ->
                  [normalizeConfig (tailSid sid, owed, True)]
            _ -> []
          Nothing -> []
      | ordered = case owed of
          (m : rest)
            | c == m -> [normalizeConfig (sid, rest, True)]
          _ -> []
      | c `elem` owed = [normalizeConfig (sid, removeOne c owed, True)]
      | otherwise = []
    stepSimple cfg@(sid, owed, done) f
      | acceptConfig cfg = []
      | not done = case headSeg sid of
          Just seg -> case fragStarter seg of
            Just s
              | foldChar s == f ->
                  [normalizeConfig (tailSid sid, owed, True)]
            _ -> []
          Nothing -> []
      | ordered = case owed of
          (m : rest)
            | foldChar m == f -> [normalizeConfig (sid, rest, True)]
          _ -> []
      | otherwise =
          [ normalizeConfig (sid, removeOne m owed, True)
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

-- (remaining-position suffix, chosen alternative and
-- offset in its stream sequence). As with segment
-- configurations, targets sharing a suffix share
-- configurations.
type ExactConfig = (Int, Maybe (Word32, Int))

-- | Build an exact-code-point automaton over targets, each a
-- list of positions with acceptable original code points.
-- Position starts require an original boundary; sequence
-- interiors require its absence, so an alternative matches
-- exactly one original code point.
buildExactAutomaton :: Bool -> [[[Word32]]] -> Automaton
buildExactAutomaton canonical targetLists =
  determinize acceptConfig step startSet
  where
    (startIds, posHeads, posTails) = internSuffixes targetLists
    emptySid = 0
    headAlts sid = case V.unsafeIndex posHeads sid of
      Just alts -> alts
      Nothing -> []
    tailSid sid = V.unsafeIndex posTails sid
    seqOf alt = if canonical then decomposeCp alt else [alt]
    startSet :: [ExactConfig]
    startSet =
      [ normalizeConfig (sid, Nothing)
      | sid <- startIds
      ]
    acceptConfig :: ExactConfig -> Bool
    acceptConfig (sid, _) = sid == emptySid
    normalizeConfig :: ExactConfig -> ExactConfig
    normalizeConfig cfg@(sid, malt)
      | acceptConfig cfg = (emptySid, Nothing)
      | otherwise = case malt of
          Just (alt, off)
            | off >= length (seqOf alt) ->
                normalizeConfig (tailSid sid, Nothing)
          _ -> cfg
    stepConfig cfg@(sid, malt) x
      | acceptConfig cfg = []
      | otherwise = case malt of
          Nothing ->
            [ ( AOrigBoundary
              , normalizeConfig (sid, Just (alt, 1))
              )
            | alt <- headAlts sid
            , case seqOf alt of
                (h : _) -> h == x
                [] -> False
            ]
          Just (alt, off) ->
            let seq' = seqOf alt
             in if off < length seq' && seq' !! off == x
                  then
                    [ ( ANotOrigBoundary
                      , normalizeConfig (sid, Just (alt, off + 1))
                      )
                    ]
                  else []
    nextCps cfg@(sid, malt)
      | acceptConfig cfg = []
      | otherwise = case malt of
          Nothing ->
            [ h
            | alt <- headAlts sid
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
