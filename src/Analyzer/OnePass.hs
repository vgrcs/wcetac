{-# LANGUAGE NamedFieldPuns #-}
-- | Producer fixed-point discovery and consumer local closure checking.
-- These are separate algorithms: the consumer never calls the worklist or
-- count producer, and never decides coverage by replaying a supplied path.
module Analyzer.OnePass
  ( produceInvariantEvidence, checkInvariantEvidence,
    produceLocalCertificate, checkLocalCertificate, checkLocalCertificateWithGraph,
    localSummary, localCostVector ) where

import Control.Monad (foldM, forM, forM_, unless, when)
import Control.Monad.State.Strict (StateT, get, put, runStateT)
import qualified Control.Monad.State.Strict as State
import Data.Array (Array, (!), array, assocs, bounds, elems, listArray, inRange, accumArray)
import Data.Binary (encode)
import qualified Data.ByteString.Lazy
import Control.Exception (SomeException, catch, displayException)
import qualified Data.Map.Strict as Map
import qualified Data.IntMap.Strict as IntMap
import qualified Data.Sequence as Seq
import qualified Data.List as List
import Data.Maybe (catMaybes)
import Arm.CPU
import Arm.Register (getReg)
import Arm.RegisterName (RegisterName(CPSR))
import Analyzer.ValueAbstraction (Value(CtrVal))
import Analyzer.Analysis (prepareAnalysis, defaultCFGBounded)
import Analyzer.ARM5StagePipeline ()
import Analyzer.Certificate
import Analyzer.CountCertificate
import Analyzer.LocalCertificate
import Analyzer.FlowCertificate (makeFlowLayout)
import Analyzer.InvariantState
import Analyzer.Interpreter (transfFrontierAlternativesBounded, FrontierTransfer(..))
import qualified Analyzer.IR as IR
import Analyzer.Label
import Analyzer.Lattice
import Analyzer.PipelineModel (WCET, configuredTimingModel)
import Analyzer.TimingModel (TimingModel)
import Analyzer.Semantics
import Analyzer.ProgramFlow (Forkable(compl))
import Analyzer.Serializer (sameEvidence)

type Relation = Rel (St (CPU WCET))
data Flow = Halt | Transfer Relation Int | Fork Int Int
type Program = Array Int Flow
type Build = StateT (Int, [(Int, Flow)]) (Either String)

require :: Bool -> String -> Either String ()
require yes message = unless yes (Left ("LOCAL CERTIFICATE: " ++ message))
checked :: Either String a -> IO a
checked = either (ioError . userError) return
vector :: [a] -> Array Int a
vector xs = listArray (0, length xs - 1) xs

-- Compile the structured semantics to a finite control graph. A Fork has
-- exactly two obligations: the unchanged state and its complementary guard.
-- Rec always passes through its guard Transfer before another iteration;
-- the compiler cannot create a cycle consisting only of zero-count Forks.
compile :: IR.CFG (St (CPU WCET)) -> Either String (Int, Program)
compile graph = do
  (entry, (next, nodes)) <- runStateT (build graph 0) (1, [(0,Halt)])
  return (entry, array (0,next - 1) nodes)
  where
    reserve :: Build Int
    reserve = do (n, ns) <- get; put (n+1, ns); return n
    define n x = do (next, ns) <- get; put (next, (n,x):ns)
    emit x = do n <- reserve; define n x; return n
    build IR.EmptyGraph next = return next
    build (IR.Leaf r) next = emit (Transfer r next)
    build (IR.Seq a b) next = build b next >>= build a
    build (IR.Choice guard left right) next = do
      a <- build (IR.Seq (IR.Leaf guard) left) next
      b <- build right next
      emit (Fork a b)
    build (IR.Rec (IR.Leaf guard) body) next = do
      loop <- reserve
      bodyEntry <- build body loop
      guardEntry <- emit (Transfer guard bodyEntry)
      define loop (Fork guardEntry next)
      return loop
    build _ _ = State.lift (Left "LOCAL CERTIFICATE UNKNOWN: recursive procedures or concurrent CFG")

prepare :: TimingModel -> String -> IO (Program, LocalAnnotation (CPU WCET))
prepare model source = do
  (cpu, relations) <- prepareAnalysis source
  (_, _, _, graph, initialState, _, _) <- defaultCFGBounded 10000 Nothing cpu relations
  (location, program) <- checked (compile graph)
  node <- checked $ maybe (Left "LOCAL CERTIFICATE: missing initial state") Right
    (Map.lookup (ipoint (labelSt initialState)) (invs initialState))
  normalized <- checked (normalizeStateFor model node)
  return (program, LocalAnnotation location (labelSt initialState) normalized)

-- A local successor includes its actual machine edge and conservative charge.
-- Control-only obligations have no machine counter and zero charge.
type Successor = (LocalAnnotation (CPU WCET), Maybe (Integer,Integer), Integer)
successors :: TimingModel -> Program -> LocalAnnotation (CPU WCET) -> IO [Maybe Successor]
successors model program annotation@LocalAnnotation{annotationLocation,annotationLabel,annotationState} = do
  checked $ require (inRange (bounds program) annotationLocation) "unknown control location"
  normalized <- checked (normalizeStateFor model annotationState)
  checked $ require (sameEvidence normalized annotationState) "noncanonical annotation state"
  live <- checked (materializeStateFor model normalized)
  let s = St { labelSt = annotationLabel,
               invs = Map.singleton (ipoint annotationLabel) live,
               edges = Map.empty, activeSt = active (value live) }
      at location label node = do
        n <- checked (normalizeStateFor model node)
        return (LocalAnnotation location label n)
  case program ! annotationLocation of
    Halt -> do
      checked $ require (exit annotationLabel && ipoint annotationLabel == -1 &&
                         null (contexts live)) "unfinished execution at terminal control location"
      return []
    Fork yes no -> do
      let core = multi (value live) Map.! snd (active (value live))
      case getReg (registers core) CPSR of
        CtrVal _ -> return ()
        _ -> checked (Left "LOCAL CERTIFICATE UNKNOWN: complementary guard lacks comparison")
      other <- compl s
      b <- checked $ maybe (Left "LOCAL CERTIFICATE: missing complementary state") Right
        (Map.lookup (ipoint annotationLabel) (invs other))
      left <- at yes annotationLabel live
      right <- at no annotationLabel b
      return [Just (left,Nothing,0), Just (right,Nothing,0)]
    Transfer relation next -> do
      checked $ require (ipoint (source relation) == ipoint annotationLabel)
        "annotation source disagrees with program"
      results <- transfFrontierAlternativesBounded 256 relation s
      forM results $ \result ->
       if infeasibleNode (frontierLive result) then return Nothing else do
        let actual = frontierRelation result
            pair = (ipoint (source actual), ipoint (sink actual))
        nextAnnotation <- at next (sink actual) (frontierLive result)
        return (Just (nextAnnotation, Just pair, toInteger (frontierCharge result)))

annotationKey :: LocalAnnotation (CPU WCET) -> DataKey
annotationKey a = encode (annotationLocation a, annotationLabel a, annotationState a)

-- Inferred rather than exposed: a complete canonical encoding is an exact
-- key for collecting union. No coarse Eq CPU or maximum-cost ordering enters.
type DataKey = Data.ByteString.Lazy.ByteString

-- | Kleene worklist over a collecting domain. Each new alternative is joined
-- into its location/context set by union and processed once. Counts do not
-- participate in discovery or stabilization. The budget limits discovery;
-- exhausted discovery yields Unknown instead of a partial certificate.
produceLocalCertificate :: Int -> String -> IO (LocalCertificate (CPU WCET))
produceLocalCertificate limit source = do
  (evidence,graph) <- discoverInvariantEvidence limit source
  witness <- checked (produceCountCertificate graph)
  let anns = invariantAnnotations evidence
      entry = invariantEntry evidence
      pairs = invariantCountEdges evidence
  layout <- checked (makeFlowLayout (ipoint (annotationLabel (anns ! entry))) pairs)
  return LocalCertificate { localEntry = entry, localAnnotations = anns,
    localCoverage = invariantCoverage evidence, localCountEdges = pairs,
    localCounts = witness, localFlowLayout = layout }

-- No count producer is called at this boundary. A closed architectural
-- invariant can be available even when a finite traversal bound is unknown.
produceInvariantEvidence :: Int -> String -> IO (InvariantEvidence (CPU WCET))
produceInvariantEvidence limit source = fst <$> discoverInvariantEvidence limit source

discoverInvariantEvidence :: Int -> String -> IO (InvariantEvidence (CPU WCET), CountGraph)
discoverInvariantEvidence limit source = do
  checked $ require (limit > 0) "producer budget must be positive"
  model <- configuredTimingModel
  (program, initial) <- prepare model source
  (annotations, rawCoverage) <- discover model program (Map.singleton (annotationKey initial) 0)
    (IntMap.singleton 0 initial) IntMap.empty (Seq.singleton 0) 1 0
  let anns = vector (IntMap.elems annotations)
      raw = IntMap.elems rawCoverage
      pairs = List.sort (List.nub [p | outcomes <- raw, Just (_,Just p,_) <- outcomes])
      dimensions = Map.fromList (zip pairs [0..])
      convert (target,pair,cost) = LocalArc target (fmap (dimensions Map.!) pair) cost
      coverage = vector (map (map (fmap convert)) raw)
      graph = countGraph program 0 anns coverage (length pairs)
  return (InvariantEvidence 0 anns coverage (vector pairs),graph)
  where
    discover model program seen annotations coverage queue next used = case Seq.viewl queue of
      Seq.EmptyL -> return (annotations, coverage)
      index Seq.:< pending -> do
        checked $ require (used < limit) "INVARIANT UNKNOWN: producer fixed-point budget exhausted"
        outputs <- successors model program (annotations IntMap.! index)
        (seen', annotations', pending', next', links) <- foldM add
          (seen,annotations,pending,next,[]) outputs
        discover model program seen' annotations' (IntMap.insert index (reverse links) coverage)
          pending' next' (used + 1)
    add (seen,annotations,queue,next,links) Nothing =
      return (seen,annotations,queue,next,Nothing:links)
    add (seen,annotations,queue,next,links) (Just (a,pair,cost)) =
      let key = annotationKey a in case Map.lookup key seen of
        Just index -> return (seen,annotations,queue,next,Just (index,pair,cost):links)
        Nothing -> return (Map.insert key next seen,IntMap.insert next a annotations,
          queue Seq.|> next,next+1,Just (next,pair,cost):links)

countGraph :: Program -> Int -> Array Int (LocalAnnotation (CPU WCET))
           -> Array Int [Maybe LocalArc] -> Int -> CountGraph
countGraph program entry annotations coverage dimensions = CountGraph
  { countNodes = length (elems annotations), countDimensions = dimensions,
    countEntries = [entry], countExits = [i | (i,a) <- assocs annotations,
                                        isHalt (program ! annotationLocation a)],
    countTransitions = vector [CountEdge i (arcTarget a) (arcCounter a)
                             | (i, outputs) <- assocs coverage, Just a <- outputs] }
  where isHalt Halt = True; isHalt _ = False

-- | Read-only local closure. Each independently reconstructed obligation is
-- evaluated exactly once. Coverage references select a supplied upper state;
-- their correctness is established by the domain inclusion check itself.
checkLocalCertificate :: String -> LocalCertificate (CPU WCET)
                      -> IO (Either String (EdgeCount, TimingEvidence, LocalCheckStats))
checkLocalCertificate source certificate = do
  result <- checkLocalCertificateWithGraph source certificate
  return (fmap (\(_,capacities,timing,stats) -> (capacities,timing,stats)) result)

-- Expose the independently checked obligation graph without repeating local
-- machine transfers when a second, extracted component checker is requested.
checkLocalCertificateWithGraph :: String -> LocalCertificate (CPU WCET)
  -> IO (Either String (CountGraph, EdgeCount, TimingEvidence, LocalCheckStats))
checkLocalCertificateWithGraph source certificate = catch (checkLocal source certificate) failed
  where failed :: SomeException -> IO (Either String (CountGraph, EdgeCount, TimingEvidence, LocalCheckStats))
        failed err = return (Left (displayException err))

checkLocal :: String -> LocalCertificate (CPU WCET)
           -> IO (Either String (CountGraph, EdgeCount, TimingEvidence, LocalCheckStats))
checkLocal source certificate = do
  (graph,stats) <- checkInvariantEvidence source (invariantEvidence certificate) >>= checked
  countStats <- checked (checkCountCertificate graph (localCounts certificate))
  (capacities,timing) <- checked (localSummary certificate)
  return (Right (graph,capacities,timing,
    stats {checkedCounterInequalities = checkedCountScalars countStats}))

checkInvariantEvidence :: String -> InvariantEvidence (CPU WCET)
                       -> IO (Either String (CountGraph, LocalCheckStats))
checkInvariantEvidence source evidence = catch (checkInvariant source evidence) failed
  where failed :: SomeException -> IO (Either String (CountGraph, LocalCheckStats))
        failed err = return (Left (displayException err))

checkInvariant :: String -> InvariantEvidence (CPU WCET)
               -> IO (Either String (CountGraph, LocalCheckStats))
checkInvariant source evidence = do
  model <- configuredTimingModel
  (program, initial) <- prepare model source
  let annotations = invariantAnnotations evidence
      coverage = invariantCoverage evidence
      dimensions = invariantCountEdges evidence
      nodeLimits = bounds annotations
      dimLimits = bounds dimensions
      entry = invariantEntry evidence
  checked $ do
    require (fst nodeLimits == 0 && snd nodeLimits >= 0 && snd nodeLimits < maxBound)
      "annotation identifiers are not dense"
    require (bounds coverage == nodeLimits) "coverage does not match annotations"
    require (fst dimLimits == 0 && snd dimLimits >= 0 && snd dimLimits < maxBound)
      "counter identifiers are not dense or no machine transitions"
    require (inRange nodeLimits entry) "invalid entry coverage reference"
    require (and (zipWith (<) (elems dimensions) (drop 1 (elems dimensions))))
      "machine edge identities are not strictly ordered"
    forM_ (elems annotations) $ \a -> require
      (inRange (bounds program) (annotationLocation a)) "unknown annotation location"
    require (annotationLocation initial == annotationLocation (annotations ! entry) &&
             sameEvidence (annotationLabel initial) (annotationLabel (annotations ! entry)) &&
             stateIncludedFor model (annotationState initial) (annotationState (annotations ! entry)))
      "initial state is not covered"
  measurements <- forM (assocs annotations) $ \(i,a) -> do
    outputs <- successors model program a
    let supplied = coverage ! i
    checked $ require (length outputs == length supplied) "missing or extra outgoing obligation"
    forM_ (zip outputs supplied) $ \pair -> case pair of
      (Nothing,Nothing) -> return ()
      (Nothing,Just _) -> checked (Left "LOCAL CERTIFICATE: infeasible obligation has a successor")
      (Just _,Nothing) -> checked (Left "LOCAL CERTIFICATE: feasible successor was omitted")
      (Just (next,edge,cost),Just arc) -> checked $ do
        require (inRange nodeLimits (arcTarget arc)) "invalid coverage reference"
        let upper = annotations ! arcTarget arc
        require (annotationLocation next == annotationLocation upper &&
                 sameEvidence (annotationLabel next) (annotationLabel upper))
          "coverage reference changes control location or calling continuation"
        require (stateIncludedFor model (annotationState next) (annotationState upper))
          "successor is not included in supplied invariant"
        require (arcCharge arc >= cost && arcCharge arc >= 0) "understated timing charge"
        case (edge,arcCounter arc) of
          (Nothing,Nothing) -> require (arcCharge arc == 0) "control-only edge has a timing charge"
          (Just actual,Just dimension) -> do
            require (inRange dimLimits dimension) "invalid counter reference"
            require (dimensions ! dimension == actual) "counter identifies a different machine edge"
          _ -> Left "LOCAL CERTIFICATE: missing or invented traversal increment"
    let transfers = case program ! annotationLocation a of Transfer _ _ -> 1; _ -> 0
    return (length outputs,transfers)
  let graph = countGraph program entry annotations coverage (length (elems dimensions))
  -- Every declared dimension must occur; absence is not evidence of zero.
  let used = accumArray (||) False dimLimits
        [(d,True) | outputs <- elems coverage, Just a <- outputs, Just d <- [arcCounter a]]
  checked $ require (and (elems used)) "unused machine counter"
  let stats = LocalCheckStats (length (elems annotations)) (sum (map fst measurements))
                (sum (map snd measurements)) 0 0
  return (Right (graph,stats))

-- Reconstruct both maps from independently checked local evidence; a separate
-- client-supplied cost/capacity map is never authoritative.
localSummary :: LocalCertificate (CPU WCET) -> Either String (EdgeCount, TimingEvidence)
localSummary certificate = do
  let dimensions = localCountEdges certificate
      limits = bounds dimensions
      upper = countUpperBounds (localCounts certificate)
      annotations = localAnnotations certificate
  require (bounds upper == limits) "counter bound dimensions disagree"
  let charges = localCostVector certificate
      fits n = n >= 0 && n <= toInteger (maxBound :: Int)
  require (all fits (elems upper ++ elems charges)) "cost/capacity outside supported LP range"
  let capacities = Map.fromDistinctAscList
        [(edge,TopL (fromInteger (upper ! i))) | (i,edge) <- assocs dimensions]
      timing = TimingEvidence (ipoint (annotationLabel (annotations ! localEntry certificate)))
        (Map.fromDistinctAscList [(edge,fromInteger (charges ! i)) | (i,edge) <- assocs dimensions])
  return (capacities,timing)

-- Called only after local obligations and counter dimensions have been checked.
localCostVector :: LocalCertificate b -> Array Int Integer
localCostVector certificate = accumArray max 0 (bounds (localCountEdges certificate))
  [(dimension,arcCharge arc) | outputs <- elems (localCoverage certificate),
    Just arc <- outputs, Just dimension <- [arcCounter arc]]
