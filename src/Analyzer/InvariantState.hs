{-# LANGUAGE NamedFieldPuns #-}
-- | A quotient of instruction-boundary states by clock translation and
-- order-preserving occurrence renaming. Values, caches, pending tasks and
-- pipeline slots are retained. LR admits every common integer clock shift;
-- the optional TDM comparator retains its two-cycle phase.
module Analyzer.InvariantState
  ( normalizeState, materializeState, stateIncluded,
    normalizeStateFor, materializeStateFor, stateIncludedFor, mapTaskState ) where

import Control.Monad (unless)
import qualified Data.Array as Array
import Data.Foldable (toList)
import qualified Data.Map.Strict as Map
import qualified Data.List as List
import qualified Data.Sequence as Seq
import qualified Data.Vec as Vec
import Data.Maybe (catMaybes)
import Arm.CPU
import Arm.Pipeline
import Arm.Register (registersIncluded, canonicalRegisters, canonicalStubs)
import Arm.Memory (Memory(..), SharedMemory(..), DataMem(..),
                   sharedMemoryIncluded, canonicalSharedMemory)
import Analyzer.Certificate
import Analyzer.Lattice
import Analyzer.LRU (L1Box(..), L2Box(..), CacheLevel(..), cacheSize)
import Analyzer.PipelineModel (WCET(..), pipelineTask)
import Analyzer.Serializer (sameEvidence)
import Analyzer.Stack (stackToList)
import Analyzer.TimingModel (TimingModel(..), clockPeriod)

require :: Bool -> String -> Either String ()
require p message = unless p (Left ("INVARIANT UNKNOWN: " ++ message))

integerClock :: Double -> Either String Integer
integerClock x = do
  require (not (isNaN x || isInfinite x)) "nonfinite relative clock"
  let (n, f) = properFraction x :: (Integer, Double)
  require (f == 0) "nonintegral relative clock"
  return n

exactClock :: Integer -> Either String Double
exactClock n = do
  let x = fromInteger n
  require (not (isInfinite x) && toRational x == fromInteger n)
    "relative clock cannot be represented exactly"
  return x

intClock :: Integer -> Either String Int
intClock n = do
  require (n >= toInteger (minBound :: Int) && n <= toInteger (maxBound :: Int))
    "relative clock outside Int range"
  return (fromInteger n)

mapTaskState :: (Task -> Task) -> TaskState -> TaskState
mapTaskState f state = case state of
  Ready t -> Ready (f t)
  Fetched t s -> Fetched (f t) s
  Decoded t s -> Decoded (f t) s
  Stalled r t s -> Stalled r (f t) s
  Executed t s -> Executed (f t) s
  Done t -> Done (f t)

component :: String -> Either String a -> Either String a
component name = either (Left . (("INVARIANT UNKNOWN: " ++ name ++ ": ") ++)) Right

-- Generic value containers may have other bounds. Local machine invariants
-- use the loader's fixed word memory and cache capacities. Admission is
-- required even for an annotation with no incoming coverage obligation.
canonicalShared :: SharedMemory -> Either String SharedMemory
canonicalShared memory = do
  let DataMem cells = datam memory
      DataMem modelCells = bottom
      validAddress address = address `mod` 4 == 0 &&
        Array.inRange (Array.bounds cells) (address `div` 4)
  require (Array.bounds cells == Array.bounds modelCells)
    "data-memory bounds differ from the machine model"
  require (all (validAddress . fst) (stackToList (stack memory)))
    "saved stack address is not a modeled word"
  component "shared memory" (canonicalSharedMemory memory)

canonicalInstructions :: Memory -> Either String Memory
canonicalInstructions memory = do
  let main = must memory
      mainBounds = Array.bounds main
      L1Box l1 = mustL1 memory
      L2Box l2 = mustL2 memory
      cache level entries = do
        require (Seq.length entries == cacheSize level)
          "instruction-cache capacity differs from the machine model"
        let lines = concat (toList entries)
        require (all (Array.inRange mainBounds . fst) lines)
          "cached address lies outside instruction memory"
        -- Address indexing is bounded by the declared memory. This checks
        -- uniqueness in one traversal, without a quadratic pair search.
        let counts = Array.accumArray (+) (0 :: Integer) mainBounds
              [(address,1) | (address,_) <- lines]
        require (all (<= 1) (Array.elems counts))
          "instruction-cache address has multiple ages"
        -- Source loading writes main before execution; admitted instructions
        -- only read this memory. The generic writeMemInstrWord API can create
        -- dirty entries and is outside this local checking mode.
        require (all (\(address,opcode) -> main Array.! address == opcode) lines)
          "cached instruction differs from instruction memory"
  require (mainBounds == Array.bounds (must (bottom :: Memory)))
    "instruction-memory bounds differ from the machine model"
  cache L1 l1
  cache L2 l2
  return memory

canonicalTask :: Task -> Either String Task
canonicalTask task = do
  registers <- component "task registers" (canonicalRegisters (taskRegisters task))
  shared <- canonicalShared (taskShared task)
  memory <- canonicalInstructions (taskMemory task)
  return task {taskRegisters = registers, taskShared = shared, taskMemory = memory}

canonicalTaskState :: TaskState -> Either String TaskState
canonicalTaskState state = case state of
  Ready task -> Ready <$> canonicalTask task
  Fetched task stubs -> buffered Fetched task stubs
  Decoded task stubs -> buffered Decoded task stubs
  Stalled reason task stubs -> buffered (Stalled reason) task stubs
  Executed task stubs -> buffered Executed task stubs
  Done task -> Done <$> canonicalTask task
  where
    buffered constructor task stubs = constructor <$> canonicalTask task
      <*> component "pipeline operands" (canonicalStubs stubs)

canonicalPipeline :: PState WCET -> Either String (PState WCET)
canonicalPipeline p = do
  registers <- component "pipeline registers" (canonicalRegisters (regfile p))
  memory <- canonicalInstructions (mem p)
  shared <- canonicalShared (shared p)
  let Coord slots = coords p
  tasks <- mapM (\a -> do
    state <- canonicalTaskState (task a)
    return a {task = state}) (Vec.toList slots)
  case tasks of
    [a,b,c] -> return p {regfile = registers, mem = memory, shared = shared,
                         coords = Coord (a Vec.:. b Vec.:. c Vec.:. ())}
    _ -> Left "INVARIANT UNKNOWN: invalid pipeline width"

clockValues :: PState WCET -> Either String [Integer]
clockValues p = do
  let Coord slots = coords p
  doubles <- mapM integerClock (busytime p : concatMap
    (\a -> catMaybes [arrival (property a), finish (property a)]) (Vec.toList slots))
  return (toInteger (simtime p) : doubles)

translate :: Integer -> PState WCET -> Either String (PState WCET)
translate delta p = do
  tick <- intClock (toInteger (simtime p) + delta)
  bus <- integerClock (busytime p) >>= exactClock . (+ delta)
  let Coord slots = coords p
      clock = traverse (\x -> integerClock x >>= exactClock . (+ delta))
  shifted <- mapM (\a -> do
    let w = property a
    a' <- clock (arrival w)
    f' <- clock (finish w)
    return a { property = w { arrival = a', finish = f' } }) (Vec.toList slots)
  case shifted of
    [a,b,c] -> return p { simtime = tick, busytime = bus,
                         coords = Coord (a Vec.:. b Vec.:. c Vec.:. ()) }
    _ -> Left "INVARIANT UNKNOWN: invalid pipeline width"

renameOccurrences :: PState WCET -> Either String (PState WCET)
renameOccurrences p = do
  let Coord slots = coords p
      occurrences = catMaybes (map (taskOccurrence . pipelineTask . task) (Vec.toList slots))
                    ++ map fst (targets p)
      serials = List.sort (List.nub (map occurrenceSerial occurrences))
      names = Map.fromList (zip serials [0..])
      rename o = o { occurrenceSerial = names Map.! occurrenceSerial o }
  require (length (take 4 (targets p)) <= 3 &&
           length (List.nub (map fst (targets p))) == length (targets p))
    "target table exceeds the three live pipeline slots or repeats an occurrence"
  require (nextIssue p >= 0 && all (\s -> s >= 0 && s < nextIssue p) serials)
    "occurrence does not precede the next issue"
  require (all (\s -> length (List.nub [occurrenceAddress o | o <- occurrences,
                                occurrenceSerial o == s]) == 1) serials)
    "one occurrence serial names different instructions"
  return p { nextIssue = toInteger (length serials),
             targets = map (\(o,pc) -> (rename o,pc)) (targets p),
             coords = Coord (Vec.map (\a -> a {task = mapTaskState
               (\t -> t {taskOccurrence = fmap rename (taskOccurrence t)}) (task a)}) slots) }

-- Statistics have no transfer/timing meaning. They are written only by
-- timeToContext and read only for presentation; removing them is projection.
-- Legacy wrappers retain the conservative period-two quotient, safe in both
-- modes. Production uses the explicit model APIs below; old TDM callers must
-- not silently acquire the coarser, phase-independent LR quotient.
normalizeState :: Node (CPU WCET) -> Either String (Node (CPU WCET))
normalizeState = normalizeStateFor TDMComparator

normalizeStateFor :: TimingModel -> Node (CPU WCET) -> Either String (Node (CPU WCET))
normalizeStateFor model node = do
  require (not (infeasibleNode node)) "infeasible annotation"
  cpu' <- case value node of
    BottomCPU -> Left "INVARIANT UNKNOWN: unreachable annotation has no live transfers"
    cpu -> do
      require (Map.keys (multi cpu) == [snd (active cpu)] && not (parallel cpu))
        "local checking requires one sequential active core"
      shared <- canonicalShared (memory cpu)
      cores <- mapM (\core -> case pipeline core of
        [p] -> do
          registers <- component "core registers" (canonicalRegisters (registers core))
          memory <- canonicalInstructions (instrMem core)
          admitted <- canonicalPipeline p
          _ <- clockValues admitted
          let period = clockPeriod model
          p' <- translate (negate (toInteger (simtime admitted) `div` period * period)) admitted
          p'' <- renameOccurrences p'
          return core { registers = registers, instrMem = memory,
                        pipeline = [p'' {busyPeriods = (0,0)}] }
        _ -> Left "INVARIANT UNKNOWN: each collecting alternative needs one live pipeline") (multi cpu)
      return cpu { memory = shared, multi = cores, stable = False, context = contexts node }
  return node { value = cpu', stableFixpoint = False, stableValue = [],
                stableLoop = False, insideLoop = No, redirect = Nothing }

-- Reconstruct a nonnegative representative of the same quotient class.
-- Clocks stored in certificates may be negative ages; execution never sees
-- them. The common shift preserves phase, order, differences and max/add.
materializeState :: Node (CPU WCET) -> Either String (Node (CPU WCET))
materializeState = materializeStateFor TDMComparator

materializeStateFor :: TimingModel -> Node (CPU WCET) -> Either String (Node (CPU WCET))
materializeStateFor model node = do
  canonical <- normalizeStateFor model node
  let cpu = value canonical
  cores <- mapM (\core -> case pipeline core of
    [p] -> do
      clocks <- clockValues p
      let need = max 0 (negate (minimum clocks))
          period = clockPeriod model
          offset = ((need + period - 1) `div` period) * period
      p' <- translate offset p
      return core { pipeline = [p'] }
    _ -> Left "INVARIANT UNKNOWN: invalid representative") (multi cpu)
  return canonical { value = cpu { multi = cores } }

-- Product coverage is deliberately conservative: only architectural value
-- components use interval inclusion. Scheduling, cache and provenance fields
-- retain exact identity. Thus no maximum-cost or heuristic state selection is
-- used to discharge an obligation.
stateIncluded :: Node (CPU WCET) -> Node (CPU WCET) -> Bool
stateIncluded = stateIncludedFor TDMComparator

stateIncludedFor :: TimingModel -> Node (CPU WCET) -> Node (CPU WCET) -> Bool
stateIncludedFor model a b = case (normalizeStateFor model a, normalizeStateFor model b) of
  (Right x, Right y) ->
    sameEvidence (contexts x) (contexts y) && cpuIncluded (value x) (value y)
  _ -> False
  where
    cpuIncluded x y = active x == active y && parallel x == parallel y &&
      Map.keys (multi x) == Map.keys (multi y) &&
      sharedMemoryIncluded (memory x) (memory y) &&
      and (zipWith coreIncluded (Map.elems (multi x)) (Map.elems (multi y)))
    coreIncluded x y = coreId x == coreId y && sameEvidence (instrMem x) (instrMem y) &&
      registersIncluded (registers x) (registers y) && case (pipeline x,pipeline y) of
        ([p],[q]) -> pipelineIncluded p q
        _ -> False
    pipelineIncluded p q =
      registersIncluded (regfile p) (regfile q) &&
      sharedMemoryIncluded (shared p) (shared q) &&
      let Coord ps = coords p; Coord qs = coords q
          erase s = s { regfile = bottom, shared = bottom,
            coords = let Coord xs = coords s in Coord (Vec.map (\a -> a {task = mapTaskState
              (\t -> t { taskRegisters = bottom, taskShared = bottom }) (task a)}) xs) }
      in sameEvidence (erase p) (erase q) && and (zipWith taskIncluded (Vec.toList ps) (Vec.toList qs))
    taskIncluded x y =
      let p = pipelineTask (task x); q = pipelineTask (task y)
      in registersIncluded (taskRegisters p) (taskRegisters q) &&
         sharedMemoryIncluded (taskShared p) (taskShared q)
