module InvariantStateTests (runInvariantStateTests) where

import Control.Exception (SomeException, bracket, displayException, try)
import Control.Monad (forM_, unless)
import qualified Data.Array as Array
import Data.IORef (readIORef, writeIORef)
import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map
import qualified Data.Sequence as Seq
import qualified Data.Vec as Vec
import System.Directory (createDirectory, getTemporaryDirectory, removeFile,
                         removePathForcibly, withCurrentDirectory)
import System.IO (hClose, openTempFile)
import System.Timeout (timeout)

import Analyzer.Analysis (prepareAnalysis, defaultCFG)
import Analyzer.ARM5StagePipeline ()
import Analyzer.Certificate
import Analyzer.Interpreter (transfFrontier, transfFrontierBounded,
  transfFrontierAlternativesBounded, FrontierTransfer(..))
import Analyzer.InvariantState
import qualified Analyzer.IR as IR
import Analyzer.Label
import Analyzer.Lattice (Lattice(bottom))
import Analyzer.LRU (LRUCache(bottomLRU), L1Box(..), L2Box(..), OpCode(..))
import Analyzer.PipelineModel (WCET(..), lrServerOff, configuredTimingModel, pipelineTask)
import Analyzer.TimingModel (TimingModel, defaultTimingModel, isTDM)
import Analyzer.Semantics
import Analyzer.Serializer (sameEvidence)
import Analyzer.Stack (listToStack)
import Analyzer.ValueAbstraction (Control(..), Value(..))
import Arm.CPU
import Arm.Memory (DataMem(..), Memory(..), SharedMemory(..))
import Arm.Pipeline
import Arm.Register (setReg)
import Arm.RegisterName

type State = Node (CPU WCET)
type Relation = Rel (St (CPU WCET))

check :: String -> Bool -> IO ()
check label condition = unless condition (fail ("invariant state regression: " ++ label))

checked :: Either String a -> IO a
checked = either fail pure

sourceText :: String
sourceText = unlines
  ["\t.text", "\t.align 2", "\t.global main", "\t.type main, %function", "main:"
  ,"\tmov ip, sp", "\tstmfd sp!, {fp, ip, lr, pc}", "\tsub fp, ip, #4"
  ,"\tsub sp, sp, #4", "\tmov r0, #1", "\tmov r1, #2", "\tadd r2, r0, r1"
  ,"\tadd r3, r2, #1", "\tadd r4, r3, #1", "\tadd r5, r4, #1"
  ,"\tsub sp, fp, #12", "\tldmfd sp, {fp, sp, pc}", "\t.size main, .-main"]

mapPipeline :: (PState WCET -> PState WCET) -> State -> State
mapPipeline f = mapCore (\core -> core {pipeline = map f (pipeline core)})

mapCore :: (Core WCET -> Core WCET) -> State -> State
mapCore f node = node {value = cpuState {multi = Map.map f (multi cpuState)}}
  where
    cpuState = value node

mapTasks :: (Task -> Task) -> State -> State
mapTasks f = mapPipeline $ \p -> let Coord slots = coords p in p
  {coords = Coord (Vec.map (\a -> a {task = mapTaskState f (task a)}) slots)}

onlyPipeline :: State -> PState WCET
onlyPipeline node = case pipeline (multi cpuState Map.! snd (active cpuState)) of
  [p] -> p
  _ -> error "invariant state fixture has no unique pipeline"
  where cpuState = value node

-- An independent change of representative. Do not call the implementation's
-- normalization or materialization to manufacture this metamorphic input.
shiftClock :: Int -> State -> State
shiftClock delta = mapPipeline $ \p ->
  let Coord slots = coords p
      shiftProperty w = w { arrival = fmap (+ fromIntegral delta) (arrival w),
                            finish = fmap (+ fromIntegral delta) (finish w) }
  in p { simtime = simtime p + delta, busytime = busytime p + fromIntegral delta,
         coords = Coord (Vec.map (\a -> a { property = shiftProperty (property a) }) slots) }

renameSerials :: State -> State
renameSerials = mapPipeline $ \p ->
  let rename o = o { occurrenceSerial = 3 * occurrenceSerial o + 17 }
      Coord slots = coords p
  in p { nextIssue = 3 * nextIssue p + 17,
         targets = [(rename o,target) | (o,target) <- targets p],
         coords = Coord (Vec.map (\a -> a { task = mapTaskState
           (\t -> t { taskOccurrence = fmap rename (taskOccurrence t) }) (task a) }) slots) }

transfer :: Relation -> State -> IO (FrontierTransfer WCET)
transfer relation node = transfFrontier relation St
  { labelSt = source relation,
    invs = Map.singleton (ipoint (source relation)) node,
    edges = Map.empty, activeSt = active (value node) }

boundaries :: IO [(Relation,State)]
boundaries = do
  (initialCPU,relations) <- prepareAnalysis sourceText
  (_,_,_,graph,start,_,_) <- defaultCFG Nothing initialCPU relations
  let first = invs start Map.! ipoint (labelSt start)
      walk [] _ = pure []
      walk (r:rs) node = do
        result <- transfer r node
        rest <- walk rs (frontierLive result)
        pure ((r,node):rest)
  walk (IR.toList graph) first

checkRepresentative :: TimingModel -> (Relation,State) -> IO ()
checkRepresentative model (relation,node) = do
  let normalizeState = normalizeStateFor model
      materializeState = materializeStateFor model
      stateIncluded = stateIncludedFor model
  normalized <- checked (normalizeState node)
  representative <- checked (materializeState normalized)
  again <- checked (normalizeState representative)
  check "normalize(materialize(normalize(s))) changed the state"
    (sameEvidence normalized again)
  original <- transfer relation node
  restored <- transfer relation representative
  originalEnd <- checked (normalizeState (frontierLive original))
  restoredEnd <- checked (normalizeState (frontierLive restored))
  check "materialization changed local transfer charge"
    (frontierCharge original == frontierCharge restored)
  check "materialization changed the completed local successor"
    (sameEvidence originalEnd restoredEnd)
  forM_ (if isTDM model then [2,18] else [1,2,17,18]) $ \periodShift -> do
    let shifted = shiftClock periodShift node
    shiftedNormal <- checked (normalizeState shifted)
    check "translation by a TDM period changed normalized state"
      (sameEvidence normalized shiftedNormal)
    result <- transfer relation shifted
    endpoint <- checked (normalizeState (frontierLive result))
    check "translation by a TDM period changed local transfer charge"
      (frontierCharge original == frontierCharge result)
    check "translation by a TDM period changed the local successor"
      (sameEvidence originalEnd endpoint)
  let renamed = renameSerials node
  renamedNormal <- checked (normalizeState renamed)
  check "order-preserving serial renaming changed normalized state"
    (sameEvidence normalized renamedNormal)
  renamedResult <- transfer relation renamed
  renamedEnd <- checked (normalizeState (frontierLive renamedResult))
  check "order-preserving serial renaming changed local transfer charge"
    (frontierCharge original == frontierCharge renamedResult)
  check "order-preserving serial renaming changed local successor"
    (sameEvidence originalEnd renamedEnd)
  oppositePhase <- checked (normalizeState (shiftClock 1 node))
  check "normalization used the wrong service clock equivalence"
    (if isTDM model
       then not (sameEvidence normalized oppositePhase) && not (stateIncluded node (shiftClock 1 node))
       else sameEvidence normalized oppositePhase && stateIncluded node (shiftClock 1 node))

-- Legacy callers did not supply their selected service. Their former
-- two-phase quotient remains conservative for either mode; only the explicit
-- LR operations may remove an odd common clock shift.
testLegacyPhaseWrappers :: State -> IO ()
testLegacyPhaseWrappers node = do
  let shifted = shiftClock 1 node
  legacy <- checked (normalizeState node)
  legacyShifted <- checked (normalizeState shifted)
  check "legacy normalization erased opposite TDM phases"
    (not (sameEvidence legacy legacyShifted))
  check "legacy inclusion covered an opposite TDM phase"
    (not (stateIncluded node shifted) && not (stateIncluded shifted node))
  restored <- checked (materializeState legacy)
  restoredShifted <- checked (materializeState legacyShifted)
  check "legacy materialization erased opposite TDM phases"
    (simtime (onlyPipeline restored) `mod` 2 /=
      simtime (onlyPipeline restoredShifted) `mod` 2)
  lr <- checked (normalizeStateFor defaultTimingModel node)
  lrShifted <- checked (normalizeStateFor defaultTimingModel shifted)
  check "explicit LR normalization retained an unnecessary phase"
    (sameEvidence lr lrShifted && stateIncludedFor defaultTimingModel node shifted &&
     stateIncludedFor defaultTimingModel shifted node)

testRetainedState :: [(Relation,State)] -> IO ()
testRetainedState examples = do
  let pending node = let Coord slots = coords (onlyPipeline node)
                    in any isPending (Vec.toList slots)
      isPending a = case task a of Ready _ -> False; Done _ -> False; _ -> True
  node <- case [state | (_,state) <- examples, pending state] of
    x:_ -> pure x
    [] -> fail "invariant state fixture did not exercise pending instructions"
  let alteredTask = mapPipeline (\p ->
        let Coord slots = coords p
        in p { coords = Coord (Vec.map (\a -> if isPending a
              then a { task = mapTaskState (\t -> t {taskNextPc = taskNextPc t + 4}) (task a) }
              else a) slots) }) node
  check "state inclusion discarded a pending instruction result"
    (not (stateIncluded node alteredTask) && not (stateIncluded alteredTask node))
  let cpuState = value node
      clearCache core = core { instrMem = (instrMem core) {mustL1 = bottomLRU} }
      alteredCache = node {value = cpuState {multi = Map.map clearCache (multi cpuState)}}
  check "warm-cache fixture was unexpectedly cold"
    (not (sameEvidence (value node) (value alteredCache)))
  check "state inclusion discarded instruction-cache contents"
    (not (stateIncluded node alteredCache) && not (stateIncluded alteredCache node))
  let p = onlyPipeline node
      Coord slots = coords p
      live = [o | a <- Vec.toList slots, Just o <- [taskOccurrence (pipelineTask (task a))]]
  case live of
    [] -> fail "pending fixture has no instruction occurrences"
    _ -> do
      let invalid = mapPipeline (\s -> s {nextIssue = minimum (map occurrenceSerial live)}) node
      check "normalization accepted an unissued occurrence"
        (case normalizeState invalid of Left _ -> True; _ -> False)
  check "normalization accepted a nonfinite bus clock"
    (case normalizeState (mapPipeline (\p -> p {busytime = 0/0}) node) of Left _ -> True; _ -> False)
  let duplicateTargets = mapPipeline (\s -> s { targets =
        [(InstructionOccurrence 0 0,0),(InstructionOccurrence 0 0,0)] }) node
      excessTargets = mapPipeline (\s -> s {nextIssue = 4, targets =
        [(InstructionOccurrence 0 i,0) | i <- [0..3]]}) node
  forM_ [duplicateTargets,excessTargets] $ \invalid ->
    check "normalization accepted an unbounded or duplicated target table"
      (case normalizeState invalid of Left _ -> True; _ -> False)

testLocalBudget :: (Relation,State) -> IO ()
testLocalBudget (relation,node) = do
  let state = St { labelSt = source relation,
        invs = Map.singleton (ipoint (source relation)) node,
        edges = Map.empty, activeSt = active (value node) }
  exhausted <- try (transfFrontierBounded 1 relation state)
    :: IO (Either SomeException (FrontierTransfer WCET))
  check "local step exhaustion was mistaken for infeasibility or completion"
    (case exhausted of
       Left err -> "PIPELINE UNKNOWN: local transfer step budget exhausted" `isInfixOf` displayException err
       Right _ -> False)
  admitted <- transfFrontierBounded 256 relation state
  reference <- transfFrontier relation state
  check "local admission budget changed an admitted successor or charge"
    (sameEvidence (frontierLive admitted) (frontierLive reference) &&
     frontierCharge admitted == frontierCharge reference)

-- A grouped transfer spends one budget across all its instructions. The
-- bound sufficient for each component must not reset at their composition.
testGroupedBudget :: [(Relation,State)] -> IO ()
testGroupedBudget ((first@(Rel (_,Exec instruction,sourceState)),node):
                   (second@(Rel (destination,Exec following,_)),_):_) = do
  let initial = node
      grouped = Rel (destination,Cons instruction (Exec following),sourceState)
      run limit relation input = transfFrontierAlternativesBounded limit relation St
        {labelSt = source relation,
         invs = Map.singleton (ipoint (source relation)) input,
         edges = Map.empty, activeSt = active (value input)}
      attempt limit relation input = try (run limit relation input)
        :: IO (Either SomeException [FrontierTransfer WCET])
      minimumBudget relation input = search 1
        where
          search limit
            | limit > 256 = fail "grouped budget fixture did not complete"
            | otherwise = do
                result <- attempt limit relation input
                case result of
                  Right outcomes -> pure (limit,outcomes)
                  Left err
                    | "local transfer step budget exhausted" `isInfixOf` displayException err ->
                        search (limit + 1)
                    | otherwise -> fail (displayException err)
  check "grouped budget fixture has discontinuous source instructions"
    (ipoint (sink first) == ipoint (source second))
  (firstBudget,firstOutputs) <- minimumBudget first initial
  check "must-cache transfer introduced an internal timing split"
    (length firstOutputs == 1)
  followingBudgets <- mapM (minimumBudget second . frontierLive) firstOutputs
  let componentBudget = maximum (firstBudget : map fst followingBudgets)
  exhausted <- attempt componentBudget grouped initial
  check "grouped transfer reset its budget at an instruction boundary"
    (case exhausted of
       Left err -> "local transfer step budget exhausted" `isInfixOf` displayException err
       Right _ -> False)
  completed <- run 256 grouped initial
  check "grouped completion changed the number of continuations"
    (length completed == sum (map (length . snd) followingBudgets))
testGroupedBudget _ = fail "grouped budget fixture lacks two ordinary instruction edges"

setNumeric :: Value -> State -> State
setNumeric numeric node = node {value = cpuState {multi = Map.map changeCore (multi cpuState)}}
  where
    cpuState = value node
    changeFile file = setReg file R8 numeric
    changeCore core = core { registers = changeFile (registers core),
                             pipeline = map changePipeline (pipeline core) }
    changePipeline p = let Coord slots = coords p in p
      { regfile = changeFile (regfile p), coords = Coord (Vec.map (\a -> a
          {task = mapTaskState (\t -> t {taskRegisters = changeFile (taskRegisters t)}) (task a)}) slots) }

testNonleastNumeric :: (Relation,State) -> IO ()
testNonleastNumeric (relation,node) = do
  let narrow = setNumeric (RegVal (1,1)) node
      upper = setNumeric (RegVal (0,3)) node
  check "state inclusion requires byte-identical numeric intervals" (stateIncluded narrow upper)
  check "state inclusion reversed interval containment" (not (stateIncluded upper narrow))
  result <- transfer relation narrow
  upperResult <- transfer relation upper
  check "unused wider numeric input did not cover the local successor"
    (stateIncluded (frontierLive result) (frontierLive upperResult))

-- Every reachable annotation inherits the source-loaded instruction image:
-- initial coverage and edge coverage retain every image copy exactly. Test
-- this separately from admission, which validates each copy on its own.
testInstructionImageCoverage :: [(Relation,State)] -> IO ()
testInstructionImageCoverage examples = forM_ examples $ \(_,original) -> do
  node <- checked (normalizeState original)
  let core = multi (value node) Map.! snd (active (value node))
      p = onlyPipeline node
      Coord slots = coords p
      images = instrMem core : mem p :
        map (taskMemory . pipelineTask . task) (Vec.toList slots)
      cached memory address =
        let L1Box l1 = mustL1 memory
            L2Box l2 = mustL2 memory
        in any ((== address) . fst) (concat (foldr (:) [] l1 ++ foldr (:) [] l2))
      unused = [address | address <- reverse (Array.indices (must (instrMem core))),
                  all (\memory -> must memory Array.! address == BottomW &&
                                  not (cached memory address)) images]
      populated = [opcode | opcode@(OpCode _) <- Array.elems (must (instrMem core))]
  (address,opcode) <- case (unused,populated) of
    (address:_,opcode:_) -> pure (address,opcode)
    _ -> fail "instruction-image fixture lacks an uncached empty word or encoded instruction"
  let alterImage memory = memory {must = must memory Array.// [(address,opcode)]}
      alterTask index = mapPipeline $ \state -> let Coord entries = coords state in state
        {coords = Coord (Vec.fromList
          [if slot == index then entry {task = mapTaskState
             (\t -> t {taskMemory = alterImage (taskMemory t)}) (task entry)} else entry
          | (slot,entry) <- zip [0 :: Int ..] (Vec.toList entries)])}
      changes =
        [("core image",mapCore (\c -> c {instrMem = alterImage (instrMem c)})),
         ("endpoint image",mapPipeline (\s -> s {mem = alterImage (mem s)}))] ++
        [("task image " ++ show index,alterTask index) | index <- [0..2]]
  check "unchanged instruction images lost coverage" (stateIncluded original node)
  forM_ changes $ \(place,mutate) -> do
    changed <- checked (normalizeState (mutate node))
    check (place ++ ": individually valid image failed reflexive coverage")
      (stateIncluded changed changed)
    check (place ++ ": coverage permitted a different instruction image")
      (not (stateIncluded node changed) && not (stateIncluded changed node))

-- Exact identity of a resource does not establish membership in its domain.
-- Exercise every copy used by a resumed pipeline; checking only the core's
-- final architectural register file would leave pending tasks unvalidated.
testAdmission :: [(Relation,State)] -> IO ()
testAdmission examples = do
  node <- case [s | (_,s) <- examples, hasStubs s] of
    first:_ -> checked (normalizeState first)
    [] -> fail "admission fixture did not contain decoded or fetched operands"
  let invalidWord = RegVal (3,2)
      changeRegisters f =
        [("core register file",mapCore (\c -> c {registers = f (registers c)})),
         ("pipeline register file",mapPipeline (\p -> p {regfile = f (regfile p)})),
         ("task register files",mapTasks (\t -> t {taskRegisters = f (taskRegisters t)}))]
      changeShared f =
        [("CPU data memory",\s -> let c = value s in s {value = c {memory = f (memory c)}}),
         ("pipeline data memory",mapPipeline (\p -> p {shared = f (shared p)})),
         ("task data memories",mapTasks (\t -> t {taskShared = f (taskShared t)}))]
      changeInstructionMemory f =
        [("core instruction memory",mapCore (\c -> c {instrMem = f (instrMem c)})),
         ("pipeline instruction memory",mapPipeline (\p -> p {mem = f (mem p)})),
         ("task instruction memories",mapTasks (\t -> t {taskMemory = f (taskMemory t)}))]
      invalidCell memory = let DataMem cells = datam memory in memory
        {datam = DataMem (cells Array.// [(fst (Array.bounds cells),invalidWord)])}
      badBounds memory = memory {datam = DataMem (Array.listArray (100,100) [Bottom])}
      savedStack address memory = memory {stack = listToStack [(address memory,Bottom)]}
      cold memory = memory {mustL1 = bottomLRU, mustL2 = bottomLRU}
      cacheWith residents memory = let L1Box empty = bottomLRU in (cold memory)
        {mustL1 = L1Box (foldl (\entries (age,line) -> Seq.update age line entries) empty residents)}
      firstAddress = fst . Array.bounds . must
      firstResident memory = let address = firstAddress memory in (address,must memory Array.! address)
      oneResident memory = cacheWith [(0,[firstResident memory])] memory
      wrongOpcode memory = let (address,opcode) = firstResident memory
                               different = case opcode of OpCode word -> OpCode (word + 1); BottomW -> OpCode 0
                           in cacheWith [(0,[(address,different)])] memory
      rejectState label mutate = do
        let invalid = mutate node
        check (label ++ ": normalization admitted a malformed domain element")
          (case normalizeState invalid of Left _ -> True; _ -> False)
        check (label ++ ": malformed state claimed to cover itself")
          (not (stateIncluded invalid invalid))
  check "valid normalized fixture did not cover itself" (stateIncluded node node)
  forM_ (changeRegisters (\file -> setReg file R0 invalidWord) ++
         changeShared invalidCell ++ changeShared badBounds) $
    \(label,mutate) -> rejectState label mutate
  let badInstructionMemories =
        [("wrong L1 capacity",\memory -> memory {mustL1 = L1Box Seq.empty}),
         ("wrong L2 capacity",\memory -> memory {mustL2 = L2Box (Seq.singleton [])}),
         ("wrong main bounds",\memory -> memory {must = Array.listArray (1,1) [BottomW]}),
         ("out-of-range cache word address",\memory -> cacheWith
           [(0,[(snd (Array.bounds (must memory)) + 1,BottomW)])] memory),
         ("duplicate cache address at two ages",\memory -> cacheWith
           [(0,[firstResident memory]),(1,[firstResident memory])] memory),
         ("cached opcode disagrees with main",wrongOpcode)]
  forM_ badInstructionMemories $ \(reason,f) ->
    forM_ (changeInstructionMemory f) $ \(place,mutate) -> rejectState (reason ++ " in " ++ place) mutate
  forM_ [("unaligned stack byte address",savedStack (const 3)),
         ("stack address past data bounds",savedStack (\memory ->
           let DataMem cells = datam memory in 4 * (snd (Array.bounds cells) + 1)))] $
    \(reason,f) -> forM_ (changeShared f) $ \(place,mutate) -> rejectState (reason ++ " in " ++ place) mutate
  -- Model membership permits both cold and resident caches; it must not
  -- silently impose the producer's particular cache history or stack content.
  forM_ (changeInstructionMemory cold ++ changeInstructionMemory oneResident ++
         changeShared (savedStack (const 0)) ++
         changeShared (savedStack (\memory -> let DataMem cells = datam memory
                                             in 4 * snd (Array.bounds cells)))) $ \(place,mutate) -> do
    normalized <- checked (normalizeState (mutate node))
    check (place ++ ": valid cache or modeled stack word lost reflexive coverage")
      (stateIncluded normalized normalized)
  let malformedValues =
        [("comparison metadata in a word register",R0,CtrVal bottom),
         ("numeric status register",CPSR,RegVal (0,0)),
         ("unaligned load provenance",R0,MemVal ((0,0),[3])),
         ("undefined comparison mask bits",CPSR,CtrVal ((bottom :: Control) {control = 1})),
         ("CPSR projection key",CPSR,CtrVal ((bottom :: Control)
            {equal = Map.singleton CPSR (RegVal (0,0))})),
         ("PC projection key",CPSR,CtrVal ((bottom :: Control)
            {equal = Map.singleton PC (RegVal (0,0))})),
         ("nested comparison projection",CPSR,CtrVal ((bottom :: Control)
            {equal = Map.singleton R0 (CtrVal bottom)}))]
  forM_ malformedValues $ \(reason,name,numeric) -> do
    forM_ (changeRegisters (\file -> setReg file name numeric)) $ \(place,mutate) ->
      rejectState (reason ++ " in " ++ place) mutate
    rejectState (reason ++ " in operand stubs") (changeStubs (Map.singleton name numeric))
  rejectState "invalid signed interval in operand stubs"
    (changeStubs (Map.singleton R0 invalidWord))
  -- Initializers remain live domain elements; admission must not reinterpret
  -- an uninitialized status register or an empty comparison as unreachable.
  forM_ [Bottom,CtrVal bottom] $ \status -> do
    let accepted = mapCore (\c -> c {registers = setReg (registers c) CPSR status}) node
    normalized <- checked (normalizeState accepted)
    check "valid initial comparison metadata lost reflexive coverage"
      (stateIncluded normalized normalized)
  where
    hasStubs state = let Coord slots = coords (onlyPipeline state)
      in any (\a -> case task a of Ready _ -> False; Done _ -> False; _ -> True) (Vec.toList slots)
    changeStubs entries = mapPipeline $ \p -> let Coord slots = coords p in p
      {coords = Coord (Vec.map (\a -> a {task = replace (task a)}) slots)}
      where
        replace (Fetched t _) = Fetched t entries
        replace (Decoded t _) = Decoded t entries
        replace (Stalled reason t _) = Stalled reason t entries
        replace (Executed t _) = Executed t entries
        replace other = other

withScratch :: IO a -> IO a
withScratch action = bracket acquire removePathForcibly (\directory -> withCurrentDirectory directory action)
  where
    acquire = do
      parent <- getTemporaryDirectory
      (directory,handle) <- openTempFile parent "wcetac-invariant-state"
      hClose handle
      removeFile directory
      createDirectory directory
      pure directory

runInvariantStateTests :: IO ()
runInvariantStateTests = withScratch $
  bracket (readIORef lrServerOff) (writeIORef lrServerOff) $ \_ -> do
    result <- timeout (30 * 1000000) $ forM_ [False,True] $ \tdm -> do
      writeIORef lrServerOff tdm
      model <- configuredTimingModel
      examples <- boundaries
      check "production source supplied too few local boundaries" (length examples >= 10)
      testLegacyPhaseWrappers (snd (head examples))
      forM_ examples (checkRepresentative model)
      testRetainedState examples
      testNonleastNumeric (head examples)
      testInstructionImageCoverage examples
      testLocalBudget (head examples)
      testGroupedBudget examples
      testAdmission examples
    check "normalization transfer tests timed out" (case result of Just () -> True; _ -> False)
    putStrLn "invariant state normalization tests passed"
