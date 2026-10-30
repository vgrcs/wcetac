module TransferTimingTests (runTransferTimingTests) where

import Control.Exception (bracket)
import Control.Monad (foldM, forM, forM_, unless)
import Control.Monad.State (evalStateT)
import Data.Foldable (toList)
import Data.IORef (readIORef, writeIORef)
import qualified Data.Map as Map
import qualified Data.Vec as Vec
import System.Timeout (timeout)

import Analyzer.ARM5StagePipeline ()
import Analyzer.Certificate (Node(..), InLoop(No))
import Analyzer.Interpreter (PipelineExecution (..), PipelineHistory (..), simulateAlternatives)
import Analyzer.InvariantState (normalizeStateFor)
import Analyzer.Label
import Analyzer.Lattice (Lattice (bottom))
import Analyzer.LRU (L1Box(..))
import Analyzer.PipelineModel (WCET, importResources, isDone, lrServerOff, configuredTimingModel)
import Analyzer.Semantics
import qualified Analyzer.Semantics as Semantics
import Analyzer.Serializer (sameEvidence)
import Analyzer.ValueAbstraction (Control (..), Value (RegVal, CtrVal))
import Arm.Assembler (asmString)
import Arm.CPU
import Arm.Instruction
import Arm.Loader (loadProgram)
import Arm.Memory (Memory(..), Classification(..), readMemInstrWord, readMemWord, writeMemWord)
import Arm.Operand (Operand (Reg, Con, Ind, Bas, Mrg))
import Arm.Pipeline
import Arm.Program (instructions)
import Arm.Register (fromValue, getReg, setReg, setControlI)
import Arm.RegisterName

check :: String -> Bool -> IO ()
check label condition = unless condition (fail ("transfer timing regression: " ++ label))

assembly :: [String] -> String
assembly body = unlines $
  ["\t.text", "\t.align 2", "\t.global main", "\t.type main, %function", "main:"] ++
  map ('\t':) body ++ ["\t.size main, .-main"]

load :: [String] -> IO (CPU WCET)
load body = do
  parsed <- asmString (assembly body)
  (_,program) <- either pure (fail . show) parsed
  loadProgram program bottom

core :: CPU WCET -> Core WCET
core cpu = multi cpu Map.! snd (active cpu)

endpoint :: CPU WCET -> IO (PState WCET)
endpoint cpu = case pipeline (core cpu) of
  [state] -> pure state
  _ -> fail "transfer timing fixture requires one live pipeline state"

relation :: Integer -> Integer -> Expr -> Rel (St (CPU WCET))
relation from to expression = Rel (bare to,expression,bare from)
  where bare point = St (NodeL (Identifier point (Proc 1 "main" "main") Nothing))
                       Map.empty Map.empty (0,0)

one :: Rel (St (CPU WCET)) -> CPU WCET -> IO (PipelineExecution WCET)
one transfer initial = do
  results <- simulateAlternatives transfer [initial]
  case results of
    [result] -> pure result
    _ -> fail "a singleton input did not produce one timing result"

-- These are independent observations of each recorded architectural
-- completion, rather than reusing the charge accumulated by the transfer.
retiredCharge :: PState WCET -> IO Int
retiredCharge state = case coords state of
  Coord slots -> case [relative (property slot) |
                       slot <- Vec.toList slots, stage slot == WB,
                       Done _ <- [task slot]] of
    [charge] -> pure charge
    _ -> fail "timing snapshot does not contain one architectural completion"

retiredOccurrence :: PState WCET -> IO InstructionOccurrence
retiredOccurrence state = case coords state of
  Coord slots -> case [occurrence |
                       slot <- Vec.toList slots, stage slot == WB,
                       Done completed <- [task slot],
                       Just occurrence <- [taskOccurrence completed]] of
    [occurrence] -> pure occurrence
    _ -> fail "timing snapshot does not identify one architectural occurrence"

checkCoverage :: String -> CPU WCET -> PipelineExecution WCET -> IO ()
checkCoverage label initial result = do
  start <- endpoint initial
  end <- endpoint (executionLive result)
  let snapshots = pipelineSnapshots (executionHistory result)
      clocks = simtime start : map simtime snapshots
      differences = zipWith (-) (tail clocks) clocks
  retired <- mapM retiredCharge snapshots
  check (label ++ ": chronological clocks must not decrease") (all (>= 0) differences)
  check (label ++ ": all elapsed simulator time is covered")
    (executionCharge result >= simtime end - simtime start)
  check (label ++ ": all retired task charges are independently covered")
    (executionCharge result >= sum retired)
  check (label ++ ": each retirement contributes both required lower bounds")
    (executionCharge result == sum (zipWith max differences retired))

testOrdinaryInstructions :: IO ()
testOrdinaryInstructions = do
  initial <- load ["mov r0, #1", "mov r2, #2", "mov r3, #3", "mov r4, #4"]
  let firstInstruction = Mov (Reg R0) (Con 1)
      secondInstruction = Mov (Reg R2) (Con 2)
  forM_ [False,True] $ \tdm -> do
    writeIORef lrServerOff tdm
    first <- one (relation 0 1 (Exec firstInstruction)) initial
    second <- one (relation 1 2 (Exec secondInstruction)) (executionLive first)
    grouped <- one (relation 0 2 (Cons firstInstruction (Exec secondInstruction))) initial
    checkCoverage "first instruction" initial first
    checkCoverage "second instruction" (executionLive first) second
    checkCoverage "two-instruction block" initial grouped
    check "this two-instruction fixture has equal grouped and separate charges"
      (executionCharge grouped == executionCharge first + executionCharge second)
    firstEnd <- endpoint (executionLive first)
    groupedEnd <- endpoint (executionLive grouped)
    check "grouping preserves the complete live machine state"
      (sameEvidence (executionLive grouped) (executionLive second))
    check "grouping preserves each chronological completion snapshot"
      (sameEvidence (pipelineSnapshots (executionHistory grouped))
                    (pipelineSnapshots (executionHistory first) ++
                     pipelineSnapshots (executionHistory second)))
    if tdm then pure () else do
      retired <- retiredCharge firstEnd
      -- Real default-loader cold entry. Two fetch-ahead misses advance the
      -- global clock while the first instruction gets only unit stage charges.
      check "the reproduced cold-entry witness remains observable"
        (simtime firstEnd == 11 && retired == 7)
      check "the first charge covers the missing four elapsed cycles"
        (executionCharge first == 11)
      check "later charges cannot erase the startup correction"
        (executionCharge second == 7 && executionCharge grouped == 18 && simtime groupedEnd == 14)
      putStrLn ("Transfer timing witness: first completion clock=" ++ show (simtime firstEnd) ++
        ", retired=" ++ show retired ++ ", charged=" ++ show (executionCharge first) ++
        "; two-instruction charge=" ++ show (executionCharge grouped) ++ ".")

-- For these feasible straightline sequences, grouping is syntax for
-- composition of the same instruction transformer. Check every partition,
-- including a subsequent instruction that consumes the resulting resource
-- state. These checks do not claim equivalence for arbitrary graph reduction.
-- Exact evidence equality is stronger than the deliberately coarse Eq
-- instances of CPU and Core.
partitions :: [a] -> [[[a]]]
partitions [] = [[]]
partitions values = [take count values : rest |
  count <- [1 .. length values], rest <- partitions (drop count values)]

block :: [Instruction] -> Expr
block [instruction] = Exec instruction
block (instruction:rest) = Cons instruction (block rest)
block [] = error "transfer timing fixture contains an empty block"

runGroups :: Integer -> CPU WCET -> [[Instruction]]
          -> IO (CPU WCET, [PState WCET], Int)
runGroups _ initial [] = pure (initial, [], 0)
runGroups point initial (group:rest) = do
  let nextPoint = point + toInteger (length group)
  result <- one (relation point nextPoint (block group)) initial
  checkCoverage "partition block" initial result
  (live, snapshots, charge) <- runGroups nextPoint (executionLive result) rest
  pure (live, pipelineSnapshots (executionHistory result) ++ snapshots,
        executionCharge result + charge)

checkPartitions :: String -> CPU WCET -> [Instruction] -> Instruction -> IO (CPU WCET)
checkPartitions label initial instructions continuation = do
  let count = toInteger (length instructions)
      nextTransfer = relation count (count + 1) (Exec continuation)
  (reference, referenceSnapshots, referenceCharge) <- runGroups 0 initial (map (:[]) instructions)
  referenceNext <- one nextTransfer reference
  forM_ (partitions instructions) $ \groups -> do
    let caseLabel = label ++ " partition " ++ show (map length groups)
    (live, snapshots, charge) <- runGroups 0 initial groups
    check (caseLabel ++ ": complete live state") (sameEvidence live reference)
    check (caseLabel ++ ": chronological completion snapshots")
      (sameEvidence snapshots referenceSnapshots)
    check (caseLabel ++ ": total timing charge") (charge == referenceCharge)
    following <- one nextTransfer live
    check (caseLabel ++ ": subsequent complete live state")
      (sameEvidence (executionLive following) (executionLive referenceNext))
    check (caseLabel ++ ": subsequent completion snapshots")
      (sameEvidence (pipelineSnapshots (executionHistory following))
                    (pipelineSnapshots (executionHistory referenceNext)))
    check (caseLabel ++ ": subsequent timing charge")
      (executionCharge following == executionCharge referenceNext)
  pure (executionLive referenceNext)

testCompositionPartitions :: IO ()
testCompositionPartitions = forM_ [False,True] $ \tdm -> do
  writeIORef lrServerOff tdm
  dependent <- load ["mov r0, #5", "add r1, r0, #3", "add r2, r1, #4",
                     "mov r3, r2", "mov r4, #4", "mov r5, #5", "mov r6, #6"]
  dependentEnd <- checkPartitions "register dependency" dependent
    [Mov (Reg R0) (Con 5), Add (Reg R1) (Reg R0) (Con 3),
     Add (Reg R2) (Reg R1) (Con 4)] (Mov (Reg R3) (Reg R2))
  check "dependent continuation observes the preceding arithmetic"
    (getReg (registers (core dependentEnd)) R3 == RegVal (12,12))
  stored <- load ["mov r1, #32", "mov r0, #9", "str r0, [r1]", "ldr r2, [r1]",
                  "add r3, r2, #1", "mov r4, #4", "mov r5, #5", "mov r6, #6"]
  storedEnd <- checkPartitions "store/load dependency" stored
    [Mov (Reg R1) (Con 32), Mov (Reg R0) (Con 9), Str (Reg R0) (Ind R1),
     Ldr (Reg R2) (Ind R1)] (Add (Reg R3) (Reg R2) (Con 1))
  (storedWord, _) <- readMemWord (memory storedEnd) 32
  check ("the store remains visible to the load and continuation: " ++
         show (storedWord, getReg (registers (core storedEnd)) R2,
                          getReg (registers (core storedEnd)) R3))
    (storedWord == RegVal (9,9) &&
     fromValue (getReg (registers (core storedEnd)) R2) == (9,9) &&
     getReg (registers (core storedEnd)) R3 == RegVal (10,10))

  -- The two identical additions are different instruction occurrences. A
  -- syntax-based matcher used to reject the grouped version (and could reuse
  -- the first addition's target or completion when the guard was removed).
  repeated <- load ["mov r0, #0", "add r0, r0, #1", "add r0, r0, #1",
                    "mov r1, r0", "mov r4, #4", "mov r5, #5", "mov r6, #6"]
  let increment = Add (Reg R0) (Reg R0) (Con 1)
      prefix = [Mov (Reg R0) (Con 0), increment, increment]
      continuation = Mov (Reg R1) (Reg R0)
  repeatedEnd <- checkPartitions "identical additions at distinct addresses"
    repeated prefix continuation
  check "both identical additions execute before the dependent continuation"
    (getReg (registers (core repeatedEnd)) R1 == RegVal (2,2))
  (_, repeatedSnapshots, _) <- runGroups 0 repeated [prefix ++ [continuation]]
  occurrences <- mapM retiredOccurrence repeatedSnapshots
  check "identical instructions retire once at each source address"
    (map occurrenceAddress occurrences == [0,4,8,12])
  check "architectural completions retain strictly increasing issue identities"
    (and (zipWith (<) (map occurrenceSerial occurrences)
                     (drop 1 (map occurrenceSerial occurrences))))

testInstructionMemoryBoundary :: IO ()
testInstructionMemoryBoundary = do
  initial <- load ["mov r0, #1", "mov r2, #2", "mov r3, #3", "mov r4, #4"]
  cold <- endpoint initial
  check "loader initializes matching outer and pipeline instruction resources"
    (sameEvidence (instrMem (core initial)) (mem cold))
  (_,_,warmMemory) <- readMemInstrWord (mem cold) 0
  let setOuter current = current {instrMem = warmMemory}
      warmOuter = initial {multi = Map.adjust setOuter
        (snd (active initial)) (multi initial)}
      warmBoth = initial {multi = Map.adjust
        (\current -> (setOuter current) {pipeline = [cold {mem = warmMemory}]})
        (snd (active initial)) (multi initial)}
      transfer = relation 0 1 (Exec (Mov (Reg R0) (Con 1)))
  forM_ [False,True] $ \tdm -> do
    writeIORef lrServerOff tdm
    imported <- one transfer warmOuter
    coherent <- one transfer warmBoth
    check "instruction input imports the outer instruction cache resource"
      (sameEvidence (executionLive imported) (executionLive coherent) &&
       sameEvidence (pipelineSnapshots (executionHistory imported))
                    (pipelineSnapshots (executionHistory coherent)) &&
       executionCharge imported == executionCharge coherent)

-- Fetches after the selected instruction have already updated the current
-- cache when that instruction retires. Export joins this current resource
-- with its older task snapshot: a sound must weakening, not cache rollback.
-- This source witness records the lost guarantees and the unchanged pending
-- continuation. Both service modes exercise the same cache operation; neither
-- is the foundation of the must-domain containment argument.
testRetirementCacheBoundary :: IO ()
testRetirementCacheBoundary = do
  initial <- load ["mov r0, #1", "mov r1, #2", "mov r2, #3", "mov r3, #4",
                   "mov r4, #5", "mov r5, #6", "mov r6, #7", "mov pc, lr"]
  let transfer = relation 0 1 (Exec (Mov (Reg R0) (Con 1)))
      classify memory = mapM (\address -> do
        (classification,_,_) <- readMemInstrWord memory address
        pure (fst classification)) [0,4,8]
      age word memory = let L1Box entries = mustL1 memory in lookup word
        [(address,index) | (index,line) <- zip [0 :: Int ..] (toList entries),
                          (address,_) <- line]
      node cpu = Node cpu False [] False No [] Nothing False
      -- Use the actual retirement/export/import functions on either quotient
      -- representative, rather than duplicating the cache join in the test.
      boundary annotation = do
        let cpu = value annotation
        before <- endpoint cpu
        occurrence <- retiredOccurrence before
        Just retired <- isDone occurrence before
        exported <- evalStateT (Semantics.update (retired,[before]))
          SimContext {simCPU = cpu, simRel = transfer, simInstrs = []}
        pure annotation {value = exported {multi = Map.adjust
          (\current -> current {pipeline = [importResources exported before]})
          (snd (active exported)) (multi exported)}}
  forM_ [False,True] $ \tdm -> do
    writeIORef lrServerOff tdm
    model <- configuredTimingModel
    let normalize = either fail pure . normalizeStateFor model
    result <- one transfer initial
    let live = executionLive result
    before <- endpoint live
    let Coord slots = coords before
        completed = [old | slot <- Vec.toList slots, stage slot == WB,
                           Done old <- [task slot]]
    old <- case completed of
      [retired] -> pure retired
      _ -> fail "retirement cache fixture requires one completed task"
    occurrence <- retiredOccurrence before
    Just returned <- isDone occurrence before
    currentClasses <- classify (mem before)
    snapshotClasses <- classify (taskMemory old)
    returnedClasses <- classify (taskMemory returned)
    check "later issued fetches retain current guarantees before retirement export"
      (currentClasses == [HR1,HR1,HR1] && age 0 (mem before) == Just 2)
    check "completed task snapshot predates the later issued fetches"
      (snapshotClasses == [HR1,MR2,MR2] && age 0 (taskMemory old) == Just 0)
    check "retirement weakens guarantees and retains the older bound on common residents"
      (returnedClasses == [HR1,MR2,MR2] && age 0 (taskMemory returned) == Just 2)
    let after = importResources live before
        unchanged = after {regfile = regfile before, shared = shared before,
          mem = mem before, stableP = stableP before, parallelP = parallelP before}
    check "retirement exports exactly the cache imported at the next instruction"
      (sameEvidence (instrMem (core live)) (taskMemory returned) &&
       sameEvidence (mem after) (taskMemory returned))
    check "cache resource import preserves the complete pending continuation"
      (sameEvidence unchanged before && any (\slot -> case task slot of
        Ready _ -> False
        Done _ -> False
        _ -> True) (Vec.toList slots))
    normalizedThenBoundary <- normalize (node live) >>= boundary
    boundaryThenNormalized <- boundary (node live) >>= normalize
    check "retirement/export/import commutes with clock and occurrence normalization"
      (sameEvidence normalizedThenBoundary boundaryThenNormalized)

-- The model's PC source operand is the fetched address plus four. The
-- architectural PC may belong to an older retired instruction, and grouping
-- must not change which occurrence supplies a source operand.
testPcOperandPartitions :: IO ()
testPcOperandPartitions = forM_ [False,True] $ \tdm -> do
  writeIORef lrServerOff tdm
  forM_ [False,True] $ \warm -> do
    arithmetic <- load ["mov r0, pc", "add r1, pc, #8", "sub r2, pc, #4",
                         "mov r3, r1", "mov r4, #4", "mov r5, #5", "mov r6, #6"]
                  >>= cacheInput warm
    arithmeticEnd <- checkPartitions ("PC arithmetic " ++ show (tdm,warm)) arithmetic
      [Mov (Reg R0) (Reg PC), Add (Reg R1) (Reg R15) (Con 8),
       Sub (Reg R2) (Reg PC) (Con 4)] (Mov (Reg R3) (Reg R1))
    let result = registers (core arithmeticEnd)
    check "PC arithmetic uses each instruction's own source address"
      (map (fromValue . getReg result) [R0,R1,R2,R3] == [(4,4),(16,16),(8,8),(16,16)])

    stored <- load ["str r0, [pc]", "ldr r1, [pc, #-4]", "stmia r2, {pc}",
                    "ldr r3, [r2]", "mov r4, #4", "mov r5, #5", "mov r6, #6"]
              >>= cacheInput warm
    let initialized = stored {multi = Map.adjust
          (\current -> current {registers = setReg
            (setReg (registers current) R0 (RegVal (29,29))) R2 (RegVal (64,64))})
          (snd (active stored)) (multi stored)}
    storedEnd <- checkPartitions ("PC memory operands " ++ show (tdm,warm)) initialized
      [Str (Reg R0) (Ind PC), Ldr (Reg R1) (Bas R15 (-4)),
       Stmia (Reg R2) (Mrg [PC])] (Ldr (Reg R3) (Ind R2))
    (relativeCell, _) <- readMemWord (memory storedEnd) 4
    (savedPc, _) <- readMemWord (memory storedEnd) 64
    check "PC-relative store/load use the fetched PC as their address base"
      (fromValue relativeCell == (29,29) &&
       fromValue (getReg (registers (core storedEnd)) R1) == (29,29))
    check "STM stores its occurrence's PC operand and retains the sequential continuation"
      (fromValue savedPc == (12,12) &&
       fromValue (getReg (registers (core storedEnd)) R3) == (12,12) &&
       fromValue (getReg (registers (core storedEnd)) R15) == (16,16))
  where
    cacheInput False initial = pure initial
    cacheInput True initial = do
      before <- endpoint initial
      cached <- foldM (\memory address -> do
                         (_,_,updated) <- readMemInstrWord memory address
                         pure updated) (mem before) [0,4..24]
      pure initial {multi = Map.adjust
        (\current -> current {instrMem = cached, pipeline = [before {mem = cached}]})
        (snd (active initial)) (multi initial)}

testNewAluPartitions :: IO ()
testNewAluPartitions = forM_ [False,True] $ \tdm -> do
  writeIORef lrServerOff tdm
  forM_ [False,True] $ \warm -> do
    inverted <- load ["mvn r0, pc", "mvn r0, r0", "mvn r0, r0",
                      "bic sl, r0, #3", "mov r2, r10",
                      "mov r4, #4", "mov r5, #5", "mov r6, #6"]
    initial <- if warm then do
      before <- endpoint inverted
      cached <- foldM (\memory address -> do
        (_,_,updated) <- readMemInstrWord memory address
        pure updated) (mem before) [0,4..28]
      pure inverted {multi = Map.adjust
        (\current -> current {instrMem = cached,pipeline = [before {mem = cached}]})
        (snd (active inverted)) (multi inverted)}
      else pure inverted
    let invertAgain = Mvn (Reg R0) (Reg R0)
    final <- checkPartitions ("MVN/BIC PC, aliases and repeated occurrences " ++ show (tdm,warm)) initial
      [Mvn (Reg R0) (Reg PC),invertAgain,invertAgain,Bic (Reg SL) (Reg R0) (Con 3)]
      (Mov (Reg R2) (Reg R10))
    check "repeated MVN and BIC lost the instruction-local PC or subsequent dependency"
      (getReg (registers (core final)) R2 == RegVal (fromInteger (-8),fromInteger (-8)))

  pcMask <- load ["bic r0, pc, #3", "mvn r1, #0", "bic r2, r1, pc",
                  "mov r3, r2", "mov r4, #4", "mov r5, #5", "mov r6, #6"]
  pcMaskEnd <- checkPartitions "BIC with PC in each source position" pcMask
    [Bic (Reg R0) (Reg PC) (Con 3),Mvn (Reg R1) (Con 0),
     Bic (Reg R2) (Reg R1) (Reg R15)] (Mov (Reg R3) (Reg R2))
  check "BIC used a retired PC rather than its occurrence's source PC"
    (getReg (registers (core pcMaskEnd)) R0 == RegVal (4,4) &&
     getReg (registers (core pcMaskEnd)) R3 == RegVal (fromInteger (-13),fromInteger (-13)))

  predicated <- load ["cmp r0, #0", "movlt sl, pc", "movge r1, pc",
                       "add r2, r10, r1", "mov r4, #4", "mov r5, #5", "mov r6, #6"]
  let initialized = predicated {multi = Map.adjust
        (\current -> current {registers = setReg
          (setReg (registers current) R0 (RegVal (fromInteger (-1),fromInteger (-1))))
          R1 (RegVal (11,11))}) (snd (active predicated)) (multi predicated)}
  predicatedEnd <- checkPartitions "conditional PC operands following CMP" initialized
    [Cmp (Reg R0) (Con 0),Movlt (Reg SL) (Reg PC),Movge (Reg R1) (Reg R15)]
    (Add (Reg R2) (Reg R10) (Reg R1))
  check ("conditional moves must preserve both local PC reads and skipped values: " ++
         show [(register,getReg (registers (core predicatedEnd)) register)
              | register <- [R0,R1,R10,R2,CPSR]])
    (map (fromValue . getReg (registers (core predicatedEnd))) [R1,R10,R2] ==
       [(11,11),(8,8),(19,19)])

  uncertain <- load ["cmp r0, #0", "movlt r1, #7", "mov r2, r1",
                     "mov r4, #4", "mov r5, #5", "mov r6, #6"]
  let alternatives = uncertain {multi = Map.adjust
        (\current -> current {registers = setReg
          (setReg (registers current) R0 (RegVal (fromInteger (-1),1)))
          R1 (RegVal (3,3))}) (snd (active uncertain)) (multi uncertain)}
  uncertainEnd <- checkPartitions "uncertain conditional assignment following CMP" alternatives
    [Cmp (Reg R0) (Con 0),Movlt (Reg R1) (Con 7)] (Mov (Reg R2) (Reg R1))
  check "subsequent read lost the skipped or executed conditional assignment"
    (getReg (registers (core uncertainEnd)) R2 == RegVal (3,7))

-- Importing the architectural resources is also used between instructions
-- inside one graph edge. Infeasibility markers in pending tasks belong to
-- that execution and must survive; graph-edge clearing has a separate role.
testResourceImportPreservesPendingState :: IO ()
testResourceImportPreservesPendingState = do
  initial <- load ["mov r0, #1", "mov r2, #2", "mov r3, #3", "mov r4, #4"]
  cold <- endpoint initial
  (_,_,warmMemory) <- readMemInstrWord (mem cold) 0
  newShared <- writeMemWord (memory initial) 32 (RegVal (19,19))
  let markedControl = (bottom :: Control) {control = setControlI 0}
      markedRegisters = setReg (regfile cold) CPSR (CtrVal markedControl)
      markPending slot = case task slot of
        Ready pending -> slot {stage = DI,
          task = Fetched pending {taskRegisters = markedRegisters}
                         (Map.singleton CPSR (CtrVal markedControl))}
        _ -> error "resource import fixture expected an idle loader task"
      Coord slots = coords cold
      before = cold {simtime = 17, nextpc = 44, cpsr = setControlI 0,
        coords = Coord (Vec.map markPending slots),
        targets = [(InstructionOccurrence 0 1, 99)], final = False,
        busytime = 3.5, busyPeriods = (2,7), stableP = False, parallelP = False}
      outer = initial {memory = newShared, stable = True, parallel = True,
        multi = Map.adjust
          (\current -> current {registers = setReg (registers current) R7 (RegVal (41,41)),
                                 instrMem = warmMemory, pipeline = [before]})
          (snd (active initial)) (multi initial)}
      after = importResources outer before
      unchangedPart = after {regfile = regfile before, mem = mem before,
        shared = shared before, stableP = stableP before, parallelP = parallelP before}
  check "resource import reads the outer architectural resources and flags"
    (sameEvidence (regfile after) (registers (core outer)) &&
     sameEvidence (mem after) (instrMem (core outer)) &&
     sameEvidence (shared after) (memory outer) && stableP after && parallelP after)
  check "resource import preserves pending markers, task stubs, clocks and all other state"
    (sameEvidence unchangedPart before)

testSummaryCharge :: IO ()
testSummaryCharge = do
  writeIORef lrServerOff False
  -- A deliberately constructed internal pseudo-instruction exercises the
  -- task-charge metric. Source-level calls no longer produce summaries; this
  -- fixture makes no claim about a real library's effects or execution time.
  parsed <- asmString (assembly ["mov r0, #0", "mov r2, #2", "mov r3, #3", "mov r4, #4"])
  (_,program) <- either pure (fail . show) parsed
  initial <- loadProgram program {instructions = Printf (Con 10) : drop 1 (instructions program)} bottom
  result <- one (relation 0 1 (Exec (Printf (Con 10)))) initial
  end <- endpoint (executionLive result)
  retired <- retiredCharge end
  checkCoverage "internal pseudo-instruction" initial result
  check "clock-only charging would discard the larger summary charge"
    (simtime end == 11 && retired == 16 && executionCharge result == 16)
  -- This checks the two metrics separately. It does not assert that taking
  -- their maximum models library duration plus all hardware delays together.

testAlternativeCharges :: IO ()
testAlternativeCharges = do
  writeIORef lrServerOff False
  initial <- load ["mov r0, #1", "mov r2, #2", "mov r3, #3", "mov r4, #4"]
  cold <- endpoint initial
  (_,_,warmMemory) <- readMemInstrWord (mem cold) 0
  -- An alternative cache input, without claiming that the default loader
  -- reaches both initial cache configurations in this particular program.
  let warm = initial {multi = Map.adjust
        (\current -> current {instrMem = warmMemory, pipeline = [cold {mem = warmMemory}]})
        (snd (active initial)) (multi initial)}
      transfer = relation 0 1 (Exec (Mov (Reg R0) (Con 1)))
  forward <- simulateAlternatives transfer [initial,warm]
  backward <- simulateAlternatives transfer [warm,initial]
  check "alternative order cannot change or combine their charges"
    (map executionCharge forward == reverse (map executionCharge backward) &&
     length forward == 2 && executionCharge (head forward) > executionCharge (last forward))
  sequence_ [checkCoverage "cache alternative" input output | (input,output) <- zip [initial,warm] forward]

-- Distinct incoming cache/pipeline states remain separate through every
-- grouping. Compare their full endpoints, observations and charges, not only
-- a maximum scalar timing value.
testCollectingPartitions :: IO ()
testCollectingPartitions = forM_ [False,True] $ \tdm -> do
  writeIORef lrServerOff tdm
  loaded <- load ["mov r0, #1", "mov r1, #2", "mov r2, #3", "mov r3, #4",
                  "mov r4, #5", "mov r5, #6", "mov r6, #7", "mov r7, #8"]
  let initialMemory = instrMem (core loaded)
  (_,_,warmThird) <- readMemInstrWord initialMemory 8
  let warmInput = loaded {multi = Map.adjust
        (\current -> current {instrMem = warmThird})
        (snd (active loaded)) (multi loaded)}
      instructions = [Mov (Reg R0) (Con 1), Mov (Reg R1) (Con 2),
                      Mov (Reg R2) (Con 3), Mov (Reg R3) (Con 4)]
      continuation = Mov (Reg R4) (Con 5)
      same (cpu,snapshots,charge) (cpu',snapshots',charge') =
        sameEvidence cpu cpu' && sameEvidence snapshots snapshots' && charge == charge'
      equalSets left right =
        all (\a -> any (same a) right) left && all (\b -> any (same b) left) right
      runGroupsAll _ accumulated [] = pure accumulated
      runGroupsAll point accumulated (group:rest) = do
        let nextPoint = point + toInteger (length group)
        next <- fmap concat $ forM accumulated $ \(cpu,history,total) -> do
          results <- simulateAlternatives (relation point nextPoint (block group)) [cpu]
          forM results $ \result -> do
            checkCoverage "collecting partition" cpu result
            pure (executionLive result,
                  history ++ pipelineSnapshots (executionHistory result),
                  total + executionCharge result)
        runGroupsAll nextPoint next rest
  let inputs = [(loaded,[],0),(warmInput,[],0)]
  reference <- runGroupsAll 0 inputs (map (:[]) (instructions ++ [continuation]))
  check "collecting transfer must retain both incoming continuations" (length reference == 2)
  forM_ (partitions instructions) $ \groups -> do
    actual <- runGroupsAll 0 inputs (groups ++ [[continuation]])
    check ("collecting partition preserves complete execution evidence " ++ show (map length groups))
      (equalSets actual reference)

runTransferTimingTests :: IO ()
runTransferTimingTests = bracket (readIORef lrServerOff) (writeIORef lrServerOff) $ \_ -> do
  completed <- timeout (20 * 1000000) $ do
    testOrdinaryInstructions
    testCompositionPartitions
    testPcOperandPartitions
    testNewAluPartitions
    testInstructionMemoryBoundary
    testRetirementCacheBoundary
    testResourceImportPreservesPendingState
    testSummaryCharge
    testAlternativeCharges
    testCollectingPartitions
  case completed of
    Nothing -> fail "transfer timing tests timed out"
    Just () -> putStrLn "Transfer timing checks passed (clock coverage, retirement charges, exact composition, resource import, internal pseudo-instructions, alternatives)."
