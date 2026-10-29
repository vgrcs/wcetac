module PipelineMemoryTests (runPipelineMemoryTests) where

import Control.Exception (SomeException, bracket, displayException, try)
import Control.Monad (forM_, unless)
import Data.Array (elems)
import Data.IORef (readIORef, writeIORef)
import Data.List (isInfixOf)
import qualified Data.Map as Map
import qualified Data.Vec as Vec
import Data.Word (Word32)
import System.Directory (createDirectory, getTemporaryDirectory, removeFile,
                         removePathForcibly, withCurrentDirectory)
import System.IO (hClose, openTempFile)
import System.Timeout (timeout)

import Analyzer.Analysis (prepareAnalysis, defaultCFG, analysisWithLimit, ReductionMode(..), Relations)
import Analyzer.ARM5StagePipeline (executeInstr_, memoryInstr_)
import Analyzer.Certificate (Node(..), Invs, EdgeCount)
import Analyzer.Interpreter (FrontierTransfer(..), transfFrontier)
import qualified Analyzer.IR as IR
import Analyzer.Label
import Analyzer.Lattice
import Analyzer.LocalCertificate
import Analyzer.OnePass (produceInvariantEvidence, checkInvariantEvidence, produceLocalCertificate)
import Analyzer.PipelineModel
import Analyzer.Semantics hiding (Rel)
import Analyzer.ValueAbstraction
import qualified Arm.CPU as CPU
import Arm.Instruction
import Arm.Memory
import Arm.Operand
import Arm.Pipeline
import Arm.Register
import Arm.RegisterName

check :: String -> Bool -> IO ()
check label passed = unless passed (fail ("pipeline memory regression: " ++ label))

unknown :: String -> IO a -> IO ()
unknown label action = do
  result <- try (action >> return ()) :: IO (Either SomeException ())
  check label $ case result of
    Left err -> "MEMORY UNKNOWN" `isInfixOf` displayException err
    Right () -> False

cost :: WCET
cost = start 1 0

registerFile :: Registers
registerFile = setReg (setReg (setReg bottom R0 (RegVal (8,8))) R1 (StdVal 36)) R15 (StdVal 4)

mkTask :: Instruction -> SharedMemory -> Task
mkTask instruction memory = Task instruction 4 0 registerFile bottom memory (Just occurrence)

occurrence :: InstructionOccurrence
occurrence = InstructionOccurrence 0 0

ready :: SharedMemory -> AbsTaskState WCET
ready memory = AbsTaskState cost FI (Ready ((mkTask Nop memory) { taskOccurrence = Nothing }))

state :: SharedMemory -> [AbsTaskState WCET] -> PState WCET
state memory tasks = PState
  { simtime = 0, nextpc = 0, cpsr = 0, regfile = registerFile,
    mem = bottom, shared = memory, coords = Coord (Vec.fromList tasks),
    targets = [], final = False, stableP = False, parallelP = False,
    busytime = 0, busyPeriods = (0,0), nextIssue = 1 }

valueAt :: SharedMemory -> Word32 -> IO Value
valueAt memory address = fst <$> readMemWord memory address

runPipelineMemoryTests :: IO ()
runPipelineMemoryTests = do
  old <- writeMemWord bottom 32 (RegVal (5,5)) >>= \m -> writeMemWord m 36 (RegVal (9,9))
  current <- writeMemWord old 32 (RegVal (4,4))
  let store = Str (Reg R0) (Ind R1)
      done = AbsTaskState cost WB (Done (mkTask store current))
      twoReady = [ready old, ready old]

  -- A completed singleton store replaces its pre-state in every pipeline slot.
  -- The result must not depend on the vector position used by the scheduler.
  forM_ [0..2] $ \slot -> do
    let tasks = take slot twoReady ++ [done] ++ drop slot twoReady
    committed <- fileToContext (state old tasks)
    check "writeback retains the exact store post-state" (shared committed == current)
    result <- isDone occurrence committed
    check "completed task exports committed memory without the old value" $
      maybe False ((== current) . taskShared) result

  idle <- fileToContext (state current [ready old, ready old, ready old])
  check "no writeback preserves committed memory" (shared idle == current)
  forM_ [Nop, Mov (Reg R0) (Con 1), Ldr (Reg R0) (Ind R1)] $ \instruction -> do
    let stale = AbsTaskState cost WB (Done (mkTask instruction old))
    committed <- fileToContext (state current (stale:twoReady))
    check "a non-writer cannot restore an older task snapshot" (shared committed == current)
    result <- isDone occurrence committed
    check "a non-writer reports committed memory" $
      maybe False ((== current) . taskShared) result

  let simultaneous = state old [done, done, ready old]
  unknown "multiple writebacks are rejected at commit" (fileToContext simultaneous)
  unknown "multiple writebacks are rejected at completion" (isDone occurrence simultaneous)

  let at = NodeL (Identifier 1 (Proc 1 "main" "main") Nothing)
      previousStore = AbsTaskState cost WB (Done (mkTask store old))
  nextCycle <- step at (InstructionOccurrence 0 1) Nop (state current (previousStore:twoReady))
  check "a previous Done task is advanced rather than committed twice" (shared nextCycle == current)

  -- These use actual stage advancement. A store decoded against old memory
  -- must preserve an unrelated write committed before it reaches MEM.
  let stub = Map.fromList [(R0, RegVal (8,8)), (R1, StdVal 36), (R15, StdVal 4)]
      pendingStore = AbsTaskState cost MEM (Executed (mkTask store old) stub)
  afterStore <- step at occurrence store (state current (pendingStore:twoReady))
  kept <- valueAt (shared afterStore) 32
  written <- valueAt (shared afterStore) 36
  check "MEM store starts from the latest committed memory" (kept == RegVal (4,4) && written == RegVal (8,8))

  let load = Ldr (Reg R0) (Ind R1)
      loadStub = Map.fromList [(R0, Bottom), (R1, StdVal 32), (R15, StdVal 4)]
      pendingLoad = AbsTaskState cost MEM (Executed (mkTask load old) loadStub)
  afterLoad <- step at occurrence load (state current (pendingLoad:twoReady))
  result <- isDone occurrence afterLoad
  check "MEM load reads the current value instead of its decode snapshot" $
    case result of
      Just task -> case getReg (taskRegisters task) R0 of
        MemVal ((4,4), _) -> True
        RegVal (4,4) -> True
        _ -> False
      Nothing -> False

  let fetched = AbsTaskState cost DI (Fetched (mkTask Nop old) (Map.singleton R15 (StdVal 4)))
  decoded <- step at occurrence Nop (state current (fetched:twoReady))
  let Coord tasks = coords decoded
  check "DI refreshes the task's memory snapshot" $
    or [taskShared task == current | AbsTaskState {stage = EX, task = Decoded task _} <- Vec.toList tasks]
  testOverlappingRetirement
  putStrLn "Pipeline memory commit and snapshot checks passed."

sourceText :: String -> String
sourceText ending = unlines
  ["\t.text", "\t.align 2", "\t.global main", "\t.type main, %function", "main:"
  ,"\tmov ip, sp", "\tstmfd sp!, {fp, ip, lr, pc}", "\tsub fp, ip, #4"
  ,"\tsub sp, sp, #4", "\tmov r1, #4", "\tmov r2, #5", "\tstr r2, [r1]"
  ,"\tldr r0, [r1]", "\tcmp r0, #5", "\tmov r2, #3", "\tstr r2, [r1]"
  ,"\t" ++ ending, "\tsub sp, fp, #12", "\tldmfd sp, {fp, sp, pc}"
  ,"\t.size main, .-main"]

type SourceState = Node (CPU.CPU WCET)

sourceTrace :: String -> IO [(Instruction,SourceState)]
sourceTrace sourceCode = do
  (cpu,relations) <- prepareAnalysis sourceCode
  (_,_,_,graph,start,_,_) <- defaultCFG Nothing cpu relations
  let first = invs start Map.! ipoint (labelSt start)
      walk [] _ = pure []
      walk (relation:rest) node = do
        result <- transfFrontier relation St
          {labelSt = source relation, invs = Map.singleton (ipoint (source relation)) node,
           edges = Map.empty, activeSt = CPU.active (value node)}
        let after = frontierLive result
        instruction <- case expr relation of
          Exec instruction -> pure instruction
          _ -> fail "overlap fixture unexpectedly grouped a source relation"
        following <- walk rest after
        pure ((instruction,after):following)
  walk (IR.toList graph) first

sourceCore :: SourceState -> CPU.Core WCET
sourceCore node = let cpu = value node in CPU.multi cpu Map.! snd (CPU.active cpu)

sourceFile :: SourceState -> Registers
sourceFile = CPU.registers . sourceCore

-- These are complete source executions through the actual scheduler. At the
-- second STR's retirement, a younger instruction already holds operands from
-- before that store. It must not write those read-only operands back later.
testOverlappingRetirement :: IO ()
testOverlappingRetirement = bracket scratch removePathForcibly $ \directory ->
  withCurrentDirectory directory $
  bracket (readIORef lrServerOff) (writeIORef lrServerOff) $ \_ -> do
    finished <- timeout (20 * 1000000) $ forM_ [False,True] $ \tdm -> do
      writeIORef lrServerOff tdm
      forM_ [("add r3, r0, #1",Add (Reg R3) (Reg R0) (Con 1),Just (R3,6)),
             ("moveq r4, #7",Moveq (Reg R4) (Con 7),Just (R4,7)),
             ("movne r0, #7",Movne (Reg R0) (Con 7),Just (R0,5)),
             ("cmp r0, #5",Cmp (Reg R0) (Con 5),Nothing)] $ \(text,instruction,assigned) -> do
        trace <- sourceTrace (sourceText text)
        afterStore <- case reverse [node | (Str _ _,node) <- trace] of
          first:_ -> pure first
          [] -> fail "overlap fixture did not execute its store"
        afterInstruction <- case [node | (actual,node) <- drop 11 trace, actual == instruction] of
          first:_ -> pure first
          [] -> fail "overlap fixture did not execute its buffered instruction"
        let message = text ++ " (" ++ if tdm then "TDM)" else "LR)"
            pending = case CPU.pipeline (sourceCore afterStore) of
              [p] -> let Coord slots = coords p in
                [stub | slot <- Vec.toList slots,
                  taskInstr (pipelineTask (task slot)) == instruction,
                  stub <- case task slot of
                    Fetched _ s -> [s]; Decoded _ s -> [s]
                    Stalled _ _ s -> [s]; Executed _ s -> [s]; _ -> []]
            after = sourceFile afterInstruction
        check (message ++ ": witness did not retain overlapping operands") (not (null pending))
        check (message ++ ": store did not invalidate the original load link")
          (getReg (sourceFile afterStore) R0 == RegVal (5,5))
        check (message ++ ": buffered retirement restored a stale load link")
          (getReg after R0 == RegVal (5,5))
        memoryValue <- valueAt (CPU.memory (value afterInstruction)) 4
        check (message ++ ": subsequent retirement changed the stored word")
          (memoryValue == RegVal (3,3))
        forM_ assigned $ \(register,word) -> check (message ++ ": computed result changed")
          (getReg after register == RegVal (word,word))
        case getReg after CPSR of
          CtrVal status -> do
            check (message ++ ": comparison possibility was lost") (getControlEQ (control status) == 1)
            -- MOVNE targets R0 even when its predicate is false. Forgetting
            -- its old constraint is conservative; the other examples retain it.
            case instruction of
              Movne _ _ -> check (message ++ ": stale destination restriction survived")
                (Map.notMember R0 (equal status))
              _ -> check (message ++ ": retirement restored stale comparison provenance")
                (Map.lookup R0 (equal status) == Just (RegVal (5,5)))
          _ -> fail (message ++ ": comparison metadata disappeared")
      testBranchRebase
      testSoftwareInterrupt
    check "overlapping source retirement tests timed out" (case finished of Just () -> True; _ -> False)
  where
    scratch = do
      directory <- getTemporaryDirectory
      (path,handle) <- openTempFile directory "wcetac-retirement-overlap"
      hClose handle
      removeFile path
      createDirectory path
      pure path

branchSource :: String
branchSource = unlines
  ["\t.text", "\t.align 2", "\t.global main", "\t.type main, %function", "main:"
  ,"\tmov ip, sp", "\tstmfd sp!, {fp, ip, lr, pc}", "\tsub fp, ip, #4", "\tsub sp, sp, #4"
  ,"\tmov r0, #5", "\tcmp r0, #5", "\tmov r0, #9", "\tbeq .Ltaken"
  ,"\tmov r3, #0", "\tb .Lend", ".Ltaken:", "\tmov r3, #1", ".Lend:"
  ,"\tsub sp, fp, #12", "\tldmfd sp, {fp, sp, pc}", "\t.size main, .-main"]

-- Branches genuinely write their selected Control value. Their active
-- transfer boundary must refresh an already-buffered guard after older writes
-- retire; erasing memory tags alone would not repair a stale R0=[5,5] filter.
testBranchRebase :: IO ()
testBranchRebase = do
  evidence <- produceInvariantEvidence 1000 branchSource
  checked <- checkInvariantEvidence branchSource evidence
  case checked of Left reason -> fail reason; Right _ -> pure ()
  let annotations = Map.fromListWith (++)
        [(ipoint (annotationLabel annotation),[annotationState annotation]) |
          annotation <- elems (invariantAnnotations evidence)]
      selected = Map.findWithDefault [] 10 annotations
      terminal = Map.findWithDefault [] (-1) annotations
  check "CMP/MOV/BEQ fixture did not retain the selected branch endpoint" (not (null selected))
  forM_ selected $ \node -> do
    check "branch changed the overwritten operand" (getReg (sourceFile node) R0 == RegVal (9,9))
    case getReg (sourceFile node) CPSR of
      CtrVal status -> do
        check "branch lost the earlier comparison result" (getControlEQ (control status) == 1)
        check "branch retirement restored a stale numeric projection"
          (all (Map.notMember R0 . ($ status))
            [lower,lowersame,lessthan,equal,greaterthan,higher,highersame,back])
      _ -> fail "branch lost its comparison metadata"
  check "branch did not complete its selected source path"
    (not (null terminal) && all (\node -> getReg (sourceFile node) R3 == RegVal (1,1)) terminal)

testSoftwareInterrupt :: IO ()
testSoftwareInterrupt = do
  let requireUnknown label action = do
        result <- try (action >> pure ()) :: IO (Either SomeException ())
        check (label ++ ": software interrupt was admitted or failed for another reason") $
          case result of
            Left reason -> "software interrupt requires exception/system-call semantics" `isInfixOf` displayException reason
            Right () -> False
  -- Parser operands and direct helper callers must not reach the old
  -- no-effect result, including either early execution shortcut.
  forM_ [Con 0,Reg R0,Rel 0] $ \operand ->
    forM_ [False,True] $ \stable -> forM_ [False,True] $ \infeasible -> do
      let comparison = (bottom :: Control) {control = if infeasible then setControlI 0 else 0}
          pending = (mkTask (Swi operand) bottom)
            {taskRegisters = setReg registerFile CPSR (CtrVal comparison)}
          stub = Map.fromList [(R0,RegVal (1,1)),(R15,StdVal 4),(CPSR,CtrVal comparison)]
      requireUnknown "SWI execute stage" (executeInstr cost stable pending stub)
      requireUnknown "SWI memory stage" (memoryInstr cost stable pending stub)
      requireUnknown "SWI execute helper" (executeInstr_ cost pending stub)
      requireUnknown "SWI memory helper" (memoryInstr_ cost pending stub)
  forM_ ["swi #0","swi r0","swi 0"] $ \instruction -> do
    let source = sourceText instruction
    requireUnknown "local SWI certificate production" (produceLocalCertificate 1000 source)
    requireUnknown "reference SWI analysis"
      (analysisWithLimit 1000 source Nothing NotReduced :: IO
        (Relations WCET,Relations WCET,Relations WCET,Invs (CPU.CPU WCET),EdgeCount,EdgeCount))
