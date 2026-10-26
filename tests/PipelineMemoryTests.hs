module PipelineMemoryTests (runPipelineMemoryTests) where

import Control.Exception (SomeException, displayException, try)
import Control.Monad (forM_, unless)
import Data.List (isInfixOf)
import qualified Data.Map as Map
import qualified Data.Vec as Vec
import Data.Word (Word32)

import Analyzer.ARM5StagePipeline ()
import Analyzer.Label
import Analyzer.Lattice
import Analyzer.PipelineModel
import Analyzer.ValueAbstraction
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
  putStrLn "Pipeline memory commit and snapshot checks passed."
