module PipelineStateTests (runPipelineStateTests) where

import Control.Exception (SomeException, displayException, try)
import Control.Monad (forM_, unless)
import qualified Data.Array as Array
import Data.List (isInfixOf, nub)
import qualified Data.Map as Map
import Data.Number.PartialOrd (cmp)
import qualified Data.Sequence as Seq
import qualified Data.Vec as Vec

import Analyzer.ARM5StagePipeline ()
import Analyzer.Label
import Analyzer.Lattice
import Analyzer.LRU (OpCode (..), L1Box (..))
import Analyzer.PipelineModel
import Analyzer.ValueAbstraction
import Arm.Instruction
import Arm.Encoder (encode)
import Arm.Memory
import Arm.Operand
import Arm.Pipeline
import Arm.Register
import Arm.RegisterName

check :: String -> Bool -> IO ()
check label passed = unless passed (fail ("pipeline state regression: " ++ label))

unknown :: String -> IO a -> IO ()
unknown label action = do
  result <- try (action >> return ()) :: IO (Either SomeException ())
  check label $ case result of
    Left err -> "PIPELINE UNKNOWN" `isInfixOf` displayException err
    Right () -> False

registerFile :: Registers
registerFile = setReg (setReg bottom R0 (RegVal (3,3))) R15 (StdVal 4)

cost :: WCET
cost = start 1 0

mkTask :: Instruction -> Task
mkTask instruction = Task instruction 4 0 registerFile bottom bottom

idle :: AbsTaskState WCET
idle = AbsTaskState cost FI (Ready (mkTask Nop))

state :: PState WCET
state = PState
  { simtime = 0, nextpc = 0, cpsr = 0, regfile = registerFile,
    mem = bottom, shared = bottom, coords = Coord (Vec.fromList [idle,idle,idle]),
    targets = [], final = False, stableP = False, parallelP = False,
    busytime = 0, busyPeriods = (0,0) }

runPipelineStateTests :: IO ()
runPipelineStateTests = do
  memory <- writeMemWord bottom 32 (RegVal (7,7))
  (_, instructions) <- writeMemInstrWord bottom 0 (OpCode 1)
  let instruction = Mov (Reg R0) (Con 7)
      pending = AbsTaskState cost MEM (Executed (mkTask instruction) Map.empty)
      otherTask = idle { task = Ready ((mkTask Nop) { taskNextPc = 8 }) }
      changedCoords task = Coord (Vec.fromList [task,idle,idle])
      alternatives =
        [ ("time", state { simtime = 1 })
        , ("next PC", state { nextpc = 4 })
        , ("scoreboard", state { cpsr = 1 })
        , ("register", state { regfile = setReg registerFile R0 (RegVal (9,9)) })
        , ("instruction memory", state { mem = instructions })
        , ("data memory", state { shared = memory })
        , ("pending instruction", state { coords = changedCoords pending })
        , ("task PC", state { coords = changedCoords otherTask })
        , ("bus delay", state { coords = changedCoords (idle { property = cost { delay = 1 } }) })
        , ("bus finish", state { coords = changedCoords (idle { property = cost { finish = Just 9 } }) })
        , ("targets", state { targets = [(instruction,4)] })
        , ("final", state { final = True })
        , ("stable", state { stableP = True })
        , ("parallel", state { parallelP = True })
        , ("busy time", state { busytime = 1 })
        , ("busy periods", state { busyPeriods = (1,0) })
        ]
  same <- livePipelineState [state,state]
  check "exact duplicate states can be coalesced" (same == state)
  unknown "empty live state is rejected" (livePipelineState ([] :: Pipeline WCET))
  forM_ alternatives $ \(label,other) -> do
    check (label ++ " participates in identity") (state /= other)
    check (label ++ " survives exact deduplication") (length (nub [state,other]) == 2)
    unknown (label ++ " cannot be discarded by cost pruning") (livePipelineState [state,other])
    check (label ++ " forms an incomparable singleton alternative")
      (cmp [state] [other] == Nothing)
    check (label ++ " is retained in evidence join")
      (length (join [state] [other]) == 2)
  let first = state { coords = Coord (Vec.fromList [pending,idle,idle]) }
      second = state { coords = Coord (Vec.fromList [idle,pending,idle]) }
  check "slot permutation is not state identity" (first /= second)
  check "pipeline inclusion is reflexive" (cmp [state] [state] == Just EQ)
  check "exact-state inclusion is recognized" (cmp [state] [state,first] == Just LT)
  let controlA = (bottom :: Control) { back = Map.singleton R0 (RegVal (1,1)) }
      controlB = controlA { back = Map.singleton R0 (RegVal (2,2)) }
      controlState c = state { regfile = setReg registerFile CPSR (CtrVal c) }
  check "saved comparison projections participate in state identity"
    (controlState controlA /= controlState controlB)
  unknown "equal flags cannot discard distinct saved projections"
    (livePipelineState [controlState controlA,controlState controlB])

  -- This exercises the real MEM transfer and commit: the register file is a
  -- sequential state, while the operand stub contains the already executed
  -- update. An unrelated register written after fetch must also survive.
  let at = NodeL (Identifier 1 (Proc 1 "main" "main") Nothing)
      latest = setReg registerFile R1 (RegVal (11,11))
      stub = Map.fromList [(R0,RegVal (7,7)), (R15,StdVal 8)]
      executed = AbsTaskState cost MEM (Executed ((mkTask instruction) { taskNextPc = 8 }) stub)
      initial = state { regfile = latest, coords = Coord (Vec.fromList [executed,idle,idle]) }
  retired <- step at instruction initial
  check "retirement replaces the overwritten value" (getReg (regfile retired) R0 == RegVal (7,7))
  check "retirement advances PC without joining the previous PC" (getReg (regfile retired) R15 == StdVal 8)
  check "MEM rebase retains unrelated later writes" (getReg (regfile retired) R1 == RegVal (11,11))
  completed <- isDone instruction retired
  check "exported completion agrees with architectural registers"
    (maybe False ((== regfile retired) . taskRegisters) completed)
  check "data-only LDM is not a control transfer" (not (branchInstr (Ldmfd (Reg SP) (Mrg [R0,R1]))))
  check "LDM PC is a control transfer" (branchInstr (Ldmfd (Reg SP) (Mrg [R0,PC])))
  cacheOwnershipChecks
  putStrLn "Pipeline exact-state preservation and sequential register retirement checks passed."

cacheOwnershipChecks :: IO ()
cacheOwnershipChecks = do
  let instruction = Mov (Reg R0) (Con 0)
      opcode = OpCode (encode instruction)
      lru order = L1Box (Seq.fromList [[(address,opcode)] | address <- order])
      memory = (bottom :: Memory)
        { must = Array.listArray (0,4096) (repeat opcode), mustL1 = lru [0..1023] }
      -- These two expected orders are concrete LRU transitions, independent of
      -- readMemInstrWord: touch oldest 1023; insert new 1024, evict 1022.
      afterHit = memory { mustL1 = lru (1023:[0..1022]) }
      afterMiss = memory { mustL1 = lru (1024:1023:[0..1021]) }
      at = NodeL (Identifier 1 (Proc 1 "main" "main") Nothing)
      initial = state { mem = memory, nextpc = 4092, targets = [(instruction,4096)] }
  actualHit <- step at instruction initial
  check "a successful DI fetch commits its LRU hit" (mem actualHit == afterHit)
  actualMiss <- step at instruction actualHit
  check "next miss starts from the committed hit state" (mem actualMiss == afterMiss)
  (classification,_,_) <- readMemInstrWord (mem actualMiss) 4088
  check "a genuinely evicted line cannot become a false must-hit" (fst classification == MR2)

  -- FI and recycled WB both seed a new fetch from global committed cache,
  -- even though their task snapshots below still contain empty caches.
  let oldDone = idle { stage = WB, task = Done (mkTask Nop) }
  fromWriteback <- step at instruction initial
    { coords = Coord (Vec.fromList [oldDone,idle,idle]) }
  check "WB recycling uses current committed cache" (mem fromWriteback == afterHit)

  flushed <- step at (B (Rel 0)) initial
  check "a fetched instruction's cache effect survives branch flush" (mem flushed == afterHit)

  let taskWith memory = (mkTask instruction) { taskMemory = memory }
      fetched memory = AbsTaskState cost DI (Fetched (taskWith memory) Map.empty)
      stalled memory = AbsTaskState cost FI (Stalled Structural (taskWith memory) Map.empty)
      phases tasks = state { mem = afterHit, coords = Coord (Vec.fromList tasks) }
  unchanged <- cacheToContext (phases [stalled memory,idle,idle])
                             (phases [fetched memory,idle,idle])
  check "completing an old miss does not recommit its stale snapshot" (mem unchanged == afterHit)
  fresh <- cacheToContext (phases [stalled memory,idle,idle])
                         (phases [fetched memory,stalled afterMiss,idle])
  check "an old miss completion cannot override a new access" (mem fresh == afterMiss)
  unknown "multiple new cache accesses require a defined order"
    (cacheToContext (phases [idle,idle,idle])
                    (phases [fetched memory,fetched afterMiss,idle]))
