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
mkTask instruction = Task instruction 4 0 registerFile bottom bottom (Just occurrence)

occurrence :: InstructionOccurrence
occurrence = InstructionOccurrence 0 0

idle :: AbsTaskState WCET
idle = AbsTaskState cost FI (Ready ((mkTask Nop) { taskOccurrence = Nothing }))

state :: PState WCET
state = PState
  { simtime = 0, nextpc = 0, cpsr = 0, regfile = registerFile,
    mem = bottom, shared = bottom, coords = Coord (Vec.fromList [idle,idle,idle]),
    targets = [], final = False, stableP = False, parallelP = False,
    busytime = 0, busyPeriods = (0,0), nextIssue = 1 }

runPipelineStateTests :: IO ()
runPipelineStateTests = do
  memory <- writeMemWord bottom 32 (RegVal (7,7))
  (_, instructions) <- writeMemInstrWord bottom 0 (OpCode 1)
  let instruction = Mov (Reg R0) (Con 7)
      pending = AbsTaskState cost MEM (Executed (mkTask instruction) Map.empty)
      otherTask = idle { task = Ready ((mkTask Nop) { taskNextPc = 8, taskOccurrence = Nothing }) }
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
        , ("targets", state { targets = [(occurrence,4)] })
        , ("next occurrence", state { nextIssue = 2 })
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
  retired <- step at occurrence instruction initial
  check "retirement replaces the overwritten value" (getReg (regfile retired) R0 == RegVal (7,7))
  check "retirement advances PC without joining the previous PC" (getReg (regfile retired) R15 == StdVal 8)
  check "MEM rebase retains unrelated later writes" (getReg (regfile retired) R1 == RegVal (11,11))
  completed <- isDone occurrence retired
  check "exported completion agrees with architectural registers"
    (maybe False ((== regfile retired) . taskRegisters) completed)
  check "data-only LDM is not a control transfer" (not (branchInstr (Ldmfd (Reg SP) (Mrg [R0,R1]))))
  check "LDM PC is a control transfer" (branchInstr (Ldmfd (Reg SP) (Mrg [R0,PC])))
  occurrenceChecks
  pcOperandChecks
  cacheOwnershipChecks
  controlFetchChecks
  putStrLn "Pipeline exact-state preservation and sequential register retirement checks passed."

occurrenceChecks :: IO ()
occurrenceChecks = do
  let at = NodeL (Identifier 0 (Proc 1 "main" "main") Nothing)
      branch = B (Rel 0)
      older = InstructionOccurrence 0 0
      younger = InstructionOccurrence 0 1
      branchTask identity = (mkTask branch) {taskOccurrence = Just identity}
      fetched identity = AbsTaskState cost DI
        (Fetched (branchTask identity) (Map.singleton R15 (StdVal 4)))
      overlapping = state
        { coords = Coord (Vec.fromList [fetched older,fetched younger,idle]),
          targets = [(older,0),(younger,0)], nextIssue = 2 }
  flushed <- step at older branch overlapping
  let Coord surviving = coords flushed
      live = [taskOccurrence (pipelineTask (task slot)) | slot <- Vec.toList surviving,
              case task slot of Ready _ -> False; _ -> True]
  check "branch flush distinguishes overlapping occurrences at the same address" (live == [Just older])
  executed <- step at older branch flushed
  retired <- step at older branch executed
  completed <- isDone older retired
  check "the selected occurrence retires" (maybe False ((== Just older) . taskOccurrence) completed)
  unknown "same instruction and address cannot complete a different occurrence" (isDone younger retired)
  skipped <- try (step at younger branch overlapping >> pure ()) :: IO (Either SomeException ())
  check "a younger selected branch cannot flush an older pending occurrence" $
    case skipped of
      Left err -> "CONTROL FLOW UNKNOWN" `isInfixOf` displayException err
      Right () -> False

  -- Backward control flow puts a newer instruction at a smaller address.
  -- Competing EX tasks must retain issue order and resume a structural stall.
  let first = InstructionOccurrence 100 0
      second = InstructionOccurrence 0 1
      firstInstruction = Mov (Reg R0) (Con 7)
      secondInstruction = Mov (Reg R1) (Con 9)
      decoded identity instruction = AbsTaskState cost EX
        (Decoded ((mkTask instruction) {taskOccurrence = Just identity,
                                        taskNextPc = occurrenceAddress identity + 4})
                 (Map.singleton R15 (StdVal (occurrenceAddress identity + 4))))
      competing = state
        { coords = Coord (Vec.fromList [decoded first firstInstruction,
                                       decoded second secondInstruction,idle]), nextIssue = 2 }
  advanced <- step at first firstInstruction competing
  let Coord slots = coords advanced
  check "EX arbitration uses issue order rather than instruction address" $
    case Vec.toList slots of
      [AbsTaskState {stage = MEM, task = Executed a _},
       AbsTaskState {stage = EX, task = Stalled Structural b _},_] ->
        taskOccurrence a == Just first && taskOccurrence b == Just second
      _ -> False
  resumed <- step at first firstInstruction advanced
  let Coord resumedSlots = coords resumed
  check "a structural EX stall resumes without losing its occurrence" $
    or [taskOccurrence pending == Just second |
        AbsTaskState {stage = MEM, task = Executed pending _} <- Vec.toList resumedSlots]
  completedSecond <- step at second secondInstruction resumed >>= isDone second
  check "resumed occurrence commits its own instruction effect" $
    maybe False ((== RegVal (9,9)) . (`getReg` R1) . taskRegisters) completedSecond

pcOperandChecks :: IO ()
pcOperandChecks = do
  let at = NodeL (Identifier 16 (Proc 1 "main" "main") Nothing)
      instruction = Add (Reg R0) (Reg PC) (Reg R1)
      oldStub = Map.fromList [(R0,RegVal (0,0)), (R1,RegVal (3,3)), (R15,StdVal 0)]
      withSlot slot = state {coords = Coord (Vec.fromList [slot,idle,idle]),
        regfile = setReg (setReg registerFile R1 (RegVal (7,7))) R15 (StdVal 0), nextIssue = 8}
      fetched identity = AbsTaskState cost DI (Fetched
        ((mkTask instruction) {taskOccurrence = identity, taskNextPc = 68}) oldStub)
      selectedStub expected pipeline = case coords pipeline of
        Coord slots -> case [stub | slot <- Vec.toList slots,
                            Decoded pending stub <- [task slot],
                            taskOccurrence pending == Just expected] of
          [stub] -> pure stub
          _ -> fail "PC operand fixture did not reach the selected decode"
      semanticsUnknown label action = do
        result <- try (action >> pure ()) :: IO (Either SomeException ())
        check label $ case result of
          Left err -> "SEMANTICS UNKNOWN" `isInfixOf` displayException err
          Right () -> False
  -- Issue serials distinguish loop iterations; they do not alter the PC
  -- value supplied by an instruction at a fixed source address.
  forM_ [0,7] $ \serial -> do
    let identity = InstructionOccurrence 64 serial
        input = withSlot (fetched (Just identity))
    decoded <- step at identity instruction input
    stub <- selectedStub identity decoded
    check "first decode imports current ordinary registers and occurrence-local PC"
      (getRegStub stub R1 == RegVal (7,7) && getRegStub stub PC == StdVal 68)
    executed <- step at identity instruction decoded
    retired <- step at identity instruction executed
    check "PC arithmetic retires the occurrence-local result"
      (fromValue (getReg (regfile retired) R0) == (75,75) &&
       getReg (regfile retired) R15 == StdVal 68)

    stalled <- step at identity instruction input {cpsr = cpsrSetByName R1 0}
    let Coord waiting = coords stalled
    check "PC operand fixture reaches a genuine data-hazard decode stall"
      (or [taskOccurrence pending == Just identity |
           AbsTaskState {stage = DI, task = Stalled Data pending _} <- Vec.toList waiting])
    let released = stalled {cpsr = 0,
          regfile = setReg (setReg (regfile stalled) R1 (RegVal (19,19))) R15 (StdVal 444)}
    resumed <- step at identity instruction released
    retryStub <- selectedStub identity resumed
    check "decode retry refreshes ordinary operands while preserving the occurrence's PC"
      (getRegStub retryStub R1 == RegVal (19,19) && getRegStub retryStub R15 == StdVal 68)
    finished <- step at identity instruction resumed >>= step at identity instruction
    check "resumed arithmetic uses refreshed data and the original PC operand"
      (fromValue (getReg (regfile finished) R0) == (87,87) &&
       getReg (regfile finished) PC == StdVal 68)

  semanticsUnknown "decode without occurrence identity has explicit unknown semantics"
    (step at occurrence instruction (withSlot (fetched Nothing)))
  let overflowing = InstructionOccurrence (maxBound - 3) 0
  semanticsUnknown "unrepresentable fetched PC has explicit unknown semantics"
    (step at overflowing instruction (withSlot (fetched (Just overflowing))))
  let unaligned = InstructionOccurrence 2 0
  semanticsUnknown "unaligned occurrence has explicit unknown semantics"
    (step at unaligned instruction (withSlot (fetched (Just unaligned))))

  -- R15 is an input operand during decode and an explicit output of this
  -- instruction. Its computed retirement value must not be replaced by the
  -- occurrence-local source value.
  let identity = InstructionOccurrence 64 0
      jump = Mov (Reg PC) (Con 128)
      jumpTask = (mkTask jump) {taskOccurrence = Just identity, taskNextPc = 68}
      jumpInput = withSlot (AbsTaskState cost DI (Fetched jumpTask oldStub))
  decodedJump <- step at identity jump jumpInput
  executedJump <- step at identity jump decodedJump
  retiredJump <- step at identity jump executedJump
  completed <- isDone identity retiredJump
  check "an explicit PC destination retains its computed retirement target"
    (getReg (regfile retiredJump) R15 == StdVal 128 &&
     maybe False ((== 128) . taskNextPc) completed)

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
      fetchedOccurrence = InstructionOccurrence 4092 1
      initial = state { mem = memory, nextpc = 4092, targets = [(fetchedOccurrence,4096)] }
  actualHit <- step at fetchedOccurrence instruction initial
  check "a successful DI fetch commits its LRU hit" (mem actualHit == afterHit)
  actualMiss <- step at fetchedOccurrence instruction actualHit
  check "next miss starts from the committed hit state" (mem actualMiss == afterMiss)
  (classification,_,_) <- readMemInstrWord (mem actualMiss) 4088
  check "a genuinely evicted line cannot become a false must-hit" (fst classification == MR2)

  -- FI and recycled WB both seed a new fetch from global committed cache,
  -- even though their task snapshots below still contain empty caches.
  let oldDone = idle { stage = WB, task = Done (mkTask Nop) }
  fromWriteback <- step at fetchedOccurrence instruction initial
    { coords = Coord (Vec.fromList [oldDone,idle,idle]) }
  check "WB recycling uses current committed cache" (mem fromWriteback == afterHit)

  flushed <- step at (InstructionOccurrence 4088 0) (B (Rel 0)) initial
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

-- A CFG continuation is evidence to check, not a branch-prediction result.
-- The destination stays cold until the control instruction has retired its
-- own computed PC. Exercise both syntactic branches and ordinary PC writers.
controlFetchChecks :: IO ()
controlFetchChecks = do
  dataMemory <- writeMemWord bottom 64 (RegVal (32,32))
  let destinationInstruction = Mov (Reg R0) (Con 7)
      instructionMemory = (bottom :: Memory)
        { must = Array.listArray (0,4096) (repeat (OpCode (encode destinationInstruction))) }
      identity = InstructionOccurrence 0 1
      at = NodeL (Identifier 0 (Proc 1 "main" "main") Nothing)
      current = setReg registerFile R2 (StdVal 64)
      fetched instruction = AbsTaskState cost DI (Fetched
        ((mkTask instruction) {taskOccurrence = Just identity,
          taskRegisters = current, taskMemory = instructionMemory,
          taskShared = dataMemory}) (Map.singleton R15 (StdVal 4)))
      previouslyRetired = AbsTaskState cost WB (Done
        ((mkTask Nop) {taskOccurrence = Just (InstructionOccurrence 4 0)}))
      initial instruction = state
        { regfile = current, shared = dataMemory, mem = instructionMemory,
          nextpc = 4, nextIssue = 2,
          -- Deliberately disagree with the computed destination: only the
          -- enclosing CFG check may consume this supplied expectation.
          targets = [(identity,96)],
          coords = Coord (Vec.fromList [fetched instruction,previouslyRetired,idle]) }
      targetIsCold pipeline = do
        (classification,_,_) <- readMemInstrWord (mem pipeline) 32
        pure (fst classification /= HR1)
      withHistory pipeline = pipeline
        { simtime = 20, busytime = 19,
          coords = Coord (Vec.fromList
            [slot {property = (property slot) {finish = Just previous}} |
             (slot,previous) <- zip (case coords pipeline of Coord slots -> Vec.toList slots)
               [19,17,13]]) }
      history pipeline = case coords pipeline of
        Coord slots -> map (finish . property) (Vec.toList slots)
      idleOthers pipeline = case coords pipeline of
        Coord slots -> length [() | AbsTaskState {stage = FI, task = Ready pending} <- Vec.toList slots,
                                   taskOccurrence pending == Nothing] == 2
  forM_ [B (Rel 32), Bl (Rel 32), Mov (Reg PC) (Con 32),
         Ldr (Reg PC) (Ind R2), Ldmfd (Reg R2) (Mrg [PC])] $ \instruction -> do
    decoded <- step at identity instruction (withHistory (initial instruction))
    executed <- step at identity instruction decoded
    forM_ [decoded,executed] $ \pending -> do
      cold <- targetIsCold pending
      check (show instruction ++ ": unresolved control cannot warm its target") cold
      check (show instruction ++ ": unresolved control cannot redirect fetch") (nextpc pending == 4)
      check (show instruction ++ ": the control gate idles both Ready and old Done slots")
        (nextIssue pending == 2 && idleOthers pending)
    retired <- step at identity instruction executed
    forM_ [decoded,executed,retired] $ \boundary ->
      check (show instruction ++ ": gating and flushing retain every request-finish history")
        (history boundary == map Just [19,17,13] && busytime boundary == 19)
    cold <- targetIsCold retired
    check (show instruction ++ ": retirement does not also fetch its destination") cold
    check (show instruction ++ ": fetch uses the computed PC after retirement")
      (nextpc retired == 32 && getReg (regfile retired) R15 == StdVal 32)
    completed <- isDone identity retired
    check (show instruction ++ ": selected control occurrence completes")
      (maybe False ((== Just identity) . taskOccurrence) completed)
    fetchedTarget <- step at (InstructionOccurrence 32 2) destinationInstruction retired
    coldAfterFetch <- targetIsCold fetchedTarget
    check (show instruction ++ ": destination fetch starts on the following transfer")
      (not coldAfterFetch)

  -- An access issued before control selection has already changed the cache.
  -- Completing and then flushing that task must not roll its effect back.
  (_,_,afterAccess) <- readMemInstrWord instructionMemory 4
  let instruction = B (Rel 32)
      selected = AbsTaskState cost EX (Decoded
        ((mkTask instruction) {taskOccurrence = Just identity})
        (Map.singleton R15 (StdVal 4)))
      outstanding = AbsTaskState cost FI (Stalled Structural
        ((mkTask destinationInstruction) {taskOccurrence = Just (InstructionOccurrence 4 2),
          taskMemory = afterAccess, taskNextPc = 8})
        (Map.singleton R15 (StdVal 8)))
      inFlight = (initial instruction)
        { mem = afterAccess, nextpc = 8, nextIssue = 3, simtime = 22, busytime = 21,
          coords = Coord (Vec.fromList
            [selected {property = cost {finish = Just 13}},
             outstanding {property = cost {finish = Just 21}},
             idle {property = cost {finish = Just 7}}]) }
  flushed <- step at identity instruction inFlight
  check "control flushing preserves cache effects of an already issued access"
    (mem flushed == afterAccess)
  check "flushing a completed younger access preserves its service history"
    (history flushed == map Just [13,21,7] && busytime flushed == 21 &&
     nextIssue flushed == 3 && idleOthers flushed)
