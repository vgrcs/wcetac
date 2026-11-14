module ControlFlowTests (runControlFlowTests) where

import Control.Exception (SomeException, bracket, displayException, try)
import Control.Monad (foldM, forM_, unless)
import Control.Monad.State (evalStateT)
import Data.IORef (readIORef, writeIORef)
import Data.List (isInfixOf)
import qualified Data.Map as Map
import qualified Data.Vec as Vec
import System.Directory (createDirectory, getTemporaryDirectory, removeFile,
                         removePathForcibly, withCurrentDirectory)
import System.IO (hClose, openBinaryTempFile)
import System.Timeout (timeout)
import Analyzer.Analysis
import Analyzer.ARM5StagePipeline ()
import Analyzer.Certificate
import Analyzer.ILP (convert)
import qualified Analyzer.IR as IR
import Analyzer.Interpreter (PipelineExecution (..), simulateAlternatives)
import Analyzer.Label
import Analyzer.Lattice (Lattice (bottom))
import Analyzer.PipelineModel (WCET, FiveStagePipeline (executeInstr), lrServerOff, prepareBranch, pipelineTask)
import Analyzer.Semantics (Expr (..), Rel (..), St (..))
import Analyzer.Serializer (sameEvidence)
import Analyzer.ValueAbstraction (Control (back), Value (..), toInt32)
import Arm.Assembler (asmString)
import Arm.CPU
import Arm.Instruction
import Arm.Loader (loadProgram)
import Arm.Memory (readMemInstrWord)
import Arm.Operand (Operand (Reg, Con, Mrg))
import qualified Arm.Operand as Operand
import Arm.Pipeline
import Arm.Register (fromValue, getReg, getRegStub, setReg)
import Arm.RegisterName

type Result = (Relations WCET,Relations WCET,Relations WCET,Invs (CPU WCET),EdgeCount,EdgeCount)

source :: [String] -> String
source body = unlines $
  ["\t.text","\t.align 2","\t.global main","\t.type main, %function","main:",
   "\tmov ip, sp","\tstmfd sp!, {fp, ip, lr, pc}",
   "\tsub fp, ip, #4","\tsub sp, sp, #4"] ++ map ('\t':) body ++
  ["\tsub sp, fp, #12","\tldmfd sp, {fp, sp, pc}","\t.size main, .-main"]

check :: String -> Bool -> IO ()
check description condition = unless condition (fail description)

analyze :: ReductionMode -> String -> IO Result
analyze mode input = do
  result <- timeout 10000000 (analysisWithLimit 2000 input Nothing mode)
  maybe (fail "control-flow analysis timed out") pure result

relation :: Integer -> Integer -> Expr -> Rel (St (CPU WCET))
relation from to expression = Rel (bare to, expression, bare from)
  where bare point = St (NodeL (Identifier point (Proc 1 "main" "main") Nothing))
                       Map.empty Map.empty (0,0)

core :: CPU WCET -> Core WCET
core cpu = multi cpu Map.! snd (active cpu)

endpoint :: CPU WCET -> PState WCET
endpoint cpu = case pipeline (core cpu) of
  [state] -> state
  _ -> error "control-flow fixture requires one live state"

one :: Rel (St (CPU WCET)) -> CPU WCET -> IO (PipelineExecution WCET)
one transfer cpu = do
  results <- simulateAlternatives transfer [cpu]
  case results of
    [result] -> pure result
    _ -> fail "control-flow fixture lost its single alternative"

partitions :: [a] -> [[[a]]]
partitions [] = [[]]
partitions values = [take count values : rest |
  count <- [1 .. length values], rest <- partitions (drop count values)]

block :: [Instruction] -> Expr
block [instruction] = Exec instruction
block (instruction:rest) = Cons instruction (block rest)
block [] = error "empty control-flow fixture block"

runGroups :: CPU WCET -> [[Instruction]] -> IO (CPU WCET)
runGroups initial groups = snd <$> foldM run (0,initial) groups
  where run (point,cpu) instructions = do
          let destination = point + toInteger (length instructions)
          result <- one (relation point destination (block instructions)) cpu
          pure (destination, executionLive result)

-- The route bit is chosen at the CFG branch, after a warm-cache pipeline can
-- already have decoded that branch while retiring its predecessor. Its saved
-- CPSR must therefore use the selected incoming abstract guard environment.
testGuardSelection :: IO ()
testGuardSelection = bracket (readIORef lrServerOff) (writeIORef lrServerOff) $ \_ ->
  forM_ [False,True] $ \tdm -> do
    writeIORef lrServerOff tdm
    forM_ [(0,0),(0,1)] $ \input -> do
      parsed <- asmString (unlines
        ["\t.text", "\t.align 2", "\t.global main", "\t.type main, %function", "main:"
        ,"\tcmp r0, #0", "\tmov r1, #1", "\tmov r2, #2", "\tbeq .Ltake"
        ,"\tmov r3, #3", ".Ltake:", "\tmov r4, #4", "\tmov r5, #5"
        ,"\tmov r6, #6", "\t.size main, .-main"])
      (_,program) <- either pure (fail . show) parsed
      loaded <- loadProgram program bottom :: IO (CPU WCET)
      let cold = endpoint loaded
      warm <- foldM (\memory address -> do
        (_,_,updated) <- readMemInstrWord memory address
        pure updated) (mem cold) [0,4..28]
      let initial = loaded {multi = Map.adjust
            (\current -> current {registers = setReg (registers current) R0 (RegVal input),
                                  instrMem = warm, pipeline = [cold {mem = warm}]})
            (snd (active loaded)) (multi loaded)}
          prefix = [Cmp (Reg R0) (Con 0), Mov (Reg R1) (Con 1), Mov (Reg R2) (Con 2)]
          branch = Beq (Operand.Rel 8)
      reference <- runGroups initial (map (:[]) prefix)
      forM_ (partitions prefix) $ \groups -> do
        incoming <- runGroups initial groups
        check "prefix grouping changed the pending guard or its resources"
          (sameEvidence incoming reference)
        let before = endpoint incoming
            Coord slots = coords before
            guards = [slot | slot <- Vec.toList slots,
                      Decoded pending _ <- [task slot], taskInstr pending == branch]
        check "warm-cache guard fixture did not reach EX before route selection"
          (case guards of [_] -> True; _ -> False)
        forM_ [False,True] $ \complementary -> do
          selected <- if complementary then setCompl incoming else pure incoming
          result <- one (relation 3 (if complementary then 4 else 5) (Exec branch)) selected
          let live = executionLive result
              regs = registers (core live)
              feasible = not complementary || input == (0,1)
          check "guard used a stale decoded route instead of the selected alternative"
            (fromValue (getReg regs R15) ==
               if complementary then (16,16) else (20,20))
          check "guard feasibility changed when a branch was decoded ahead of its CFG transfer"
            (infeasiblePath regs == not feasible)
          check "branch flush committed an instruction fetched from the sequential fall-through"
            (getReg regs R3 == Bottom)
          whenFeasible feasible $ do
            let expectedValue = if complementary then 1 else 0
                (lower,upper) = fromValue (getReg regs R0)
                selectedProjection = case getReg regs CPSR of
                  CtrVal status -> Map.lookup R0 (back status)
                  _ -> Nothing
            -- The derived branch transformer records the selected comparison
            -- projection in CPSR.back; it does not assign the compared register.
            check "guard did not retain its selected comparison projection"
              (selectedProjection == Just (RegVal (expectedValue,expectedValue)))
            check "guard register state excluded the selected concrete value"
              (lower <= expectedValue && expectedValue <= upper)
            following <- one
              (if complementary then relation 4 5 (Exec (Mov (Reg R3) (Con 3)))
                                else relation 5 6 (Exec (Mov (Reg R4) (Con 4)))) live
            check "guard selected the wrong subsequent instruction"
              (getReg (registers (core (executionLive following)))
                (if complementary then R3 else R4) == RegVal
                  (if complementary then (3,3) else (4,4)))

        -- Exercise a guard whose EX allocation has already happened. Rebinding
        -- the selected guard environment must preserve that timing observation
        -- and every unrelated pipeline slot; it must not invent a new cycle.
        case guards of
          [guard] -> case task guard of
            Decoded pending stub -> do
              executed <- executeInstr (property guard) False pending stub
              let replace slot | task slot == task guard = executed
                               | otherwise = slot
                  alreadyExecuted = before {coords = Coord (Vec.map replace slots)}
              selected <- setCompl incoming
              let selectedState = alreadyExecuted {regfile = registers (core selected)}
              occurrence <- maybe (fail "decoded branch has no occurrence") pure (taskOccurrence pending)
              -- Preparation refines an existing guard allocation. It must not
              -- invent an EX round or erase work in any supported input phase.
              forM_ [("fetched", DI, Fetched pending stub),
                     ("decoded", EX, Decoded pending stub),
                     ("data-stalled", DI, Stalled Data pending stub),
                     ("fetch-stalled", FI, Stalled Structural pending stub),
                     ("executed", MEM, task executed)] $ \(name, phase, guardState) -> do
                let phaseGuard = guard {stage = phase, task = guardState}
                    install slot | task slot == task guard = phaseGuard
                                 | otherwise = slot
                    phaseInput = before {regfile = registers (core selected),
                                         coords = Coord (Vec.map install slots)}
                phaseOutput <- prepareBranch occurrence phaseInput
                let Coord phaseSlots = coords phaseOutput
                    rebound = [slot | slot <- Vec.toList phaseSlots,
                              taskOccurrence (pipelineTask (task slot)) == Just occurrence]
                check (name ++ " preparation changed the surrounding state")
                  (sameEvidence (phaseOutput {coords = coords phaseInput}) phaseInput)
                check (name ++ " preparation changed an unrelated slot")
                  (and (zipWith (\old new ->
                    taskOccurrence (pipelineTask (task old)) == Just occurrence || sameEvidence old new)
                    (Vec.toList (case coords phaseInput of Coord xs -> xs)) (Vec.toList phaseSlots)))
                case rebound of
                  [slot] -> do
                    check (name ++ " preparation changed phase or elapsed work")
                      (stage slot == phase && sameEvidence (property slot) (property phaseGuard))
                    check (name ++ " preparation changed immutable instruction identity")
                      (taskInstr (pipelineTask (task slot)) == taskInstr pending &&
                       taskOccurrence (pipelineTask (task slot)) == taskOccurrence pending)
                    check (name ++ " preparation did not import the selected register environment")
                      (sameEvidence (taskRegisters (pipelineTask (task slot))) (registers (core selected)))
                  _ -> fail (name ++ " preparation lost or duplicated the selected occurrence")
              prepared <- prepareBranch occurrence selectedState
              let Coord preparedSlots = coords prepared
                  changed = [slot | slot <- Vec.toList preparedSlots,
                             Executed current _ <- [task slot],
                             taskOccurrence current == taskOccurrence pending]
              check "re-evaluating a selected guard altered its allocation clock"
                (simtime prepared == simtime selectedState)
              check "re-evaluating a selected guard changed unrelated pipeline state"
                (sameEvidence (prepared {coords = coords selectedState}) selectedState &&
                 and (zipWith (\old new -> task old == task executed || sameEvidence old new)
                       (Vec.toList (case coords selectedState of Coord xs -> xs))
                       (Vec.toList preparedSlots)))
              case changed of
                [rebound] -> case task rebound of
                  Executed _ reboundStub -> do
                    check "re-evaluating a selected guard charged EX twice"
                      (sameEvidence (property rebound) (property executed))
                    check "executed guard retained its previously selected target"
                      (fromValue (getRegStub reboundStub R15) == (16,16))
                  _ -> fail "guard preparation lost its executed task"
                _ -> fail "guard preparation lost or duplicated its occurrence"
            _ -> fail "guard fixture lost its decoded task"
          _ -> fail "guard fixture has no unique decoded branch"
  where whenFeasible True action = action
        whenFeasible False _ = pure ()

-- Reduction is composition of adjacent straight-line instruction transformers.
-- Neither equal counts nor a Cons wrapper authorizes crossing control edges.
testReductionBoundaries :: IO ()
testReductionBoundaries = do
  let mov0 = Mov (Reg R0) (Con 0)
      mov1 = Mov (Reg R1) (Con 1)
      first = relation 0 1 (Exec mov0)
      next = relation 1 2 (Exec mov1)
      reduce a b = evalStateT (IR.transform (IR.Seq (IR.Leaf a) (IR.Leaf b)))
        (IR.TransformState Map.empty False)
  adjacent <- reduce first next
  check "reduction failed to compose adjacent straight-line instructions"
    (length (IR.toList adjacent) == 1)
  forM_ [ (first, relation 2 3 (Exec mov1))
        , (relation 0 7 (Exec mov0), next)
        , (first, relation 1 (-1) (Exec (Ldmfd (Reg SP) (Mrg [FP,SP,PC]))))
        , (relation 0 2 (Cons mov0 (Exec (B (Operand.Rel 4)))), relation 2 3 (Exec mov1))
        ] $ \(left,right) -> do
    preserved <- reduce left right
    check "reduction crossed a non-adjacent or control-flow boundary"
      (length (IR.toList preserved) == 2)

-- Source spelling must not change procedure entry recognition, call/return
-- contexts or register effects. Both procedures exercise the prologue matcher.
testAliasPrograms :: IO ()
testAliasPrograms = forM_ [NotReduced,Reduced] $ \mode -> do
  let program [fp,ip,sp,lr,pc,sl] = unlines $
        ["\t.text", "\t.align 2", "\t.global main"] ++
        procedure "main" ["mov " ++ sl ++ ", #7", "bl helper", "add r0, r0, " ++ sl] ++
        procedure "helper" ["mov r0, #3"]
        where
          procedure name body =
            ["\t.type " ++ name ++ ", %function", name ++ ":",
             "\tmov " ++ ip ++ ", " ++ sp,
             "\tstmfd " ++ sp ++ "!, {" ++ fp ++ ", " ++ ip ++ ", " ++ lr ++ ", " ++ pc ++ "}",
             "\tsub " ++ fp ++ ", " ++ ip ++ ", #4",
             "\tsub " ++ sp ++ ", " ++ sp ++ ", #4"] ++ map ('\t':) body ++
            ["\tsub " ++ sp ++ ", " ++ fp ++ ", #12",
             "\tldmfd " ++ sp ++ ", {" ++ fp ++ ", " ++ sp ++ ", " ++ pc ++ "}",
             "\t.size " ++ name ++ ", .-" ++ name]
      program _ = error "alias fixture requires six register spellings"
  (_,_,_,aliased,aliasCounts,aliasReduced) <- analyze mode
    (program ["fp","ip","sp","lr","pc","sl"])
  (_,_,_,canonical,canonicalCounts,canonicalReduced) <- analyze mode
    (program ["r11","r12","r13","r14","r15","r10"])
  check "register spelling changed complete execution evidence"
    (sameEvidence aliased canonical)
  check "register spelling changed source or reduced edge counts"
    (aliasCounts == canonicalCounts && aliasReduced == canonicalReduced)
  case Map.lookup (-1) canonical of
    Just terminal -> check "canonical-register procedure calls lost their result"
      (getReg (registers (core (value terminal))) R0 == RegVal (10,10))
    Nothing -> fail "canonical-register program did not complete its root return"

-- Exercise every supported predicated-move operand form through assembly,
-- encoding, CFG construction, the actual pipeline and normal procedure return.
-- Each selected predicate assigns 7; the following add consumes that write.
testAluPrograms :: IO ()
testAluPrograms = forM_ [NotReduced,Reduced] $ \mode -> do
  let predicates = [("moveq",2),("movne",1),("movlt",3),
                    ("movge",1),("movls",3),("movhi",1)]
      assignments = concat
        [["mov sl, #1", "cmp r4, #" ++ show compared,
          name ++ " r10, " ++ operand, "add r6, r6, sl"]
        | (name,compared) <- predicates, operand <- ["#7","r5"]]
      body = ["mov r4, #2","mov r5, #7","mov r6, #0"] ++ assignments ++
        ["mvn r0, #0", "bic r0, r0, #3", "mvn r1, r0",
         "bic r2, r1, r1", "add r0, r6, r1", "add r0, r0, r2"]
  (_,_,_,nodes,counts,_) <- analyze mode (source body)
  case Map.lookup (-1) nodes of
    Just terminal -> do
      let regs = registers (core (value terminal))
      check "source ALU program lost a conditional write or the following dependency"
        (getReg regs R6 == RegVal (84,84) && getReg regs R0 == RegVal (87,87))
      check "source MVN/BIC register and immediate forms computed a wrong result"
        (getReg regs R1 == RegVal (3,3) && getReg regs R2 == RegVal (0,0))
    Nothing -> fail "source ALU program failed to complete"
  let returnPoint = toInteger (length body) + 5
      expected = Map.fromList ([((i,i+1),TopL 1) | i <- [0..returnPoint-1]] ++
                               [((returnPoint,-1),TopL 1)])
  check "ALU source program omitted or duplicated a source transfer"
    (Map.filter (/= TopL 0) counts == expected)

-- A valid CMP with [-1,2] against 1 admits both successors of every branch supported by
-- the source frontend. The unsigned BLS case distinguishes -1 from signed LT.
-- These fixtures start from ordinary register values and produce the control
-- value by executing CMP; no synthetic comparison masks stand in for it.
branchPredicates :: [(String, Operand.Operand -> Instruction, Integer -> Bool)]
branchPredicates =
  [("beq", Beq, (== 1)), ("bne", Bne, (/= 1)),
   ("bgt", Bgt, (> 1)), ("blt", Blt, (< 1)),
   ("bge", Bge, (>= 1)), ("ble", Ble, (<= 1)),
   ("bls", Bls, (\value -> value >= 0 && value <= 1))]

testComplementaryGuards :: IO ()
testComplementaryGuards = forM_ branchPredicates $ \(name,constructor,predicate) ->
  forM_ [False,True] $ \overwrite -> do
    let lastPrefix = if overwrite then Mov (Reg R0) (Con 77)
                                 else Mov (Reg R2) (Con 2)
        prefix = [Cmp (Reg R0) (Con 1), Mov (Reg R1) (Con 1), lastPrefix]
        branch = constructor (Operand.Rel 8)
    parsed <- asmString (unlines
      ["\t.text", "\t.align 2", "\t.global main", "\t.type main, %function", "main:"
      ,"\tcmp r0, #1", "\tmov r1, #1"
      ,if overwrite then "\tmov r0, #77" else "\tmov r2, #2"
      ,"\t" ++ name ++ " .Ltake", "\tmov r3, #3", ".Ltake:"
      ,"\tmov r4, #4", "\tmov r5, #5", "\tmov r6, #6"
      ,"\t.size main, .-main"])
    (_,program) <- either pure (fail . show) parsed
    loaded <- loadProgram program bottom :: IO (CPU WCET)
    let initial = loaded {multi = Map.adjust
          (\current -> current {registers = setReg (registers current) R0 (RegVal (fromInteger (-1),2))})
          (snd (active loaded)) (multi loaded)}
    incoming <- runGroups initial (map (:[]) prefix)
    forM_ [False,True] $ \complementary -> do
      selected <- if complementary then setCompl incoming else pure incoming
      result <- one (relation 3 (if complementary then 4 else 5) (Exec branch)) selected
      let regs = registers (core (executionLive result))
          projection = case getReg regs CPSR of
            CtrVal status -> Map.lookup R0 (back status)
            _ -> Nothing
          selectedValues = filter (\n -> predicate n /= complementary) [-1,0,1,2]
      check (name ++ " discarded a feasible CMP-produced complementary path")
        (not (infeasiblePath regs))
      check (name ++ " selected the wrong complementary continuation")
        (fromValue (getReg regs R15) ==
           if complementary then (16,16) else (20,20))
      if overwrite
        then check (name ++ " restored a stale comparison projection after a write")
          (getReg regs R0 == RegVal (77,77) && projection == Nothing)
        else check (name ++ " projection excluded a concrete value satisfying its guard")
          (case projection of
             Just projected -> let (lo,hi) = fromValue projected
                               in all (\n -> toInt32 lo <= n && n <= toInt32 hi) selectedValues
             Nothing -> True)

-- A source diamond records 1 (fall-through) or 2 (taken). Writing SL after
-- comparing R10 must invalidate only that saved register restriction; the
-- comparison flags still describe the earlier operands. Negative input makes
-- BLS exercise unsigned order independently of BLT's signed order.
testBranchPrograms :: IO ()
testBranchPrograms = forM_ [NotReduced,Reduced] $ \mode ->
  forM_ branchPredicates $ \(name,_,predicate) -> do
    forM_ [-1,0,1,2] $ \input -> do
      let body =
            [if input == -1 then "mvn r10, #0" else "mov r10, #" ++ show input,
             "cmp r10, #1", "mov sl, #77", name ++ " .Ltake",
             "mov r0, #1", "b .Ljoin", ".Ltake:", "mov r0, #2",
             ".Ljoin:", "add r8, r0, sl"]
          expected = if predicate input then 2 else 1
      (_,_,_,nodes,_,_) <- analyze mode (source body)
      case Map.lookup (-1) nodes of
        Just terminal -> do
          let regs = registers (core (value terminal))
          check (name ++ " source CFG selected an incorrect comparison outcome for " ++ show input)
            (getReg regs R0 == RegVal (expected,expected))
          check (name ++ " source branch narrowed a register written after CMP")
            (getReg regs R8 == RegVal (77+expected,77+expected) &&
             getReg regs R10 == RegVal (77,77))
        Nothing -> fail (name ++ " source branch program failed to complete")

    -- The ordinary initialized source machine has no preceding comparison here.
    -- A missing comparison must not become an accepted pair of infeasible edges.
    unknown <- try (analyze mode (source
      [name ++ " .Ltake", "mov r0, #1", ".Ltake:", "mov r1, #2"]))
      :: IO (Either SomeException Result)
    check (name ++ " without CMP did not produce explicit Unknown")
      (case unknown of
         Left err -> "SEMANTICS UNKNOWN: conditional branch requires comparison flags" `isInfixOf` displayException err
         Right _ -> False)

-- Each branch chooses a concrete, initialized input. Decimal accumulation makes
-- omitted, duplicated or reordered diamonds visible in the final register. The
-- first fixture preserves the source witness that originally failed while
-- composing three guards; two smaller diamonds already exhibit the same fault.
-- These checks exercise graph construction as well as pipeline execution.
testComposedBranchPrograms :: IO ()
testComposedBranchPrograms = forM_ [NotReduced,Reduced] $ \mode -> do
  let completed description body expected = do
        (_,_,_,nodes,_,_) <- analyze mode (source body)
        case Map.lookup (-1) nodes of
          Just terminal -> do
            let regs = registers (core (value terminal))
            forM_ expected $ \(register,result) ->
              check (description ++ " changed " ++ show register ++ " in " ++ show mode)
                (getReg regs register == RegVal (result,result))
          Nothing -> fail (description ++ " did not reach the root return in " ++ show mode)
      diamond index input =
        [if input == -1 then "mvn r10, #0" else "mov r10, #" ++ show input,
         "cmp r10, #0", "mov sl, #77", "beq .Ltake" ++ show index,
         "mov r0, #1", "b .Ljoin" ++ show index,
         ".Ltake" ++ show index ++ ":", "mov r0, #2",
         ".Ljoin" ++ show index ++ ":", "mul r6, r6, r7",
         "add r6, r6, r0", "add r8, r8, sl"]
      consecutive inputs = ["mov r6, #0", "mov r7, #10", "mov r8, #0"] ++
        concat (zipWith diamond [0 :: Int ..] inputs)
      pathNumber = foldl (\number input -> 10 * number + if input == 0 then 2 else 1) 0
  completed "original three-diamond witness" (consecutive [-1,0,1 :: Int])
    [(R6,121),(R8,231),(R10,77)]
  forM_ [[first,second] | first <- [0,1], second <- [0,1]] $ \inputs ->
    completed ("two consecutive diamonds " ++ show inputs) (consecutive inputs)
      [(R6,pathNumber inputs),(R8,154),(R10,77)]
  forM_ [[first,second,third] | first <- [0,1], second <- [0,1], third <- [0,1]] $ \inputs ->
    completed ("three consecutive diamonds " ++ show inputs) (consecutive inputs)
      [(R6,pathNumber inputs),(R8,231),(R10,77)]

  -- Both outer arms contain a diamond. Their different lengths and distinct
  -- inner continuations expose accidental suffix sharing across nested guards.
  forM_ [(outer,inner) | outer <- [0,1], inner <- [0,1]] $ \(outer,inner) -> do
    let body =
          ["mov r0, #" ++ show outer, "mov r1, #" ++ show inner,
           "cmp r0, #0", "beq .LouterTaken",
           "cmp r1, #0", "beq .LleftTaken",
           "mov r6, #1", "b .LleftJoin",
           ".LleftTaken:", "mov r6, #2",
           ".LleftJoin:", "add r6, r6, #10", "b .LouterJoin",
           ".LouterTaken:", "cmp r1, #0", "beq .LrightTaken",
           "mov r6, #1", "add r6, r6, #3", "b .LrightJoin",
           ".LrightTaken:", "mov r6, #2",
           ".LrightJoin:", "add r6, r6, #20",
           ".LouterJoin:", "add r6, r6, #100"]
        expected = 100 + if outer == 0 then 20 + if inner == 0 then 2 else 4
                                      else 10 + if inner == 0 then 2 else 1
    completed ("nested unequal diamonds " ++ show (outer,inner)) body [(R6,expected)]

  -- Each branch skips its optional body directly to a shared continuation.
  -- Empty arms must still contribute their selected guard transfer exactly once.
  forM_ [0,1] $ \input -> do
    let body =
          ["mov r6, #10", "mov r0, #" ++ show input,
           "cmp r0, #0", "beq .LfirstJoin", "add r6, r6, #1",
           ".LfirstJoin:", "add r6, r6, #10",
           "cmp r0, #1", "beq .LsecondJoin", "add r6, r6, #2",
           ".LsecondJoin:", "add r6, r6, #100"]
    completed ("consecutive empty arms " ++ show input) body
      [(R6,if input == 0 then 122 else 121)]

runControlFlowTests :: IO ()
runControlFlowTests = bracket temporary removePathForcibly $ \directory ->
  withCurrentDirectory directory $ do
    testGuardSelection
    testReductionBoundaries
    testAliasPrograms
    testAluPrograms
    testComplementaryGuards
    testBranchPrograms
    testComposedBranchPrograms
    forM_ [NotReduced,Reduced] $ \mode -> do
      -- Data-only LDM must continue to the following instructions. The old
      -- frontend classified every LDMFD as a procedure return.
      (_,_,_,nodes,counts,_) <- analyze mode (source
        ["mov r0, #7","str r0, [sp]","ldmfd sp, {r0}","mov r0, #0"])
      let expected = Map.fromList ([((i,i+1),TopL 1) | i <- [0..8]] ++ [((9,-1),TopL 1)])
      check "data-only LDM truncated the concrete instruction trace"
        (Map.filter (/= TopL 0) counts == expected)

      -- A syntactic root-return edge cannot turn a corrupted saved return
      -- address into the expected root sentinel.
      invalid <- try (analyze mode (source ["mov r0, #4","str r0, [fp, #-4]"]))
        :: IO (Either SomeException Result)
      check "a mismatched computed return target was accepted"
        (case invalid of Left err -> "CONTROL FLOW UNKNOWN" `isInfixOf` displayException err; _ -> False)

      -- Every return redirect must survive extraction into LP timing evidence.
      let contexts = [NodeL (Identifier p (Proc 1 "main" "main") Nothing) | p <- [11,23]]
      converted <- mapM (\(point,node) -> convert point node {redirect=Just contexts}) (Map.toList nodes)
      let properties = concat converted
      check "redirect test has no completion evidence" (not (null properties))
      check "timing extraction discarded a possible return context"
        (all ((== Just contexts) . connections) properties)
    putStrLn "Control-flow checks passed (CMP-produced complementary guards, source predicates, consecutive and nested branches, selected guards, reduction boundaries, data LDM, actual return target, complete redirects)."
  where
    temporary = do
      base <- getTemporaryDirectory
      (path,handle) <- openBinaryTempFile base "wcetac-control-flow"
      hClose handle
      removeFile path
      createDirectory path
      pure path
