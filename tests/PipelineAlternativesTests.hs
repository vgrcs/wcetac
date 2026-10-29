module PipelineAlternativesTests (runPipelineAlternativesTests) where

import Control.Exception (SomeException, bracket, displayException, try)
import Control.Monad (forM_, unless)
import Control.Monad.State (runStateT)
import Data.IORef (readIORef, writeIORef)
import Data.List (isInfixOf, sort)
import qualified Data.Map as Map
import qualified Data.Vec as Vec
import System.Directory (createDirectory, getTemporaryDirectory, removeFile,
                         removePathForcibly, withCurrentDirectory)
import System.IO (hClose, openBinaryTempFile)
import System.Timeout (timeout)

import Analyzer.Analysis (defaultCFG)
import Analyzer.ARM5StagePipeline ()
import Analyzer.Certificate
import Analyzer.Frontier (exploreAlternatives, exploreAlternativesWithTiming)
import Analyzer.Interpreter (PipelineExecution (..), PipelineHistory (..),
                             FrontierTransfer (..), simulateAlternatives, transfFrontiers)
import qualified Analyzer.IR as IR
import Analyzer.Label
import Analyzer.Lattice
import Analyzer.PipelineModel (WCET (..), lrServerOff)
import Analyzer.RelationalAbs (abstractProgram, table)
import Analyzer.Semantics
import Analyzer.Serializer (sameEvidence)
import Analyzer.ValueAbstraction
import Arm.Assembler (asmString)
import Arm.CPU
import Arm.Instruction
import Arm.Loader (loadProgram)
import Arm.Memory
import Arm.Operand (Operand (Reg, Con, Ind, Mrg))
import Arm.Pipeline
import Arm.Program (SectionType (Code), instructions)
import Arm.Register
import Arm.RegisterName

check :: String -> Bool -> IO ()
check label condition = unless condition (fail ("pipeline alternatives regression: " ++ label))

bounded :: String -> IO a -> IO a
bounded label action = do
  result <- timeout (20 * 1000000) action
  maybe (fail (label ++ ": test timed out")) pure result

expectUnknown :: String -> String -> IO a -> IO ()
expectUnknown label required action = do
  -- In particular, a missing source must not recurse indefinitely in read.
  result <- timeout (2 * 1000000) (try (action >> pure ()) :: IO (Either SomeException ()))
  check (label ++ ": failed to report the expected inconclusive result") $
    case result of
      Just (Left problem) -> required `isInfixOf` displayException problem
      _ -> False

nodeLabel :: Integer -> Label
nodeLabel point = NodeL (Identifier point (Proc 1 "main" "main") Nothing)

bare :: Integer -> St (CPU WCET)
bare point = St (nodeLabel point) Map.empty Map.empty (0,0)

relation :: Integer -> Expr -> Rel (St (CPU WCET))
relation end expression = Rel (bare end, expression, bare 0)

core :: CPU WCET -> Core WCET
core cpu = multi cpu Map.! snd (active cpu)

withRegister :: RegisterName -> Value -> CPU WCET -> CPU WCET
withRegister register value cpu = cpu {multi = Map.adjust
  (\current -> current {registers = setReg (registers current) register value})
  (snd (active cpu)) (multi cpu)}

valueOf :: RegisterName -> CPU WCET -> Interval
valueOf register = fromValue . flip getReg register . registers . core

assembly :: [String] -> String
assembly body = unlines $
  ["\t.text", "\t.align 2", "\t.global main", "\t.type main, %function", "main:"] ++
  map ('\t':) body ++ ["\t.size main, .-main"]

load :: String -> IO (CPU WCET)
load source = do
  parsed <- asmString source
  (_, program) <- either pure (fail . show) parsed
  loadProgram program bottom

-- Values in unrelated words are deliberate sentinels. Joining the two outer
-- memories or register files before simulation creates spurious load results.
testCorrelatedLoads :: IO ()
testCorrelatedLoads = bounded "correlated load alternatives" $ do
  initial <- load (assembly ["ldr r0, [r1]", "mov r2, #2", "mov r3, #3", "mov r4, #4"])
  memoryA <- writeMemWord bottom 32 (RegVal (10,10)) >>= \memory ->
    writeMemWord memory 36 (RegVal (999,999))
  memoryB <- writeMemWord bottom 32 (RegVal (999,999)) >>= \memory ->
    writeMemWord memory 36 (RegVal (20,20))
  let a = (withRegister R1 (StdVal 32) initial) {memory = memoryA}
      b = (withRegister R1 (StdVal 36) initial) {memory = memoryB}
      transfer = relation 1 (Exec (Ldr (Reg R0) (Ind R1)))
  forward <- simulateAlternatives transfer [a,b]
  backward <- simulateAlternatives transfer [b,a]
  let cpus = map executionLive forward
      signature cpu = (valueOf R1 cpu, valueOf R0 cpu)
  check "both complete CPU alternatives have successors" (length cpus == 2)
  check "loads preserve the correlation of addresses and memory"
    (sort (map signature cpus) == [((32,32),(10,10)), ((36,36),(20,20))])
  check "each load successor keeps exactly one live endpoint"
    (all ((== 1) . length . pipeline . core) cpus)
  check "each load records one completed instruction"
    (all ((== 1) . length . pipelineSnapshots . executionHistory) forward)
  check "input order cannot change successors or their timing evidence"
    (length backward == length forward &&
     and (zipWith (\left right -> sameEvidence (executionLive left) (executionLive right) &&
                   sameEvidence (pipelineSnapshots (executionHistory left))
                                (pipelineSnapshots (executionHistory right)))
                  forward (reverse backward)))
  check "first successor retains its own complete memory" (memory (head cpus) == memoryA)
  check "second successor retains its own complete memory" (memory (last cpus) == memoryB)

-- These snapshots are consecutive events in one execution. Reusing them as
-- future alternatives would execute the next instruction from an old r0=1.
testHistoryEndpoints :: IO ()
testHistoryEndpoints = bounded "history is not a live alternative" $ do
  initial <- load (assembly
    ["mov r0, #1", "mov r0, #2", "mov r1, r0", "mov r3, #3", "mov r4, #4"])
  let transfer = relation 3
        (Cons (Mov (Reg R0) (Con 1))
          (Cons (Mov (Reg R0) (Con 2)) (Exec (Mov (Reg R1) (Reg R0)))))
  executions <- simulateAlternatives transfer [initial]
  check "a sequential block yields one continuation" (length executions == 1)
  let result = head executions
      live = executionLive result
      snapshots = pipelineSnapshots (executionHistory result)
  check "all three sequential completions remain in chronological evidence"
    (length snapshots == 3 &&
     map (fromValue . flip getReg R0 . regfile) snapshots == [(1,1),(2,2),(2,2)])
  check "the architectural result is the final sequential state"
    (valueOf R0 live == (2,2) && valueOf R1 live == (2,2))
  check "only the endpoint remains resumable"
    (pipeline (core live) == [last snapshots])

-- A synthetic pair of valid idle pipeline states exercises the real transfer:
-- one starts earlier but must fetch from memory; the other starts later with
-- the first instruction cached. No claim is made that the default loader's
-- single initial state reaches both members of this pair in one program.
-- Choosing by elapsed time would lose the later completion of the first.
testTimingReversal :: IO ()
testTimingReversal = bounded "elapsed cost does not determine future cost" $
  bracket (readIORef lrServerOff) (writeIORef lrServerOff) $ \_ -> do
    writeIORef lrServerOff False
    initial <- load (assembly ["mov r0, #1", "mov r2, #2", "mov r3, #3", "mov r4, #4"])
    cold <- case pipeline (core initial) of
      [current] -> pure current
      _ -> fail "timing reversal fixture has no unique initial state"
    (_,_,warmMemory) <- readMemInstrWord (mem cold) 0
    let warm = cold {simtime = 1, mem = warmMemory}
        warmCPU = initial {multi = Map.adjust
          (\current -> current {instrMem = warmMemory, pipeline = [warm]})
          (snd (active initial)) (multi initial)}
        idleClock current = case coords current of
          Coord slots -> all (\slot ->
            let cost = property slot in
            stage slot == FI && taskcycles cost == 0 && arrival cost == Nothing &&
            finish cost == Just 0 && delay cost == 0 && not (busy cost) &&
            case task slot of Ready _ -> True; _ -> False) (Vec.toList slots)
    -- Neither state has issued a request yet. There is no pending deadline
    -- to translate when changing the warm state's current clock from 0 to 1.
    check "both synthetic inputs have coherent idle request clocks"
      (idleClock cold && idleClock warm && busytime cold == 0 && busytime warm == 0)
    executions <- simulateAlternatives
      (relation 1 (Exec (Mov (Reg R0) (Con 1)))) [initial,warmCPU]
    case map (pipeline . core . executionLive) executions of
      [[coldEnd],[warmEnd]] -> do
        check "fixture starts with a strict elapsed-cost ordering" (simtime cold < simtime warm)
        check "the lower elapsed-cost state can complete strictly later"
          (simtime coldEnd > simtime warmEnd)
        check "both timing alternatives retain the architectural result"
          (getReg (regfile coldEnd) R0 == RegVal (1,1) &&
           getReg (regfile warmEnd) R0 == RegVal (1,1))
        putStrLn ("Pipeline timing witness: cold " ++ show (simtime cold) ++ " -> " ++
          show (simtime coldEnd) ++ "; warm " ++ show (simtime warm) ++ " -> " ++
          show (simtime warmEnd) ++ " (LR, synthetic entry states).")
      _ -> fail "timing reversal did not retain both live endpoints"

-- Return targets and remaining call stacks belong to each alternative. The
-- same static return relation must therefore produce two different edges.
testReturnContexts :: IO ()
testReturnContexts = bounded "separate return contexts" $ do
  initial <- load (assembly ["ldmfd r1, {pc}", "mov r2, #2", "mov r3, #3", "mov r4, #4"])
  memoryA <- writeMemWord bottom 32 (StdVal 40)
  memoryB <- writeMemWord bottom 32 (StdVal 80)
  wrongMemory <- writeMemWord bottom 32 (StdVal 12)
  rootMemory <- writeMemWord bottom 32 (StdVal 0)
  let returning = Rel
        ((bare 0) {labelSt = ExitL (Identifier (-1) (Proc 1 "main" "main") Nothing)},
         Exec (Ldmfd (Reg R1) (Mrg [PC])), bare 0)
      source memory stack = (bare 0) {invs = Map.singleton 0
        (Node ((withRegister R1 (StdVal 32) initial) {memory = memory})
              False [] False No stack Nothing False)}
      a = source memoryA [nodeLabel 10,nodeLabel 30]
      b = source memoryB [nodeLabel 20,nodeLabel 40]
  results <- transfFrontiers returning [a,b]
  check "each saved return address determines its own dynamic edge"
    (map (ipoint . sink . frontierRelation) results == [10,20])
  check "store pops the matching alternative's call stack"
    (map (contexts . frontierLive) results == [[nodeLabel 30],[nodeLabel 40]])
  check "resumable CPU contexts agree with the post-store node contexts"
    (all (\result -> context (value (frontierLive result)) == contexts (frontierLive result)) results)
  check "return evidence keeps both endpoints separately"
    (and [maybe False ((== [nodeLabel destination]) . contexts)
                     (Map.lookup point (frontierEvidence result))
         | (result,point,destination) <- zip3 results [10,20] [30,40]])
  invalid <- try (transfFrontiers returning [a,source wrongMemory [nodeLabel 20,nodeLabel 40]])
    :: IO (Either SomeException [FrontierTransfer WCET])
  check "one unsupported actual PC makes the entire transfer inconclusive"
    (case invalid of
       Left problem -> "CONTROL FLOW UNKNOWN" `isInfixOf` displayException problem
       Right _ -> False)
  let rootSource = source rootMemory []
      staleDestination = Node initial False [] False No [nodeLabel 99] Nothing False
      contaminated = rootSource {invs = Map.insert (-1) staleDestination (invs rootSource)}
  rootResults <- transfFrontiers returning [contaminated]
  case rootResults of
    [result] -> do
      check "a stale destination invariant cannot restore a discarded call stack"
        (ipoint (sink (frontierRelation result)) == -1 &&
         null (contexts (frontierLive result)) &&
         null (context (value (frontierLive result))))
    _ -> fail "root return did not produce exactly one live endpoint"

testTransferBoundaries :: IO ()
testTransferBoundaries = bounded "plural transfer boundaries" $ do
  initialCPU <- load (assembly ["mov r0, #1", "mov r2, #2", "mov r3, #3", "mov r4, #4"])
  let instruction = Mov (Reg R0) (Con 1)
      sourceNode = Node initialCPU False [] False No [] Nothing False
      initialState = (bare 0) {invs = Map.singleton 0 sourceNode}
      ordinary = relation 1 (Exec instruction)
      unsupported = [("threaded",Threaded instruction),
                     ("interleaved",Interleaved instruction)]
  expectUnknown "missing source" "PIPELINE UNKNOWN" $
    transfFrontiers ordinary [bare 0]
  forM_ unsupported $ \(label,expression) -> do
    let transfer = relation (toInteger (length (toListExpr expression))) expression
    expectUnknown (label ++ " in raw plural simulation") "PIPELINE UNKNOWN" $
      simulateAlternatives transfer [initialCPU]
    expectUnknown (label ++ " in frontier transfer") "PIPELINE UNKNOWN" $
      transfFrontiers transfer [initialState]

  repeatedCPU <- load (assembly
    ["mov r0, #0", "add r0, r0, #1", "add r0, r0, #1", "mov r1, r0",
     "mov r4, #4", "mov r5, #5"])
  let increment = Add (Reg R0) (Reg R0) (Con 1)
      repeated = relation 3
        (Cons (Mov (Reg R0) (Con 0)) (Cons increment (Exec increment)))
      repeatedState = (bare 0) {invs = Map.singleton 0
        (Node repeatedCPU False [] False No [] Nothing False)}
  raw <- simulateAlternatives repeated [repeatedCPU]
  transferred <- transfFrontiers repeated [repeatedState]
  check "raw simulation executes both identical source instructions"
    (map (valueOf R0 . executionLive) raw == [(2,2)])
  check "frontier transfer executes both identical source instructions"
    (map (valueOf R0 . value . frontierLive) transferred == [(2,2)])

-- Build production front-end input, without using the exploration algorithm
-- as an oracle for the hand-counted traces below.
frontierSetup :: String -> IO (IR.CFG (St (CPU WCET)), St (CPU WCET))
frontierSetup source = do
  parsed <- asmString source
  (labels, program) <- either pure (fail . show) parsed
  initialCPU <- loadProgram program bottom
  let real (Ann1 _) = False
      real (Ann2 _ _) = False
      real (Ann3 _ _ _) = False
      real _ = True
      instrs = filter real (instructions program)
      dummy = Rel (initial, Exec Nop, initial) :: Rel (St (CPU WCET))
      codeLabels = [(name, point) | (name, (point, Code)) <- labels]
  (TransSys relations, _) <- runStateT
    (abstractProgram instrs (toInteger (length instrs)) (TransSys [dummy]))
    initial {table = codeLabels}
  (_, _, _, graph, state, _, _) <- defaultCFG Nothing initialCPU relations
  pure (graph, state)

seed :: Integer -> St (CPU WCET) -> St (CPU WCET)
seed count state = state {invs = Map.adjust
  (\node -> node {value = withRegister R2 (RegVal (fromInteger count,fromInteger count)) (value node)})
  (ipoint (labelSt state)) (invs state)}

loopSource :: String
loopSource = unlines
  ["\t.text", "\t.align 2", "\t.global main", "\t.type main, %function", "main:"
  ,"\tmov ip, sp", "\tstmfd sp!, {fp, ip, lr, pc}", "\tsub fp, ip, #4", "\tsub sp, sp, #8"
  ,"\tmov r0, r2", "\tb .Lcheck", ".Lbody:", "\tsub r0, r0, #1"
  ,".Lcheck:", "\tcmp r0, #0", "\tbgt .Lbody", "\tmov r0, #0"
  ,"\tsub sp, fp, #12", "\tldmfd sp, {fp, sp, pc}", "\t.size main, .-main"]

testAlternativeCounts :: IO ()
testAlternativeCounts = bounded "separate initial loop alternatives" $ do
  (graph, initialState) <- frontierSetup loopSource
  let alternatives = [seed 3 initialState,seed 5 initialState]
      expected = Map.fromList
        ([((i,i+1),TopL 1) | i <- [0..4]] ++
         [((5,7),TopL 1), ((6,7),TopL 5), ((7,8),TopL 6),
          ((8,6),TopL 5), ((8,9),TopL 1), ((9,10),TopL 1),
          ((10,11),TopL 1), ((11,-1),TopL 1)])
  forward <- exploreAlternatives 2000 graph alternatives
  backward <- exploreAlternatives 2000 graph (reverse alternatives)
  check "completed alternatives use the maximum trace count, not their sum"
    (edges forward == expected)
  check "initial ordering cannot alter execution-count coverage"
    (edges backward == expected)
  let wrongCore = initialState {invs = Map.adjust
        (\node -> node {value = (value node) {active = (0,1)}})
        (ipoint (labelSt initialState)) (invs initialState)}
  expectUnknown "inconsistent CPU active core" "LOOP BOUND UNKNOWN: initial alternative active core" $
    exploreAlternatives 2000 graph [seed 3 initialState,wrongCore]

testUnfinishedAlternative :: IO ()
testUnfinishedAlternative = bounded "one completion cannot discharge a live alternative" $ do
  let source = unlines
        ["\t.text", "\t.align 2", "\t.global main", "\t.type main, %function", "main:"
        ,"\tmov ip, sp", "\tstmfd sp!, {fp, ip, lr, pc}", "\tsub fp, ip, #4", "\tsub sp, sp, #8"
        ,"\tb .Lcheck", ".Lbody:", "\tmov r3, #1", ".Lcheck:"
        ,"\tcmp r2, #0", "\tbgt .Lbody", "\tmov r0, #0"
        ,"\tsub sp, fp, #12", "\tldmfd sp, {fp, sp, pc}", "\t.size main, .-main"]
  (graph, initialState) <- frontierSetup source
  -- The zero input finishes before the other input consumes the shared budget.
  result <- try (exploreAlternatives 40 graph [seed 0 initialState,seed 1 initialState])
    :: IO (Either SomeException (St (CPU WCET)))
  check "an unfinished alternative prevents a finite execution-count result"
    (case result of
       Left problem -> "LOOP BOUND UNKNOWN" `isInfixOf` displayException problem &&
                       "budget exhausted" `isInfixOf` displayException problem
       Right _ -> False)

-- A collecting union is idempotent even when its implementation uses a work
-- queue. Identical futures must not spend the transfer budget repeatedly; the
-- full clock remains part of future identity, even for equal arbiter phases.
testExactFrontierUnion :: IO ()
testExactFrontierUnion = bounded "exact frontier union" $ do
  (graph, state) <- frontierSetup (assembly
    ["mov ip, sp", "stmfd sp!, {fp, ip, lr, pc}", "sub fp, ip, #4", "sub sp, sp, #4",
     "mov r0, #1", "sub sp, fp, #12", "ldmfd sp, {fp, sp, pc}"])
  (single, singleTiming) <- exploreAlternativesWithTiming 7 graph [state]
  (repeated, repeatedTiming) <- exploreAlternativesWithTiming 7 graph (replicate 4 state)
  check "identical alternatives consume one copy of each transfer obligation"
    (edges single == edges repeated)
  check "exact union preserves timing evidence"
    (sameEvidence singleTiming repeatedTiming)
  check "exact union preserves invariant evidence"
    (sameEvidence (invs single) (invs repeated))
  check "exact union preserves the finite execution counts"
    (edges repeated == Map.fromList ([((i,i+1),TopL 1) | i <- [0..5]] ++ [((6,-1),TopL 1)]))
  let later = state {invs = Map.adjust
        (\node -> node {value = (value node) {multi = Map.adjust
          (\current -> current {pipeline =
            [p {simtime = simtime p + 2} | p <- pipeline current]})
          (snd (active (value node))) (multi (value node))}})
        (ipoint (labelSt state)) (invs state)}
  expectUnknown "equal phases with distinct clocks are separate obligations" "budget exhausted" $
    exploreAlternatives 7 graph [state,later]

runPipelineAlternativesTests :: IO ()
runPipelineAlternativesTests = bracket temporary removePathForcibly $ \directory ->
  withCurrentDirectory directory $ do
    testCorrelatedLoads
    testHistoryEndpoints
    testTimingReversal
    testReturnContexts
    testTransferBoundaries
    testAlternativeCounts
    testUnfinishedAlternative
    testExactFrontierUnion
    putStrLn "Plural pipeline execution checks passed (correlations, endpoints, timing reversal, returns, counts, unfinished alternatives, exact frontier union)."
  where
    temporary = do
      base <- getTemporaryDirectory
      (path, handle) <- openBinaryTempFile base "wcetac-pipeline-alternatives"
      hClose handle
      removeFile path
      createDirectory path
      pure path
