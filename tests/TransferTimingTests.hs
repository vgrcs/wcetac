module TransferTimingTests (runTransferTimingTests) where

import Control.Exception (bracket)
import Control.Monad (forM_, unless)
import Data.IORef (readIORef, writeIORef)
import qualified Data.Map as Map
import qualified Data.Vec as Vec
import System.Timeout (timeout)

import Analyzer.ARM5StagePipeline ()
import Analyzer.Interpreter (PipelineExecution (..), PipelineHistory (..), simulateAlternatives)
import Analyzer.Label
import Analyzer.Lattice (Lattice (bottom))
import Analyzer.PipelineModel (WCET, lrServerOff)
import Analyzer.Semantics
import Arm.Assembler (asmString)
import Arm.CPU
import Arm.Instruction
import Arm.Loader (loadProgram)
import Arm.Memory (readMemInstrWord)
import Arm.Operand (Operand (Reg, Con))
import Arm.Pipeline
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
    secondEnd <- endpoint (executionLive second)
    -- The intra-Cons snapshot import can lose cache information that survives
    -- a separate transfer boundary. Full pipeline-state equality, and general
    -- reduction timing equivalence, are not assumptions of the charge lemma.
    check "both forms preserve this fixture's architectural register result"
      (regfile groupedEnd == regfile secondEnd)
    if tdm then pure () else do
      retired <- retiredCharge firstEnd
      -- Real default-loader cold entry. Two speculative misses advance the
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

testSummaryCharge :: IO ()
testSummaryCharge = do
  writeIORef lrServerOff False
  -- This goes through the actual assembler mapping bl printf to Printf(10).
  initial <- load ["bl printf", "mov r2, #2", "mov r3, #3", "mov r4, #4"]
  result <- one (relation 0 1 (Exec (Printf (Con 10)))) initial
  end <- endpoint (executionLive result)
  retired <- retiredCharge end
  checkCoverage "parsed library summary" initial result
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
        (\current -> current {pipeline = [cold {mem = warmMemory}]})
        (snd (active initial)) (multi initial)}
      transfer = relation 0 1 (Exec (Mov (Reg R0) (Con 1)))
  forward <- simulateAlternatives transfer [initial,warm]
  backward <- simulateAlternatives transfer [warm,initial]
  check "alternative order cannot change or combine their charges"
    (map executionCharge forward == reverse (map executionCharge backward) &&
     length forward == 2 && executionCharge (head forward) > executionCharge (last forward))
  sequence_ [checkCoverage "cache alternative" input output | (input,output) <- zip [initial,warm] forward]

runTransferTimingTests :: IO ()
runTransferTimingTests = bracket (readIORef lrServerOff) (writeIORef lrServerOff) $ \_ -> do
  completed <- timeout (20 * 1000000) $ do
    testOrdinaryInstructions
    testSummaryCharge
    testAlternativeCharges
  case completed of
    Nothing -> fail "transfer timing tests timed out"
    Just () -> putStrLn "Transfer timing checks passed (clock coverage, retirement charges, grouping, summaries, alternatives)."
