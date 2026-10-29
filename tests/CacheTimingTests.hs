module CacheTimingTests (runCacheTimingTests) where

import Control.Exception (bracket)
import Control.Monad (forM_, unless)
import Data.IORef (readIORef, writeIORef)
import qualified Data.Array as Array
import qualified Data.Map.Strict as Map
import qualified Data.Sequence as Seq
import Data.Word (Word32)

import Analyzer.ARM5StagePipeline ()
import Analyzer.Interpreter (PipelineExecution(..), PipelineHistory(..), simulateAlternatives)
import Analyzer.Label
import Analyzer.Lattice (Lattice(bottom,join))
import Analyzer.LRU (L1Box(..))
import Analyzer.PipelineModel
  ( WCET, FiveStagePipeline(..), lrServerOff, importResources, stepAlternatives )
import Analyzer.Semantics
import Analyzer.Serializer (sameEvidence)
import Arm.Assembler (asmString)
import Arm.CPU
import Arm.Instruction (Instruction)
import Arm.Loader (loadProgram)
import Arm.Memory (Memory(..), Classification(..), readMemInstrWord)
import Arm.Pipeline
import Arm.Program (instructions)

check :: String -> Bool -> IO ()
check label condition = unless condition (fail ("cache timing regression: " ++ label))

currentCore :: CPU WCET -> Core WCET
currentCore cpu = multi cpu Map.! snd (active cpu)

endpoint :: CPU WCET -> PState WCET
endpoint cpu = case pipeline (currentCore cpu) of
  [state] -> state
  _ -> error "cache timing fixture requires one live endpoint"

fixture :: IO (CPU WCET, Instruction)
fixture = do
  parsed <- asmString (unlines
    [".text", ".global main", ".type main, %function", "main:",
     "mov r0, #1", "mov r1, #1", "mov r2, #1", "mov r3, #1",
     ".size main, .-main"])
  (_, program) <- either pure (fail . show) parsed
  initial <- loadProgram program bottom
  case instructions program of
    first:_ -> pure (initial, first)
    [] -> fail "cache timing fixture has no instruction"

-- Keep the ages of retained promises fixed, independently of the production
-- cache updater. An absent promise is not a claim of concrete absence.
withCache :: [Word32] -> CPU WCET -> CPU WCET
withCache guaranteed cpu = cpu
  { multi = Map.insert (snd (active cpu)) updated (multi cpu) }
  where
    core = currentCore cpu
    memory = instrMem core
    entries = Seq.fromList
      [ [(address, must memory Array.! address) | address <- guaranteed,
          fromIntegral address == age]
      | age <- [0..1023 :: Int] ]
    updated = core { instrMem = memory {mustL1 = L1Box entries} }

relation :: Instruction -> Rel (St (CPU WCET))
relation instruction = Rel (at 1, Exec instruction, at 0)
  where
    at point = St (NodeL (Identifier point (Proc 1 "main" "main") Nothing))
      Map.empty Map.empty (0,0)

nodeLabel :: Label
nodeLabel = NodeL (Identifier 0 (Proc 1 "main" "main") Nothing)

checkCoordinatedFetch :: Bool -> IO ()
checkCoordinatedFetch tdm = do
  (loaded, first) <- fixture
  let cold = withCache [] loaded
      warm = withCache [0] loaded
      memory cpu = instrMem (currentCore cpu)
      joined = cold {multi = Map.adjust (\core -> core
        {instrMem = join (memory cold) (memory warm)}) (snd (active cold)) (multi cold)}
      occurrence = InstructionOccurrence 0 0
      input cpu = (importResources cpu (endpoint cpu)) {simtime = 1}
  forM_ [("guaranteed hit",warm,True),
         ("no residency guarantee",cold,False),
         ("joined residency guarantee",joined,False)] $ \(label,cpu,isHit) -> do
    (classification,_,updated) <- readMemInstrWord (memory cpu) 0
    check (label ++ ": wrong must classification")
      ((fst classification == HR1) == isHit)
    successors <- stepAlternatives nodeLabel occurrence first (input cpu)
    state <- case successors of
      [result] -> pure result
      _ -> fail (label ++ ": must fetch introduced timing alternatives")
    check (label ++ ": fetch did not commit its actual cache access") (mem state == updated)
    check (label ++ ": wrong state-dependent service calculation")
      (simtime state == if isHit then 2 else if tdm then 3 else 4)
    (afterClass,_,_) <- readMemInstrWord (mem state) 0
    check (label ++ ": fetched block did not acquire a must guarantee") (fst afterClass == HR1)
    check (label ++ ": occurrence or next fetch address was lost")
      (nextpc state == 4 && nextIssue state == 1)
    let p = input cpu
        task = Task {taskInstr = first, taskNextPc = 0, taskCpsr = 0,
          taskRegisters = regfile p, taskMemory = mem p, taskShared = shared p,
          taskOccurrence = Just occurrence}
        cost = reset 1 0 (start 1 1 :: WCET)
    scalar <- fetchInstr cost False task
    plural <- fetchInstrAlternatives cost False task
    check (label ++ ": scalar and lifted stage semantics differ")
      (case plural of [single] -> sameEvidence scalar single; _ -> False)

  -- Collecting semantics remains necessary for distinct incoming pipeline
  -- states. Must-only classification removes internal hit/miss splitting; it
  -- does not authorize selecting one of these live continuations.
  coldResults <- simulateAlternatives (relation first) [cold]
  warmResults <- simulateAlternatives (relation first) [warm]
  together <- simulateAlternatives (relation first) [cold,warm]
  reversed <- simulateAlternatives (relation first) [warm,cold]
  let same left right =
        sameEvidence (executionLive left) (executionLive right) &&
        sameEvidence (pipelineSnapshots (executionHistory left))
          (pipelineSnapshots (executionHistory right)) &&
        executionCharge left == executionCharge right
      sameList left right = length left == length right && and (zipWith same left right)
  check "each incoming must-cache state has one complete continuation"
    (length coldResults == 1 && length warmResults == 1)
  check "collecting transfer dropped or merged an incoming cache/pipeline state"
    (sameList together (coldResults ++ warmResults) &&
     sameList reversed (warmResults ++ coldResults))

runCacheTimingTests :: IO ()
runCacheTimingTests = bracket (readIORef lrServerOff) (writeIORef lrServerOff) $ \_ -> do
  forM_ [False,True] $ \tdm -> do
    writeIORef lrServerOff tdm
    checkCoordinatedFetch tdm
  putStrLn "Cache timing checks passed (coordinated must classification, actual cache updates and retained incoming alternatives)."
