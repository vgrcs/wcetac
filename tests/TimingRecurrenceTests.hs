module TimingRecurrenceTests (runTimingRecurrenceTests) where

import Control.Exception (bracket)
import Control.Monad (forM_, unless, when)
import Control.Monad.State (evalStateT)
import qualified Data.Array as Array
import Data.IORef (readIORef, writeIORef)
import Data.List (intersect, sort, subsequences)
import qualified Data.Map.Strict as Map
import qualified Data.Sequence as Seq
import qualified Data.Vec as Vec
import Data.Word (Word32)
import Data.Ratio ((%))

import Analyzer.ARM5StagePipeline ()
import Analyzer.Interpreter (PipelineExecution(..), PipelineHistory(..), simulateAlternatives)
import Analyzer.Label
import Analyzer.Lattice (Lattice(bottom))
import Analyzer.LRU (L1Box(..))
import Analyzer.PipelineModel
  ( WCET, importResources, isDone, keep, lrServerOff, pipelineTask,
    lrServiceContract, selectOccurrence, stepAlternatives )
import Analyzer.LRService
import Analyzer.Semantics
import qualified Analyzer.Semantics as Semantics
import Analyzer.Serializer (sameEvidence)
import Arm.Assembler (asmString)
import Arm.CPU
import Arm.Instruction (Instruction)
import Arm.Loader (loadProgram)
import Arm.Memory (Memory(..), Classification(..), readMemInstrWord)
import Arm.Pipeline
import Arm.Program (instructions)

check :: String -> Bool -> IO ()
check label condition = unless condition (fail ("timing recurrence regression: " ++ label))

currentCore :: CPU WCET -> Core WCET
currentCore cpu = multi cpu Map.! snd (active cpu)

endpoint :: CPU WCET -> PState WCET
endpoint cpu = case pipeline (currentCore cpu) of
  [state] -> state
  _ -> error "timing recurrence fixture requires one live endpoint"

at :: Integer -> Label
at point = NodeL (Identifier point (Proc 1 "main" "main") Nothing)

relation :: [Instruction] -> Rel (St (CPU WCET))
relation body = relationBetween 0 (toInteger (length body)) body

relationBetween :: Integer -> Integer -> [Instruction] -> Rel (St (CPU WCET))
relationBetween source destination body = Rel (point destination, expression body, point source)
  where
    point n = St (at n) Map.empty Map.empty (0,0)
    expression [instruction] = Exec instruction
    expression (instruction:rest) = Cons instruction (expression rest)
    expression [] = error "empty timing recurrence fixture"

fixture :: [String] -> IO (CPU WCET,[Instruction])
fixture body = do
  parsed <- asmString (unlines
    ([".text", ".global main", ".type main, %function", "main:"] ++
     body ++ [".size main, .-main"]))
  (_,program) <- either pure (fail . show) parsed
  cpu <- loadProgram program bottom
  return (cpu,instructions program)

-- Cache keys are word addresses. Retained age promises are unchanged when
-- another promise is removed; this construction does not use the cache join.
withCache :: [Word32] -> CPU WCET -> CPU WCET
withCache guaranteed cpu = cpu
  { multi = Map.adjust change (snd (active cpu)) (multi cpu) }
  where
    change core = core { instrMem = memory {mustL1 = L1Box entries} }
      where
        memory = instrMem core
        entries = Seq.fromList
          [[(address,must memory Array.! address) | address <- guaranteed,
              fromIntegral address == age] | age <- [0..1023 :: Int]]

data EventKind = Issue | Decode | Retire deriving (Eq, Show)
data Event = Event EventKind Int Int Bool deriving (Eq, Show)

ownedSlots :: PState WCET -> [(AbsTaskState WCET,InstructionOccurrence)]
ownedSlots state = [(slot,occurrence) | slot <- Vec.toList slots,
  Just occurrence <- [taskOccurrence (pipelineTask (task slot))]]
  where Coord slots = coords state

eventsAt :: Int -> PState WCET -> PState WCET -> [Event]
eventsAt roundNumber before after = concatMap observe (ownedSlots after)
  where
    observe (slot,occurrence) =
      let serial = fromInteger (occurrenceSerial occurrence)
          alreadyAt wanted = any (\(old,identity) ->
            identity == occurrence && stage old == wanted) (ownedSlots before)
          issued = [Event Issue serial roundNumber (stage slot == FI) |
                    occurrenceSerial occurrence >= nextIssue before]
          decoded = case task slot of
            Decoded _ _ | stage slot == EX && not (alreadyAt EX) ->
              [Event Decode serial roundNumber False]
            _ -> []
          retired = case task slot of
            Done _ | stage slot == WB && not (alreadyAt WB) ->
              [Event Retire serial roundNumber False]
            _ -> []
      in issued ++ decoded ++ retired

-- Observe the actual synchronous stage operator. Retirement uses the same
-- public export/import boundary as the ordinary interpreter; below we compare
-- the complete CPU against that interpreter to validate the observation path.
traceOrdinary :: [Instruction] -> CPU WCET -> IO (Int,CPU WCET,[Event],[PState WCET])
traceOrdinary = traceSegment 0

traceSegment :: Word32 -> [Instruction] -> CPU WCET
             -> IO (Int,CPU WCET,[Event],[PState WCET])
traceSegment address body initial = advance 0 0 [] [] initial
  where
    serialBase = fromInteger (nextIssue (endpoint initial))
    localEvent (Event kind serial roundNumber slow) =
      Event kind (serial-serialBase) roundNumber slow
    advance roundNumber index events snapshots cpu
      | index == 6 = return (roundNumber,cpu,events,snapshots)
      | otherwise = do
          let instruction = body !! index
              imported = importResources cpu (endpoint cpu)
          occurrence <- selectOccurrence (address+fromIntegral (4*index)) instruction imported
          let selected = imported {targets = (occurrence,address+fromIntegral (4*(index+1))) :
                filter ((/= occurrence) . fst) (targets imported)}
          complete roundNumber index events snapshots cpu occurrence selected
    complete roundNumber index events snapshots cpu occurrence before = do
      check "ordinary trace exceeded its finite fixture budget" (roundNumber < 128)
      outcomes <- stepAlternatives (at (toInteger address `div` 4 + toInteger index+1))
        occurrence (body !! index) before
      after <- case outcomes of
        [state] -> return state
        _ -> fail "ordinary recurrence trace requires one coordinated outcome"
      let observed = events ++ map localEvent (eventsAt roundNumber before after)
      completed <- isDone occurrence after
      case completed of
        Nothing -> complete (roundNumber+1) index observed snapshots cpu occurrence after
        Just task -> do
          let retired = keep after
              instruction = body !! index
          exported <- evalStateT (Semantics.update (task,[retired]))
            (SimContext (relation [instruction]) [instruction] cpu)
          advance (roundNumber+1) (index+1) observed (snapshots ++ [retired]) exported

-- Independent max-plus recurrence for ordinary instructions. Reservations are
-- supplied explicitly with each fixture, rather than obtained from the
-- production dependency extractor. Indices are zero-based synchronous rounds:
-- issue enters FI-stalled/DI-fetched, decode enters EX, retirement enters WB.
schedule :: [[Int]] -> [Event] -> [(Int,Int,Int)]
schedule reservations events = foldl append [] [0..7]
  where
    append previous index = previous ++ [(issued,decoded,decoded+2)]
      where
        miss = case [slow | Event Issue i _ slow <- events, i == index] of
          [slow] -> if slow then 1 else 0
          _ -> error "recurrence fixture did not issue each occurrence exactly once"
        previousIssue i = let (issue,_,_) = previous !! i in issue
        previousDecode i = let (_,decode,_) = previous !! i in decode
        previousRetire i = let (_,_,retire) = previous !! i in retire
        issued = maximum (0 : [previousIssue (index-1)+1 | index > 0] ++
                          [previousRetire (index-3)+1 | index >= 3])
        conflicts = [i | i <- [0..index-1], not (null
          ((reservations !! index) `intersect` (reservations !! i)))]
        decoded = maximum ([issued+1+miss] ++
          [previousDecode (index-1)+1 | index > 0] ++
          [previousRetire i+1 | i <- conflicts])

patterns :: [(String,[String],[[Int]])]
patterns =
  [ ("independent",["mov r" ++ show r ++ ", #1" | r <- [0..7 :: Int]],
       [[r] | r <- [0..7]])
  , ("dependency chain","mov r0, #1" :
       ["add r" ++ show r ++ ", r" ++ show (r-1) ++ ", #1" | r <- [1..7 :: Int]],
       [0] : [[r,r-1] | r <- [1..7]])
  , ("same destination",replicate 8 "mov r0, #1",replicate 8 [0])
  , ("alternating dependencies",
       ["mov r0, #1", "mov r1, #2", "add r2, r0, r1", "mov r3, #3",
        "add r4, r2, r3", "mov r5, #4", "add r6, r4, r5", "mov r7, #5"],
       [[0],[1],[0,1,2],[3],[2,3,4],[5],[4,5,6],[7]]) ]

checkRecurrences :: IO ()
checkRecurrences = forM_ patterns $ \(label,body,reservations) -> do
  (initial,decoded) <- fixture body
  fractional <- either fail pure (mkLRContract (1 % 3) (2 % 3))
  fast <- either fail pure (mkLRContract 0 2)
  forM_ [(False,defaultLRContract),(False,fractional),(False,fast),(True,defaultLRContract)] $ \(tdm,contract) -> do
    writeIORef lrServerOff tdm
    writeIORef lrServiceContract contract
    forM_ (subsequences [0,1,2,3]) $ \promises -> do
      let input = withCache (promises ++ [4..7]) initial
          name = label ++ ", TDM=" ++ show tdm ++ ", contract=" ++ show contract ++ ", promises=" ++ show promises
      (rounds,live,events,snapshots) <- traceOrdinary decoded input
      ordinary <- simulateAlternatives (relation (take 6 decoded)) [input]
      result <- case ordinary of
        [output] -> return output
        _ -> fail (name ++ ": expected one ordinary interpreter result")
      check (name ++ ": tracing changed the complete interpreter result")
        (sameEvidence live (executionLive result) &&
         sameEvidence snapshots (pipelineSnapshots (executionHistory result)))
      let predicted = schedule reservations events
      forM_ events $ \(Event kind index actual _) -> do
        let (issued,decoded,retired) = predicted !! index
            expected = case kind of Issue -> issued; Decode -> decoded; Retire -> retired
        check (name ++ ": recurrence differs at " ++ show (kind,index)) (actual == expected)
      forM_ (zip [0..] snapshots) $ \(index,state) -> do
        let occurrences = sort [(occurrenceSerial o,occurrenceAddress o) |
                                 (_,o) <- ownedSlots state]
        check (name ++ ": ordinary retirement changed the issued prefix")
          (nextIssue state == index+3 && occurrences ==
            [(i,fromIntegral (4*i)) | i <- [index..index+2]])
      -- Only the fixed-service mode has this scalar conversion. The recurrence
      -- concerns stage rounds; TDM durations depend on its separate clock.
      unless tdm $ do
        let misses = length [() | Event Issue _ _ True <- events]
        check (name ++ ": fixed-service clock differs from rounds plus miss service")
          (toInteger (simtime (endpoint live)) == toInteger rounds +
            (lrBlockingDelay contract - 1)*toInteger misses)

checkIncrementWitness :: IO ()
checkIncrementWitness = do
  writeIORef lrServerOff False
  writeIORef lrServiceContract defaultLRContract
  (initial,decoded) <- fixture ["mov r" ++ show r ++ ", #1" | r <- [0..3 :: Int]]
  strong <- simulateAlternatives (relation decoded) [withCache [0,1,2,3] initial]
  weak <- simulateAlternatives (relation decoded) [withCache [0,1,3] initial]
  case (strong,weak) of
    ([precise],[weakened]) -> do
      let clocks = map simtime . pipelineSnapshots . executionHistory
      check "the per-retirement increment witness changed"
        (clocks precise == [4,5,6,8] && clocks weakened == [6,7,9,10])
      check "the witness must retain its whole-path conservative charges"
        (executionCharge precise == 16 && executionCharge weakened == 21 &&
         executionCharge precise >= last (clocks precise) &&
         executionCharge weakened >= last (clocks weakened))
      -- Last elapsed increments are 2 and 1, although the weakened execution
      -- finishes later. Whole-path timing dominance does not imply that each
      -- corresponding retirement increment increases.
    _ -> fail "increment witness requires one result per incoming state"

-- These are two calculated, fixed-service configurations with comparable
-- must-cache promises. They witness why whole-path timing comparison cannot
-- be replaced by comparison of the suffix after the preceding retirement.
-- The first fetch changes from a hit to a miss, while the branch remains a
-- miss in both runs. At the selection boundary the branch is consequently
-- at EX in the stronger run and MEM in the weaker one.
checkControlSuffixWitness :: IO ()
checkControlSuffixWitness = do
  writeIORef lrServerOff False
  writeIORef lrServiceContract defaultLRContract
  (initial,body) <- fixture
    ["mov r8, #8", "b target", "mov r9, #99", "mov r10, #99",
     "target:", "mov r0, #1"]
  forM_ [False,True] $ \youngerMiss -> do
    let retained = [2 | not youngerMiss]
        name = "control suffix witness, younger miss=" ++ show youngerMiss
        transfer = relationBetween 1 4 [body !! 1]
        unique label results = case results of
          [result] -> pure result
          _ -> fail (name ++ ": " ++ label ++ " requires one outcome")
        run promises = do
          prefix <- simulateAlternatives (relation [head body]) [withCache promises initial]
            >>= unique "ordinary prefix"
          let before = executionLive prefix
          completed <- simulateAlternatives transfer [before] >>= unique "control"
          pure (endpoint before, endpoint (executionLive completed), completed)
    (strongBefore,strongAfter,strongResult) <- run (0:retained)
    (weakBefore,weakAfter,weakResult) <- run retained
    let stages before = [stage slot | (slot,occurrence) <- ownedSlots before,
                          occurrenceAddress occurrence == 4]
        prefix before = sort [occurrenceAddress occurrence | (_,occurrence) <- ownedSlots before]
        beforeClocks = map simtime [strongBefore,weakBefore]
        afterClocks = map simtime [strongAfter,weakAfter]
        extra = if youngerMiss then 2 else 0
    check (name ++ ": selected stages no longer witness the differing suffixes")
      (stages strongBefore == [EX] && stages weakBefore == [MEM])
    check (name ++ ": both selection boundaries retain the same issued prefix")
      (prefix strongBefore == [0,4,8] && prefix weakBefore == [0,4,8] &&
       all ((==3) . nextIssue) [strongBefore,weakBefore,strongAfter,weakAfter])
    check (name ++ ": fixed-service boundary clocks changed")
      (beforeClocks == [6+extra,9+extra] && afterClocks == [8+extra,10+extra])
    check (name ++ ": total endpoint ordering does not imply suffix ordering")
      (simtime strongAfter <= simtime weakAfter &&
       simtime strongAfter-simtime strongBefore == 2 &&
       simtime weakAfter-simtime weakBefore == 1)
    check (name ++ ": a prior younger request history was lost during control completion")
      (busytime strongAfter == busytime strongBefore &&
       busytime weakAfter == busytime weakBefore)
    check (name ++ ": each driver returns exactly at its selected retirement")
      (all ((==1) . length . pipelineSnapshots . executionHistory) [strongResult,weakResult] &&
       nextpc strongAfter == 16 && nextpc weakAfter == 16)

checkControlReset :: IO ()
checkControlReset = do
  writeIORef lrServerOff False
  contract <- readIORef lrServiceContract
  forM_ [0,1 :: Int] $ \branchIndex -> do
    let ordinaryPrefix = ["mov r8, #8" | branchIndex == 1]
        following = ["mov r" ++ show r ++ ", #1" | r <- [0..7 :: Int]]
        source = ordinaryPrefix ++
          ["b target", "mov r9, #99", "mov r10, #99", "target:"] ++ following
        targetIndex = branchIndex+3
    (initial,body) <- fixture source
    forM_ [[],[0..fromIntegral (length body-1)]] $ \promises -> do
      let input = withCache promises initial
          name = "control index=" ++ show branchIndex ++ ", promises=" ++ show promises
      beforeControl <- if branchIndex == 0 then return input else do
        outputs <- simulateAlternatives (relation [head body]) [input]
        case outputs of
          [output] -> return (executionLive output)
          _ -> fail (name ++ ": ordinary prefix did not have one result")
      whenHasPrefix name branchIndex beforeControl
      let instruction = body !! branchIndex
          imported = importResources beforeControl (endpoint beforeControl)
          destination = fromIntegral (4*targetIndex)
          transfer = relationBetween (toInteger branchIndex) (toInteger targetIndex) [instruction]
      occurrence <- selectOccurrence (fromIntegral (4*branchIndex)) instruction imported
      let selected = imported {targets = (occurrence,destination) :
            filter ((/= occurrence) . fst) (targets imported)}
          complete roundNumber state = do
            check (name ++ ": control trace exceeded its finite fixture budget") (roundNumber < 32)
            outcomes <- stepAlternatives (at (toInteger targetIndex)) occurrence instruction state
            after <- case outcomes of
              [next] -> return next
              _ -> fail (name ++ ": control trace had multiple outcomes")
            completed <- isDone occurrence after
            case completed of
              Nothing -> complete (roundNumber+1) after
              Just task -> evalStateT (Semantics.update (task,[keep after]))
                (SimContext transfer [instruction] beforeControl)
      afterControl <- complete (0 :: Int) selected
      ordinary <- simulateAlternatives transfer [beforeControl]
      check (name ++ ": control tracing changed the interpreter result")
        (case ordinary of [result] -> sameEvidence afterControl (executionLive result); _ -> False)
      check (name ++ ": the driver emits exactly one completed control boundary")
        (case ordinary of
           [result] -> length (pipelineSnapshots (executionHistory result)) == 1
           _ -> False)
      let end = endpoint afterControl
          Coord slots = coords end
          emptyOthers = [slot | slot <- Vec.toList slots,
            taskOccurrence (pipelineTask (task slot)) /= Just occurrence]
          ready slot = case task slot of
            Ready task -> taskOccurrence task == Nothing && stage slot == FI
            _ -> False
      check (name ++ ": control issued an additional younger instruction")
        (nextIssue end == if branchIndex == 0 then 1 else 3)
      check (name ++ ": control did not reset the other two slots")
        (length emptyOthers == 2 && all ready emptyOthers && nextpc end == destination)
      when (null promises) $ do
        (targetClass,_,_) <- readMemInstrWord (mem end) destination
        check (name ++ ": the driver stops before fetching the completed control's target")
          (fst targetClass /= HR1)

      -- A control boundary starts the next ordinary segment with the current
      -- cache, elapsed clock and fresh occurrence identities. Its round
      -- recurrence restarts from zero; no ordinary prefix law is imposed on
      -- the control instruction itself.
      let continuation = drop targetIndex body
          startClock = simtime end
      (rounds,live,events,snapshots) <- traceSegment destination continuation afterControl
      outputs <- simulateAlternatives
        (relationBetween (toInteger targetIndex) (toInteger targetIndex+6) (take 6 continuation))
        [afterControl]
      check (name ++ ": resumed segment differs from the ordinary interpreter")
        (case outputs of
           [result] -> sameEvidence live (executionLive result) &&
             sameEvidence snapshots (pipelineSnapshots (executionHistory result))
           _ -> False)
      let predicted = schedule [[i] | i <- [0..7]] events
      forM_ events $ \(Event kind index actual _) -> do
        let (issued,decoded,retired) = predicted !! index
            expected = case kind of Issue -> issued; Decode -> decoded; Retire -> retired
        check (name ++ ": resumed recurrence differs at " ++ show (kind,index)) (actual == expected)
      let misses = length [() | Event Issue _ _ True <- events]
      check (name ++ ": resumed fixed-service clock differs from the recurrence")
        (toInteger (simtime (endpoint live)-startClock) == toInteger rounds +
          (lrBlockingDelay contract - 1)*toInteger misses)
  where
    whenHasPrefix name branchIndex cpu = unless (branchIndex == 0) $
      check (name ++ ": preceding ordinary instruction did not issue through branch+1")
        (nextIssue (endpoint cpu) == 3 &&
         sort [occurrenceAddress o | (_,o) <- ownedSlots (endpoint cpu)] == [0,4,8])

runTimingRecurrenceTests :: IO ()
runTimingRecurrenceTests = bracket (readIORef lrServerOff) (writeIORef lrServerOff) $ \_ ->
  bracket (readIORef lrServiceContract) (writeIORef lrServiceContract) $ \_ -> do
  checkRecurrences
  checkIncrementWitness
  checkControlSuffixWitness
  fractional <- either fail pure (mkLRContract (1 % 3) (2 % 3))
  forM_ [defaultLRContract,fractional] $ \contract -> do
    writeIORef lrServiceContract contract
    checkControlReset
  putStrLn "Timing recurrence checks passed (ordinary rounds, issued prefixes, fixed-service clocks, control reset and suffix witnesses)."
