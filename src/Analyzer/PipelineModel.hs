 -----------------------------------------------------------------------------
--
-- Module      :  Analyzer.PipelineModel
-- Copyright   :  None
-- License     :  BSD3
--
-- Maintainer  :  Vitor Rodrigues
-- Stability   :
-- Portability :
--
-- |
--
-----------------------------------------------------------------------------
{-# LANGUAGE TypeSynonymInstances #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE CPP #-}
module Analyzer.PipelineModel ( WCET (..), FiveStagePipeline (..),
  blocked, operators, step, stepAlternatives, isDone, merge, keep, alreadyInPipe, branchInstr, removeStubs,
  fileToContext, cacheToContext, livePipelineState, importResources, prepareBranch, decodeOperands,
  pipelineTask, selectOccurrence, lrServerOff, lrServiceContract, configuredTimingModel
) where


-----------------------------------------------------------------------------
-- Local libraries.
-----------------------------------------------------------------------------
import Arm.Pipeline
import Arm.Register
import Arm.Memory
import Arm.Register
import Arm.RegisterName
import Arm.Instruction
import Arm.Decoder
import Arm.Operand
import Arm.CPU
import Analyzer.LRU
import Analyzer.Lattice
import Analyzer.Stack
import Analyzer.Certificate
import Analyzer.ScreenPrinter
import Analyzer.Label
import Analyzer.ValueAbstraction
import Analyzer.Semantics hiding (apply, update)
import Analyzer.LRService
import Analyzer.TimingModel

--Ord-----------------------------------------------------------------------------
-- Standard libraries.
-----------------------------------------------------------------------------
import Data.Word
import Data.Bits hiding (And)
import Data.Vec
import Data.Array
import Data.Maybe
import qualified Data.Map as Map
import qualified Data.List as List
import Data.Number.PartialOrd
import System.IO.Unsafe
import Data.IORef
import Control.Monad.State hiding (lift,join)
import Control.Monad (unless)
import Control.Exception (evaluate)


-- | The transition functions for each pipeline stage
class (Cost t) => FiveStagePipeline t where
  fetchInstr ::  t -> Bool -> Task -> IO (AbsTaskState t)
  fetchInstr cycles parallel task = do
    alternatives <- fetchInstrAlternatives cycles parallel task
    case alternatives of
      [result] -> return result
      _ -> ioError (userError "PIPELINE UNKNOWN: scalar instruction fetch requires one abstract outcome")
  fetchInstrAlternatives :: t -> Bool -> Task -> IO [AbsTaskState t]
  decodeInstr :: t -> Task -> Stubs -> IO (AbsTaskState t)
  executeInstr :: t -> Bool -> Task -> Stubs -> IO (AbsTaskState t)
  memoryInstr :: t -> Bool -> Task -> Stubs -> IO (AbsTaskState t)


-- | The Cost type is the WCET
data WCET = WCET  { taskcycles :: Int,
                    arrival :: Maybe Double,
                    finish :: Maybe Double,
                    delay :: Int,
                    cpu :: Int,
                    busy :: Bool }
            deriving (Eq)

-- |
instance Show WCET where
  show w  =  show ((relative w))
  showsPrec 0 w = ((show (relative w)) ++)
  showsPrec 1 w = ((show (cpu w)) ++)

-- |
instance Ord WCET where
  --compare w1 w2 = compare (arrival w1) (arrival w2)
  compare w1 w2 = compare (taskcycles w1) (taskcycles w2)

-- |
{-# NOINLINE lrServerOff #-}
lrServerOff :: IORef Bool
lrServerOff = unsafePerformIO $ newIORef False

-- Set before a run. Local checking snapshots this model for its pure domain
-- operations; certificates bind the same independently supplied input.
{-# NOINLINE lrServiceContract #-}
lrServiceContract :: IORef LRContract
lrServiceContract = unsafePerformIO $ newIORef defaultLRContract

configuredTimingModel :: IO TimingModel
configuredTimingModel = do
  usingTDM <- readIORef lrServerOff
  if usingTDM then return TDMComparator else LRService <$> readIORef lrServiceContract

tdma = 2
slots = 1

-- The supported timing model has integral clocks, a blocking request stream
-- and a supplied service contract. Keep Double only for the existing
-- certificate representation; conversion must not silently round a clock.
timingUnknown :: String -> a
timingUnknown message = error ("TIMING UNKNOWN: " ++ message)

checkedTimingAdd :: String -> Int -> Int -> Int
checkedTimingAdd label left right
  | left < 0 || right < 0 = timingUnknown (label ++ ": negative cycle count")
  | total > toInteger (maxBound :: Int) = timingUnknown (label ++ ": cycle count overflow")
  | otherwise = fromInteger total
  where total = toInteger left + toInteger right

checkedTimingInteger :: String -> Integer -> Int
checkedTimingInteger label value
  | value < 0 || value > toInteger (maxBound :: Int) =
      timingUnknown (label ++ ": clock outside Int range")
  | otherwise = fromInteger value

checkedTimingClock :: String -> Double -> Int
checkedTimingClock label value
  | isNaN value || isInfinite value = timingUnknown (label ++ ": nonfinite clock")
  | value < 0 = timingUnknown (label ++ ": negative clock")
  | toRational value > toRational (maxBound :: Int) = timingUnknown (label ++ ": clock outside Int range")
  | fraction /= 0 = timingUnknown (label ++ ": fractional clock")
  | otherwise = fromInteger whole
  where (whole, fraction) = properFraction value :: (Integer, Double)

timingClockDouble :: String -> Int -> Double
timingClockDouble label value
  | value < 0 = timingUnknown (label ++ ": negative clock")
  | truncate result /= toInteger value = timingUnknown (label ++ ": clock is not exactly representable")
  | otherwise = result
  where result = fromIntegral value

checkedTimingCpu :: Int -> Int
checkedTimingCpu core
  | core >= 1 = core
  | otherwise = timingUnknown "requestor identity must be positive"

timingContext :: String -> Int -> Double -> (Double, Double)
timingContext label clock previous =
  let now = timingClockDouble (label ++ " arrival") clock
      prior = checkedTimingClock (label ++ " finish") previous
  in now `seq` prior `seq` (now, previous)

-- | Stage events and resource service determine each task's timing. The unit
-- stage charges below are event costs, not a context-independent instruction
-- latency: cache state, hazards, incoming clock phase and pending work determine
-- which events occur. Instruction-boundary charges additionally cover all
-- elapsed model time (Analyzer.Interpreter.chargeCompletions).
instance Cost WCET where
  emptyCost = WCET { taskcycles = 0, cpu = 0, arrival = Nothing, finish = Nothing, delay = 0, busy = False }

  start c t
    = let core = checkedTimingCpu c
          clock = timingClockDouble "initial clock" t
      in core `seq` clock `seq`
         WCET { taskcycles = 0, cpu = core, arrival = Nothing, finish = Just 0, delay = 0, busy = False}

  reset t b w
    = case timingContext "reset" t b of
        (now, prior) -> w { arrival = Just now, taskcycles = 0, finish = Just prior }

  flushed t w
    = let now = timingClockDouble "flush clock" t
      in now `seq` w { arrival = Just now, taskcycles = 0, delay = 0 }

  update t b w
    = case timingContext "update" t b of
        (now, prior) -> w { arrival = Just now, finish = Just prior }

  infeasible w
    =  w -- { taskcycles = 0 }

  fetchFailed w
    = w { taskcycles = 0 }

  sharedAccess w@WCET { taskcycles = cycles, arrival = Just arrivalTime, cpu = c, finish = Just previousFinish }
    = do
      ta <- evaluate (checkedTimingClock "request arrival" arrivalTime)
      f <- evaluate (checkedTimingClock "previous request finish" previousFinish)
      core <- evaluate (checkedTimingCpu c)
      unless (f <= ta) $
        ioError (userError "TIMING UNKNOWN: overlapping requests violate the blocking timing model")
      model <- configuredTimingModel
      finishClock <- case model of
        LRService contract -> do
          upper <- either (ioError . userError . ("TIMING UNKNOWN: " ++)) return
            (lrBlockingCompletion contract (toInteger ta) (toInteger f))
          evaluate (checkedTimingInteger "LR completion envelope" upper)
        TDMComparator -> do
          unless (core <= tdma `div` slots) $
            ioError (userError "TIMING UNKNOWN: processor has no configured TDM slot")
          let phase = ta `mod` tdma
              slotStart = slots * (core - 1)
              slotEnd = slotStart + slots - 1
              wait = if slotStart <= phase && phase <= slotEnd
                       then 0 else (slotStart - phase) `mod` tdma
          evaluate (checkedTimingAdd "TDM request finish" ta (wait + 1))
      -- Difference within one calculated history. The LR proof bounds whole
      -- elapsed execution; it does not claim each actual response <= d.
      let d = finishClock - ta
      total <- evaluate (checkedTimingAdd "request cost" cycles d)
      exactFinish <- evaluate (timingClockDouble "request finish" finishClock)
      return w { taskcycles = total, finish = Just exactFinish, delay = d, busy = False }

  sharedAccess _ = ioError (userError "TIMING UNKNOWN: request lacks arrival or previous finish")

  prevSharedAccess w
    = finish w

  fetchedInstr w@WCET { taskcycles = cycles,
  arrival = t }
    = w { taskcycles = checkedTimingAdd "fetch" cycles 1 }

  structHazard w@WCET { taskcycles = cycles }
    = w { taskcycles = checkedTimingAdd "structural hazard" cycles 1 }

  decodedOps w@WCET { taskcycles = cycles }
    = w { taskcycles = checkedTimingAdd "decode" cycles 1 }

  dataHazard w@WCET { taskcycles = cycles}
    = w { taskcycles = checkedTimingAdd "data hazard" cycles 1 }

  executedALU w@WCET { taskcycles = cycles }
    = w { taskcycles = checkedTimingAdd "execute" cycles 1 }

  memoryExchange w@WCET { taskcycles = cycles }
    = w { taskcycles = checkedTimingAdd "memory" cycles 1 }

  writeBack w@WCET { taskcycles = cycles }
    = w { taskcycles = checkedTimingAdd "writeback" cycles 1 }

  constantBound bound w@WCET { taskcycles = cycles }
    = w { taskcycles = checkedTimingAdd "constant duration" cycles bound }

  relative c = taskcycles c
  --absolute c = arrival c
  busdelay c = delay c
  isBusy c = busy c




--instance (Eq a) => Ord (PState a) where
--  compare a b = compare (simtime a) (simtime b)

-- | Get all the operands associated to an instruction
operators
  :: Instruction
  -> [Operand]

operators instruction = case aluOperands instruction of
  Just (Right operands) -> List.map Reg (aluDependencies operands)
  Just (Left reason) -> error ("SEMANTICS UNKNOWN: " ++ reason)
  Nothing -> legacyOperators instruction

legacyOperators :: Instruction -> [Operand]
legacyOperators (Beq _) = [Reg CPSR]
legacyOperators (Bne _) = [Reg CPSR]
legacyOperators (Bgt _) = [Reg CPSR]
legacyOperators (Bge _) = [Reg CPSR]
legacyOperators (Ble _) = [Reg CPSR]
legacyOperators (Blt _) = [Reg CPSR]
legacyOperators (Blo _) = [Reg CPSR]
legacyOperators (Bls _) = [Reg CPSR]
legacyOperators (Bhi _) = [Reg CPSR]
legacyOperators (Bhs _) = [Reg CPSR]
legacyOperators (B _) = []
legacyOperators (Bl _) = []
legacyOperators (Bx op1) = [op1]
legacyOperators (Str (Reg reg1) op2) = [Reg reg1, op2]
legacyOperators (Strb (Reg reg1) op2) = [Reg reg1, op2]
legacyOperators (Strh (Reg reg1) op2) = [Reg reg1, op2]
legacyOperators (Swi _) = []
legacyOperators (Ldr (Reg reg1) op2) = [Reg reg1, op2]
legacyOperators (Ldrb (Reg reg1) op2) = [Reg reg1, op2]
legacyOperators (Ldrh (Reg reg1) op2) = [Reg reg1, op2]
legacyOperators (Ldrsh (Reg reg1) op2) = [Reg reg1, op2]
legacyOperators (Stmfd op1 (Mrg regList)) = [op1, Mrg regList]
legacyOperators (Stmia op1 (Mrg regList)) = [op1, Mrg regList]
legacyOperators (Ldmfd op1 (Mrg regList)) = [op1, Mrg regList]

legacyOperators (Nop) = []
legacyOperators (Printf _) = []
legacyOperators (PThreadCreate _) = []
legacyOperators (PThreadExit _) = []
legacyOperators (Exit _) = []
legacyOperators (PthreadMutexLock  _) = []
legacyOperators (PthreadCondWait  _) = []
legacyOperators (PthreadMutexUnlock  _) = []
legacyOperators (PthreadMutexDestroy  _) = []
legacyOperators (PthreadCondSignal  _) = []
legacyOperators (PthreadMutexattrInit  _) = []
legacyOperators (PthreadMutexattrSetpshared  _) = []
legacyOperators (ShmOpen  _) = []
legacyOperators (ShmUnlink  _) = []
legacyOperators (Ftruncate  _) = []
legacyOperators (Mmap  _) = []
legacyOperators (Munmap  _) = []
legacyOperators (PthreadMutexInit  _) = []
legacyOperators (PthreadMutexattrDestroy   _) = []
legacyOperators (Fork  _) = []
legacyOperators (Waitpid  _) = []
legacyOperators (Generic  _) = [Reg R13, Reg R11]
legacyOperators other = error $ "SEMANTICS UNKNOWN: unsupported instruction dependencies " ++ (show other)


-- | Update the control word with a set of operands to be blocked
block
  :: [Operand]
  ->  Word32
  ->  Word32

block bs cpsr
   = let f control op =
           case  op of
                 Reg r -> cpsrSetByName r control
                 Con c -> control
                 Ind r -> cpsrSetByName r control
                 Bas r _ -> cpsrSetByName r control
                 Mrg regList -> List.foldl (\cpsr_ r -> cpsrSetByName r cpsr_) control regList
                 Aut r -> block [r] cpsr
                 BasShift r1 (ArithShiftL r2 _) -> List.foldl (\cpsr_ r -> cpsrSetByName r cpsr_) control [r1,r2]
                 BasShift r1 (ArithShiftR r2 _) -> List.foldl (\cpsr_ r -> cpsrSetByName r cpsr_) control [r1,r2]
                 BasShift r1 (Reg r2) -> List.foldl (\cpsr_ r -> cpsrSetByName r cpsr_) control [r1,r2]
     in List.foldl f cpsr bs


-- | Update the control word with a set of operands to be unblocked
unblock
   ::  [Operand]
       -> Word32
       -> Word32

unblock bs cpsr
   = let f control op =
           case  op of
                 Reg r -> cpsrClearByName r control
                 Con c -> control
                 Ind r -> cpsrClearByName r control
                 Bas r _ -> cpsrClearByName r control
                 Mrg regList -> List.foldl (\cpsr_ r -> cpsrClearByName r cpsr_) control regList
                 Aut r -> unblock [r] cpsr
                 BasShift r1 (ArithShiftL r2 _) -> List.foldl (\cpsr_ r -> cpsrClearByName r cpsr_) control [r1,r2]
                 BasShift r1 (ArithShiftR r2 _) -> List.foldl (\cpsr_ r -> cpsrClearByName r cpsr_) control [r1,r2]
                 BasShift r1 (Reg r2) -> List.foldl (\cpsr_ r -> cpsrClearByName r cpsr_) control [r1,r2]
     in List.foldl f cpsr bs


arrayOfBlocked
  :: Word32
  -> [RegisterName]

arrayOfBlocked cpsr
  = let  regs = listArray (R0, CPSR) (repeat Bottom)
         (names,_) = unzip (assocs regs)
         blocked r = if fromIntegral (cpsrGetByName r cpsr) == 1 then (r, True) else (r, False)
         isBlocked = List.map blocked names
         bs = List.filter (\(r,val) -> val == True) isBlocked
    in List.map (\(r,val) -> r) bs


-- | Decide if a given Operand is blocked in the control word
blocked
  ::  Word32
  -> Operand
  -> Bool

blocked cpsr (Reg reg)
   = if  fromIntegral (cpsrGetByName reg cpsr) == 1
         then True
         else False

blocked cpsr (Ind reg)
   = if  fromIntegral (cpsrGetByName reg cpsr) == 1
         then True
         else False

blocked cpsr (Con con)
   = False

blocked cpsr (Bas reg off)
   = if  fromIntegral (cpsrGetByName reg cpsr) == 1
         then True
         else False

blocked cpsr (Mrg regList)
   = let f reg = if  fromIntegral (cpsrGetByName reg cpsr) == 1
                     then True
                     else False
     in List.or (List.map f regList)

blocked cpsr (Aut op)
   = blocked cpsr op

blocked cpsr (BasShift r1 (Reg r2))
   = let f reg = if  fromIntegral (cpsrGetByName reg cpsr) == 1
                     then True
                     else False
     in List.or (List.map f [r1,r2])

blocked cpsr (BasShift r1 (ArithShiftL r2 _))
   = let f reg = if  fromIntegral (cpsrGetByName reg cpsr) == 1
                     then True
                     else False
     in List.or (List.map f [r1,r2])

blocked cpsr (BasShift r1 (ArithShiftR r2 _))
   = let f reg = if  fromIntegral (cpsrGetByName reg cpsr) == 1
                     then True
                     else False
     in List.or (List.map f [r1,r2])


done
  :: Vec3 (AbsTaskState a)
  -> Vec3 Bool

done vec
  = let  f at@AbsTaskState { task = Done _  } = True
         f _ = False
    in Data.Vec.map f vec


isProcessing
  :: InstructionOccurrence
  -> Targets
  -> (AbsTaskState a)
  -> Bool

isProcessing occurrence _ AbsTaskState { task } =
  taskOccurrence (pipelineTask task) == Just occurrence


waiting :: Vec3 (AbsTaskState a) -> [InstructionOccurrence]

waiting vec
  = mapMaybe (taskOccurrence . pipelineTask . task) $
      List.filter (\slot -> case task slot of Ready _ -> False; Done _ -> False; _ -> True)
                  (toList vec)

pipelineTask :: TaskState -> Task
pipelineTask state = case state of
  Ready t -> t
  Fetched t _ -> t
  Decoded t _ -> t
  Stalled _ t _ -> t
  Executed t _ -> t
  Done t -> t

-- Source position identifies the instruction; the issue serial identifies
-- this execution of it. A previous WB at the same address is already retired.
selectOccurrence :: Word32 -> Instruction -> PState a -> IO InstructionOccurrence
selectOccurrence address instruction state@PState {coords = Coord slots, nextIssue, nextpc} =
  case List.sortOn occurrenceSerial
       [occurrence | slot <- toList slots,
        case task slot of Ready _ -> False; Done _ -> False; _ -> True,
        let t = pipelineTask (task slot), Just occurrence <- [taskOccurrence t],
        occurrenceAddress occurrence == address] of
    occurrence:_ -> do
      unless (all ((>= occurrenceSerial occurrence) . occurrenceSerial) (waiting slots)) $
        ioError (userError "CONTROL FLOW UNKNOWN: requested instruction would skip an older pending occurrence")
      unless (all (\slot -> let t = pipelineTask (task slot)
                           in taskOccurrence t /= Just occurrence || taskInstr t == instruction)
                  (toList slots)) $
        ioError (userError "PIPELINE UNKNOWN: fetched opcode disagrees with source occurrence")
      return occurrence
    [] | nextpc == address && null (waiting slots) -> return (InstructionOccurrence address nextIssue)
       | otherwise -> ioError (userError ("CONTROL FLOW UNKNOWN: next fetch address " ++
           show nextpc ++ " differs from requested instruction address " ++ show address))


keep :: PState a -> (PState a)
keep p@PState { coords = Coord vec, targets }
  = let is = waiting vec
        targets' = List.filter ( \a -> List.elem (fst a) is ) targets
    in p { targets = targets' }

processing
  :: TaskState
  -> Instruction

processing t
  = case t of
         Ready t@Task { taskInstr = i } -> i
         Fetched t@Task { taskInstr = i } _ -> i
         Decoded t@Task { taskInstr = i } _ -> i
         Stalled _ t@Task { taskInstr = i } _ -> i
         Executed t@Task { taskInstr = i } _ -> i
         Done t@Task { taskInstr = i } -> i

memories  t@Task { taskMemory = m, taskShared = sm } = (m, sm)


during
  :: Stage
  -> Vec3 (AbsTaskState a)
  -> Vec3 Bool

during s vec
   = let f = \stage at@AbsTaskState { stage = s' } -> if  stage == s'
                                                          then True
                                                          else False
     in Data.Vec.map (f s) vec

isDone
  ::  (Cost a) => InstructionOccurrence
      -> (PState a)
      -> IO (Maybe Task)

isDone occurrence s@PState { mem, shared, coords }
  = do
    completed <- completedWriteback coords
    case completed of
      Just task | taskOccurrence task == Just occurrence ->
        -- fileToContext has already committed this cycle's data-memory effect.
        -- A task's older snapshot must not be joined back into that post-state.
        return $ Just task { taskMemory = join mem (taskMemory task),
                             taskShared = shared }
      Just _ -> ioError (userError "PIPELINE UNKNOWN: unexpected instruction occurrence at retirement")
      Nothing -> return Nothing

-- The pipeline has one architectural writeback at a time. There is no
-- justified ordering for two simultaneous completions, so refuse to select one
-- by vector position or to merge their sequential effects.
completedWriteback :: Coord a -> IO (Maybe Task)
completedWriteback (Coord states) =
  case [task state | state <- Data.Vec.toList states, stage state == WB] of
    [] -> return Nothing
    [Done task] -> return (Just task)
    [_] -> ioError (userError "MEMORY UNKNOWN: writeback stage contains an unfinished task")
    _ -> ioError (userError "MEMORY UNKNOWN: simultaneous writebacks have no defined commit order")


step
  :: (Show a, Cost a, FiveStagePipeline a) => Label
  -> InstructionOccurrence
  -> Instruction
  -> (PState a)
  -> IO (PState a)

step label occurrence i state = do
  alternatives <- stepAlternatives label occurrence i state
  case alternatives of
    [result] -> return result
    _ -> ioError (userError "PIPELINE UNKNOWN: scalar pipeline step requires one abstract outcome")

-- The coordinated must-cache calculation returns one abstract outcome for
-- each complete input. This lifting interface also preserves all outcomes of
-- any future justified stage abstraction; its scalar wrapper never prunes.
stepAlternatives
  :: (Show a, Cost a, FiveStagePipeline a) => Label
  -> InstructionOccurrence
  -> Instruction
  -> PState a
  -> IO [PState a]

stepAlternatives label occurrence i state@PState { targets = t }
  =  do
     let Coord pending = coords state
     unless (all ((>= occurrenceSerial occurrence) . occurrenceSerial) (waiting pending)) $
       ioError (userError "CONTROL FLOW UNKNOWN: selected occurrence would discard an older pending instruction")
     d <- nextAlternatives state
     -- The CFG supplies a continuation for checking, not a branch predictor.
     -- Once this control occurrence is in flight, no fresh instruction fetch
     -- may use that continuation until its computed PC retires. Previously
     -- flush installed the supplied target immediately: the following cycle
     -- could warm the target cache line and then discard the fetched task.
     -- Already issued accesses may complete and retain their cache effects.
     let controlTransfer = branchInstr i || mayWriteProgramCounter i
         functions = if controlTransfer
                       then deferControlFetchBy (:[]) occurrence state d else d
     outcomes <- applyAlternatives state functions
     mapM finish outcomes
  where
   finish e = do
     -- A fetch changes the cache even if its task is then flushed by a branch.
     -- Identify new accesses from the transition, not a task's elapsed cost.
     f <- cacheToContext state (timeToContext e)
     g <- flush occurrence i f
     a <- cpsrToContext g
     completed <- completedWriteback (coords a)
     case completed of
       Just retired -> do
         unless (taskOccurrence retired == Just occurrence) $
           ioError (userError "PIPELINE UNKNOWN: another occurrence would retire before the requested instruction")
         let Coord slots = coords a
         unless (all ((>= occurrenceSerial occurrence) . occurrenceSerial) (waiting slots)) $
           ioError (userError "PIPELINE UNKNOWN: retirement would overtake an older issued instruction")
       Nothing -> return ()
     c <- fileToContext a
     return c

-- Ready slots own no outstanding access; a Done slot has already retired.
-- Turn either into an idle slot while the selected control instruction is
-- unresolved. In particular, do not leave an old WB in the vector where the
-- ordinary completion check could mistake it for a second retirement.
deferControlFetchBy :: Cost a => (AbsTaskState a -> result)
  -> InstructionOccurrence -> PState a
  -> Vec3 (a -> TaskState -> IO result)
  -> Vec3 (a -> TaskState -> IO result)
deferControlFetchBy liftResult occurrence state@PState {coords = Coord slots} functions
  | not (List.any selected (toList slots)) = functions
  | otherwise = Data.Vec.zipWith defer slots functions
  where
    selected slot = case task slot of
      Ready _ -> False
      Done _ -> False
      pending -> taskOccurrence (pipelineTask pending) == Just occurrence
    defer slot original = case task slot of
      Ready _ -> idle
      Done _ -> idle
      _ -> original
    idle cycles _ = return $ liftResult AbsTaskState
      { property = flushed (simtime state) cycles, stage = FI,
        task = Ready Task
          { taskInstr = Nop, taskNextPc = nextpc state, taskCpsr = 0,
            taskRegisters = regfile state, taskMemory = mem state,
            taskShared = shared state, taskOccurrence = Nothing } }

type AlternativeAbsTask a = a -> TaskState -> IO [AbsTaskState a]

applyAlternatives
  :: PState a
  -> Vec3 (AlternativeAbsTask a)
  -> IO [PState a]

applyAlternatives s@PState { coords = Coord state } fun
  =  do let state' =  Data.Vec.zipWith
                      (\f at@AbsTaskState { property = cycles, task = s} -> f cycles s)
                      fun state
        slots <- sequence (Data.Vec.toList state')
        unless (all (not . null) slots) $
          ioError (userError "PIPELINE UNKNOWN: a stage returned no collecting outcome")
        -- Arbitration admits at most one fresh fetch. The product also keeps
        -- the definition correct if another independent stage later acquires
        -- a justified collecting transformer.
        return [s { coords = Coord (Data.Vec.fromList alternative) }
               | alternative <- sequence slots]

alreadyInPipe instrs s@PState { coords = Coord column, targets }
  =  let flags i = Data.Vec.toList $ Data.Vec.map (isProcessing i targets) column
         all = List.concat $ List.map flags instrs
     in List.any (== True) all

branchInPipe s@PState { coords = Coord column, targets }
  =  let f at@AbsTaskState { task } = branchInstr (processing task)
     in or $ Data.Vec.toList $ Data.Vec.map f column


-- Pipeline overlap can decode or execute a conditional guard before its CFG
-- alternative is selected. Evaluate that guard with the current imported
-- comparison information. If EX has already elapsed, replace only its
-- buffered result; retain the elapsed time and the task's original cost.
prepareBranch :: (FiveStagePipeline a, Show a)
              => InstructionOccurrence -> PState a -> IO (PState a)
prepareBranch occurrence state@PState {coords = Coord slots, regfile, stableP} = do
  updated <- mapM prepare (toList slots)
  return state {coords = Coord (Data.Vec.fromList updated)}
  where
    conditional instruction = case instruction of
      Beq _ -> True; Bne _ -> True; Bgt _ -> True; Bge _ -> True
      Ble _ -> True; Blt _ -> True; Blo _ -> True; Bls _ -> True
      Bhi _ -> True; Bhs _ -> True; Bcc _ -> True
      _ -> False
    rebase t stub = do
      pc <- occurrencePc occurrence
      return (t {taskRegisters = regfile},
        setRegStub (setRegStub stub CPSR (getReg regfile CPSR)) R15 (StdVal pc))
    prepare slot
      | taskOccurrence t /= Just occurrence || not (conditional (taskInstr t)) = return slot
      | otherwise = case task slot of
          Fetched t stub -> do
            (t',stub') <- rebase t stub
            return slot {task = Fetched t' stub'}
          Decoded t stub -> do
            (t',stub') <- rebase t stub
            return slot {task = Decoded t' stub'}
          Stalled reason t stub -> do
            (t',stub') <- rebase t stub
            return slot {task = Stalled reason t' stub'}
          Executed t stub -> do
            (t',stub') <- rebase t stub
            evaluated <- executeInstr (property slot) stableP t' stub'
            case task evaluated of
              Executed resolved result -> return slot {task = Executed resolved result}
              _ -> ioError (userError "PIPELINE UNKNOWN: guard did not produce an executed buffer")
          _ -> return slot
      where t = pipelineTask (task slot)

-- The thesis's fetch buffer contains the instruction's address plus four.
-- This operand belongs to the occurrence, not to the last retired instruction
-- or to a target later computed by this task.
occurrencePc :: InstructionOccurrence -> IO Word32
occurrencePc occurrence = do
  let address = occurrenceAddress occurrence
  unless (address <= maxBound - 4 && address `mod` 4 == 0) $
    ioError (userError "SEMANTICS UNKNOWN: PC operand is outside the supported word range")
  return (address + 4)

decodeOperands :: Task -> Registers -> Stubs -> IO Stubs
decodeOperands task registers stub = do
  occurrence <- maybe
    (ioError (userError "SEMANTICS UNKNOWN: decoding task has no instruction occurrence"))
    return (taskOccurrence task)
  pc <- occurrencePc occurrence
  let update current name
        | canonicalRegister name == R15 = current
        | otherwise = setRegStub current name (getReg registers name)
  return (setRegStub (List.foldl update stub (names (taskInstr task))) R15 (StdVal pc))

-- Resource import in the thesis's updateHS (section 6.8, p.139). The
-- completed task is exported by Semantics.update after every instruction;
-- both a new transfer and an internal Cons boundary import these same fields.
-- Control-flow normalization is separate: in particular this operation must
-- preserve pending tasks, including their infeasibility flags.
importResources :: CPU a -> PState a -> PState a
importResources CPU { memory, multi, active = (_, child), stable, parallel } state =
  let Core { registers, instrMem } = multi Map.! child
  in state { regfile = registers, shared = memory, mem = instrMem,
             stableP = stable, parallelP = parallel }
importResources BottomCPU _ = error "cannot import resources from bottom CPU"

merge
  :: (Cost a, Eq a, Ord a, Show a) =>
  StateT (SimContext a) IO (PState a)

merge
   = do
     cpu@CPU{ memory, multi, active = (parent, child), stable, parallel } <- gets simCPU
     let core@Core {registers, pipeline = pipe, instrMem}
            = if   Map.member child multi
                   then multi Map.! child
                   else error $ "child not found <Merge> " ++ show child ++ "\n"

     -- A maximum elapsed cost is not a simulation of the other states: their
     -- registers, pending instructions and caches can lead to different work.
     -- Frontier supplies exactly one live state; permit only exact duplicate
     -- copies at this API boundary, never an arbitrary selected alternative.
     current <- liftIO (livePipelineState pipe)
     return (importResources cpu current)

livePipelineState :: Eq a => Pipeline a -> IO (PState a)
livePipelineState [] =
  ioError (userError "PIPELINE UNKNOWN: no live pipeline state")
livePipelineState (current:others)
  | List.all (== current) others = return current
  | otherwise = ioError (userError "PIPELINE UNKNOWN: distinct live pipeline alternatives require separate execution")



flush
 :: (Cost a) => InstructionOccurrence
 -> Instruction
 -> (PState a)
 -> IO (PState a)

flush occurrence i s@PState { simtime = t, busytime = b, nextpc, cpsr, regfile = file, mem, coords = Coord state}
 = do
   let  ready s@PState { nextpc, regfile} (m,sm)
           = Ready Task { taskInstr = Nop, taskNextPc = nextpc, taskCpsr =  0,
                          taskRegisters = regfile, taskMemory = m, taskShared = sm,
                          taskOccurrence = Nothing }

        f at@AbsTaskState { task = Ready _ } = at
        f at@AbsTaskState { property = cycles, task = state' }
          | taskOccurrence (pipelineTask state') == Just occurrence = at
          | otherwise = at { property = flushed t cycles, stage = FI,
                             task = ready s (memories (pipelineTask state')) }

        -- The instruction's result becomes a fetch address only at WB. The
        -- supplied CFG target is checked by the enclosing transfer; it must
        -- never manufacture an earlier cache access or override this result.
        getNextPc pc AbsTaskState { stage = WB, task = Done completed }
          | taskOccurrence completed == Just occurrence = taskNextPc completed
        getNextPc pc _ = pc
        nextpc' = Data.Vec.foldl getNextPc nextpc state
        vec' = Data.Vec.map f state
   if branchInstr i || mayWriteProgramCounter i
      then  return s { nextpc = nextpc', cpsr = 0, coords = Coord vec'}
      else  return s

removeStubs :: (Cost a) => Bool -> (PState a) ->  PState a
removeStubs True a@PState{ coords = Coord c }
   = a { regfile = bottom, shared = bottom }
removeStubs False a@PState{ coords = Coord c }
   = a { regfile = bottom, shared = bottom, coords = Coord (Data.Vec.map cleanAbsTaskState c) }

cleanTask tk@Task {} = tk {taskRegisters = bottom :: Registers, taskShared = bottom :: SharedMemory }
cleanTaskState (Ready t) = Ready (cleanTask t)
cleanTaskState (Fetched t s) = Fetched (cleanTask t) s
cleanTaskState (Decoded t s) = Decoded (cleanTask t) s
cleanTaskState (Stalled r t s) = Stalled r (cleanTask t) s
cleanTaskState (Executed t s) = Executed (cleanTask t) s
cleanTaskState (Done t) = Done (cleanTask t)
cleanAbsTaskState t@AbsTaskState { task = x } = t {task = cleanTaskState x}


branchInstr (Beq _) = True
branchInstr (Bne _) = True
branchInstr (Bgt _) = True
branchInstr (Bge _) = True
branchInstr (Ble _) = True
branchInstr (Blt _) = True
branchInstr (Blo _) = True
branchInstr (Bls _) = True
branchInstr (Bhi _) = True
branchInstr (Bhs _) = True
branchInstr (B _) = True
branchInstr (Bl _) = True
branchInstr (Ldmfd _ (Mrg regs)) = any (`elem` regs) [PC,R15]
branchInstr _ = False


timeToContext
 :: (Cost a ) => (PState a)
 -> (PState a)

timeToContext s@PState { simtime = t, coords = Coord state, busytime, busyPeriods = b }
 = let  tick = checkedTimingAdd "pipeline clock" t 1
        exactTick = timingClockDouble "pipeline clock" tick
        finishOf p = case prevSharedAccess p of
          Just value -> checkedTimingClock "pipeline request finish" value
          Nothing -> timingUnknown "pipeline task lacks a request-finish clock"
        f acc at@AbsTaskState { property = p }
              = finishOf p : acc

        z acc at@AbsTaskState { property = p, stage = FI, task = Stalled Structural _ _}
              = finishOf p : acc
        z acc at = tick : acc


        g (acc, t) at@AbsTaskState { stage = FI, task = Stalled Structural _ _, property = p }
                      = let requests = checkedTimingAdd "request statistics" t 1
                        in if isBusy p
                             then (checkedTimingAdd "busy-request statistics" acc 1, requests)
                             else (acc, requests)
        g acc at = acc

        arrival' = List.maximum $ Data.Vec.foldl z [] state

        busy = timingClockDouble "pipeline latest finish"
                 (List.maximum (Data.Vec.foldl f [] state))

        periods = Data.Vec.foldl g b state

   in exactTick `seq` arrival' `seq` busy `seq`
        s { busytime = busy, busyPeriods = periods, simtime = arrival'}




fileToContext
 :: (PState a)
 -> IO (PState a)

fileToContext s@PState {regfile, shared, coords}
 = do
   completed <- completedWriteback coords
   case completed of
     Nothing -> return s
     Just task ->
       -- MEM starts from the current committed memory. A writer's result is
       -- its sequential post-state, not another control-flow alternative.
       -- Other instructions cannot restore an old fetch/decode snapshot.
       let shared' = if writesSharedMemory (taskInstr task)
                       then taskShared task else shared
       -- Registers have the same chronological ownership: MEM rebases the
       -- task on the current file and then applies its executed operand stubs.
       -- Joining the old file here would reintroduce overwritten values/PCs.
       in return s { regfile = taskRegisters task, shared = shared' }

writesSharedMemory :: Instruction -> Bool
writesSharedMemory (Str _ _) = True
writesSharedMemory (Strb _ _) = True
writesSharedMemory (Strh _ _) = True
writesSharedMemory (Strsh _ _) = True
writesSharedMemory (Stmfd _ _) = True
writesSharedMemory (Stmia _ _) = True
-- Load-multiple may change the legacy stack bookkeeping as well as registers.
writesSharedMemory (Ldmfd _ _) = True
writesSharedMemory (Ldmia _ _) = True
writesSharedMemory _ = False



cacheToContext
 :: PState a
 -> PState a
 -> IO (PState a)

cacheToContext before after =
  case List.concatMap newAccess (List.zip (slots before) (slots after)) of
    [] -> return after { mem = mem before }
    [fetched] -> return after { mem = taskMemory fetched,
                               nextpc = taskNextPc fetched,
                               nextIssue = nextIssue before + 1 }
    _ -> ioError (userError "PIPELINE UNKNOWN: simultaneous instruction fetches have no defined cache order")
  where
    slots state = let Coord states = coords state in Data.Vec.toList states
    startsFetch AbsTaskState { stage = FI, task = Ready _ } = True
    startsFetch AbsTaskState { stage = WB, task = Done _ } = True
    startsFetch _ = False
    newAccess (old, new)
      | startsFetch old = case new of
          AbsTaskState { stage = DI, task = Fetched fetched _ } -> [fetched]
          AbsTaskState { stage = FI, task = Stalled Structural fetched _ } -> [fetched]
          _ -> []
      -- A previous miss progressing from FI/Stalled to DI/Fetched has already
      -- committed its access. Replaying that snapshot could undo a newer one.
      | otherwise = []




cpsrToContext
  :: (PState a)
  -> IO (PState a)

cpsrToContext s@PState { cpsr, coords = Coord state }
  = do
    let  update (p,c) at@AbsTaskState { task }
            =  case task of
                    Decoded t@Task { taskInstr = i } stub ->
                       (p, block (operators i) c)
                    Done t@Task { taskInstr = i, taskRegisters = file } ->
                       (p, unblock (operators i) c)
                    _ -> (p,c)
         (_,cpsr') = Data.Vec.foldl update (-1,cpsr) state
         s' = s { cpsr = cpsr' }
    return s'


nextAlternatives
  :: (FiveStagePipeline a, Cost a) =>
  (PState a)
  -> IO (Vec3 (AlternativeAbsTask a))

nextAlternatives state@PState { targets }
  = do
    let  Coord vec = coords state
         hazard1 = stalled targets FI vec
         hazard2 = stalled targets DI vec
         hazard3 = stalled targets EX vec
         hazard' = Data.Vec.zipWith (||) hazard1 hazard2
         hazard'' = Data.Vec.zipWith (||) hazard' hazard3
         hazard_ = priority targets (nextpc state) vec
         priorities = Data.Vec.zipWith (||) hazard'' hazard_

    let fun = Data.Vec.map (regularAlternatives state) priorities
    return $ Data.Vec.zipWith (\f abst -> f (stage abst)) fun vec


stalled
  :: Targets
  -> Stage
  -> Vec3 (AbsTaskState a)
  -> Vec3 Bool

stalled targets s vec
   = let  f t@AbsTaskState { stage = my_stage, task } =
               case task of
                    (Stalled r _ _) ->  s == my_stage
                    (Fetched _ _) -> s == my_stage
                    (Decoded _ _) -> s == my_stage
                    (Executed _ _) -> s == my_stage
                    _ ->  False
          vec' = Data.Vec.map f vec
          r0 = getElem 0 vec'
          r1 = getElem 1 vec'
          r2 = getElem 2 vec'
          -- Instruction addresses and branch destinations do not define age.
          -- A loop may issue the same address more than once.
          pc = Data.Vec.map (fmap occurrenceSerial . taskOccurrence . pipelineTask . task) vec
          true = True
          false = False
     in case (r0, r1, r2) of
             (False,False,False) -> false :. false :. false :.()
             (False,False,True)  -> false :. false :. false :.()
             (False,True,False)  -> false :. false :. false :.()
             -- |
             (False,True,True)   -> if getElem 1 pc < getElem 2 pc
                                      then false :. false :. true :.()
                                      else false :. true :. false :.()
             (True,False,False)  -> false :. false :. false :.()
             -- |
             (True,False,True)   -> if getElem 0 pc < getElem 2 pc
                                      then false :. false :. true :.()
                                      else true :. false :. false :.()
             -- |
             (True,True,False)   -> if getElem 0 pc < getElem 1 pc
                                      then false :. true :. false :.()
                                      else true :. false :. false :.()
             -- |
             (True,True,True)    -> if getElem 0 pc < getElem 1 pc && getElem 0 pc < getElem 2 pc
                                      then false :. true :. true :.()
                                   else if getElem 1 pc < getElem 0 pc && getElem 1 pc < getElem 2 pc
                                           then true :. false :. true :.()
                                   else  true :. true :. false :.()

priority
   :: Targets
   ->  Word32
   -> Vec3 (AbsTaskState a)
   -> Vec3 Bool -- (Stage, Bool)

priority targets pc vec
   = let  f t@AbsTaskState { stage = FI, task = Ready _ } = (True, FI)
          f t@AbsTaskState { stage = WB, task = Done _ } = (True, WB)
          f _ = (False, FI)
          ready = Data.Vec.map f vec
          r0 = getElem 0 ready
          r1 = getElem 1 ready
          r2 = getElem 2 ready
          --true = (FI, True)
          --false = (FI, False)
          true = True
          false = False
     in case  (r0, r1, r2) of
              ((False,_), (False,_), (False,_)) -> false :. false :. false :.()
              ((False,_), (False,_) ,(True,_))  -> false :. false :. false :.()
              ((False,_) ,(True,_), (False,_))  -> false :. false :. false :.()
              -- |
              ((False,_), (True,FI), (True,FI))  -> false :. false :. true :.()
              ((False,_), (True,WB), (True,FI))  -> false :. false :. true :.()
              ((False,_), (True,FI), (True,WB))  -> false :. true :. false :.()

              ((True,_), (False,_), (False,_))  -> false :. false :. false :.()
              -- |
              ((True,FI), (False,_), (True,FI)) -> false :. false :. true :.()
              ((True,WB), (False,_), (True,FI)) -> false :. false :. true :.()
              ((True,FI), (False,_), (True,WB)) -> true :. false :. false :.()

              -- |
              ((True,FI), (True,FI), (False,_))   -> false :. true :. false :.()
              ((True,WB), (True,FI), (False,_))   -> false :. true :. false :.()
              ((True,FI), (True,WB), (False,_))   -> true :. false :. false :.()

              -- |
              ((True,FI), (True,FI), (True,FI))   -> false :. true :. true :.()
              ((True,FI), (True,FI), (True,WB))   -> true :. true :. false :.()
              ((True,FI), (True,WB), (True,FI))   -> true :. false :. true :.()
              ((True,WB), (True,FI), (True,FI))   -> false :. true :. true :.()




regularAlternatives
  :: (FiveStagePipeline a, Cost a) => PState a
  -> Bool -> Stage -> AlternativeAbsTask a
regularAlternatives state@PState { simtime = t, nextpc, nextIssue, mem,
                                  regfile, busytime = b, parallelP }
                    hazards FI cycles (Ready task)
  | not hazards =
      let task' = task { taskInstr = Nop, taskNextPc = nextpc,
                         taskMemory = mem, taskRegisters = regfile,
                         taskOccurrence = Just (InstructionOccurrence nextpc nextIssue) }
      in fetchInstrAlternatives (reset t b cycles) parallelP task'
regularAlternatives state@PState { simtime = t, nextpc, nextIssue, mem,
                                  shared, regfile, busytime = b, parallelP }
                    _ WB cycles (Done task) =
  let task' = task { taskInstr = Nop, taskNextPc = nextpc,
                     taskMemory = mem, taskShared = shared, taskRegisters = regfile,
                     taskOccurrence = Just (InstructionOccurrence nextpc nextIssue) }
  in fetchInstrAlternatives (reset t b cycles) parallelP task'
regularAlternatives state hazards stage cycles task =
  (:[]) <$> regular state hazards stage cycles task

regular
  :: (FiveStagePipeline a, Cost a) => (PState a)
  -> Bool -- [(Stage, Bool)]
  -> Stage
  -> (AbsTask a)

regular vec@PState { simtime = t, nextpc, nextIssue, cpsr, mem, regfile, busytime = b, parallelP } hazards FI
   = do
     \ cycles state ->
       do
       case state of
            Ready task -> do
                          if not hazards
                              then let task' = task { taskInstr = Nop, taskNextPc = nextpc,
                                                     taskMemory = mem, taskRegisters = regfile,
                                                     taskOccurrence = Just (InstructionOccurrence nextpc nextIssue) }
                                       cycles' = reset t b cycles
                                   in fetchInstr cycles' parallelP task'
                              else do
                                   return $ AbsTaskState { property = reset t b cycles, stage = FI,
                                                           task = Ready task }
            Stalled _ task s -> do
                                let i = taskInstr task
                                    cycles' = update t b cycles
                                    cpsr' = unblock (operators i) (taskCpsr task)
                                    task' = task { taskCpsr = cpsr }
                                return $ AbsTaskState { property = fetchedInstr cycles', stage = DI,
                                                        task = Fetched task' s }

regular vec@PState { simtime = t, nextpc, cpsr, regfile, mem, shared} hazards DI
   = do
     let contextData task
            = task { taskRegisters = regfile, taskShared = shared }

         contextCpsr task
            = task  { taskCpsr = cpsr, taskShared = shared }

     \ cycles state ->
       do
       if not hazards
           then case  state of
                      Fetched task s -> do
                        let task' = (contextCpsr . contextData) task
                        stub' <- decodeOperands task' regfile s
                        decodeInstr cycles task' stub'

                      Stalled _ task s -> do
                        let task' = (contextCpsr . contextData) task
                        stub' <- decodeOperands task' regfile s
                        decodeInstr cycles task' stub'

           else case  state of
                      Fetched task s  -> let task' = contextCpsr task
                                        in return $ AbsTaskState { property = dataHazard cycles,
                                                                   stage = DI,
                                                                   task = Stalled Data task' s }
                      Stalled r task s -> let task' = contextCpsr task
                                         in return $ AbsTaskState { property = dataHazard cycles,
                                                                    stage = DI,
                                                                    task = Stalled r task' s }

regular vec@PState { simtime = t, stableP } hazards EX
   = \cycles state ->
       let advance task stub =
             if not hazards
               then executeInstr cycles stableP task stub
               else return $ AbsTaskState { property = dataHazard cycles,
                                            stage = EX, task = Stalled Structural task stub }
       in case state of
            Decoded task stub -> advance task stub
            Stalled Structural task stub -> advance task stub
            _ -> ioError (userError "PIPELINE UNKNOWN: invalid execute-stage task")


regular vec@PState { simtime = t, nextpc, cpsr, regfile, mem, shared, stableP } _ MEM
   = \ cycles (Executed task s) ->
        do
        -- Data memory is read at MEM, after earlier cycles have committed.
        -- Fetch/decode snapshots can predate an intervening store.
        let task' = task { taskRegisters = regfile, taskShared = shared }
        wb <- memoryInstr cycles stableP task' s
        return wb


regular vec@PState { simtime = t, nextpc = pc, nextIssue, mem = m, shared = s, regfile, targets, busytime = b,
                     parallelP } hazards WB
   = do
     \ cycles ( Done task@Task { taskInstr = i' , taskRegisters = file' } ) ->
      do let cycles' = reset t b cycles
         let task' = task { taskInstr = Nop, taskNextPc = pc, taskShared = s, taskMemory = m,
                            taskRegisters = regfile,
                            taskOccurrence = Just (InstructionOccurrence pc nextIssue) }
         fetchInstr cycles' parallelP task'
