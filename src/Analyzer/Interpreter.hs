-----------------------------------------------------------------------------
--
-- Module      :  Analyzer.Interpreter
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
{-# LANGUAGE NamedFieldPuns  #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE UndecidableInstances #-}
module Analyzer.Interpreter
  ( transf, transfFrontier, transfFrontierBounded, transfFrontierAlternatives, transfFrontierAlternativesBounded, transfFrontiers, targetPc
  , PipelineHistory (..), PipelineExecution (..), FrontierTransfer (..)
  , simulateAlternatives
  ) where


-----------------------------------------------------------------------------
-- Standard libraries.
-----------------------------------------------------------------------------
import Prelude hiding (read)
import System.IO.Unsafe
import Data.Map hiding (update)
import Data.Word
import Data.Maybe
import qualified Data.List as List
import qualified Data.Vec as Vec
import Control.Monad
import Control.Exception
import Control.Monad.State hiding (lift,join)

-----------------------------------------------------------------------------
-- Local libraries.
-----------------------------------------------------------------------------
import Analyzer.Semantics
import Analyzer.Chaotic
import Analyzer.ProgramFlow
import Analyzer.Chaotic
import Analyzer.Certificate
import Analyzer.PipelineModel
import Analyzer.ScreenPrinter
import Analyzer.Label
import Analyzer.Lattice
import Analyzer.Container
import Analyzer.ValueAbstraction
import Analyzer.Interleavings
import Arm.CPU
import Arm.Pipeline hiding (update)
import Arm.Instruction
import Arm.Operand
import Arm.RegisterName
import Arm.Register



instance (Show a, Eq a, Ord a, Cost a, Show (Core a)) => Abstractable (CPU a) where
  apply s f
    = do invs' <- (f . invs) s
         instrument s invs'

  lift r f side cert
    =  do
       cpu <- read cert r
       let cpu' = unsafePerformIO $ updateCallingContext r cpu
       cpu'' <- f cpu'
       let r' = unsafePerformIO $ returnCallingContext r cpu''
       cert'' <- chaotic r' cert side cpu''
       return (r', cert'')

-- | Instantiation of the transition functions
transf
   :: (Show a, Cost a, Eq a, Ord a, FiveStagePipeline a, Abstractable (CPU a))
   => ACC
   -> (Rel (St (CPU a)))
   -> (RelAbs (St (CPU a)))

transf side r
   =  \s -> do
        let sim (Exec i) = \cpu -> return $ unsafePerformIO $
                                   evalStateT simulate
                                   SimContext { simRel = r,
                                                simCPU = cpu {active = running s},
                                                simInstrs = i:[] }
            sim (Threaded i) = \cpu -> return $ unsafePerformIO $
                                       evalStateT simulate
                                       SimContext { simRel = r,
                                                    simCPU = cpu {active = running s},
                                                    simInstrs = i:[]}
            sim (Interleaved i) = \cpu -> return $ unsafePerformIO $
                                          evalStateT simulate
                                          SimContext { simRel = r,
                                                       simCPU = cpu {active = running s},
                                                       simInstrs = i:[]}
            sim (Cons i l) = let instrs = toListExpr (Cons i l)
                             in \cpu -> return $ unsafePerformIO $
                                        evalStateT simulate
                                        SimContext { simRel = r,
                                                     simCPU = cpu {active = running s},
                                                     simInstrs =  instrs }
            step = (sim . expr) r
            eval = lift r step side
        apply s eval


-- | Chronological instruction-completion snapshots, never a set of inputs.
-- Keep this distinct from the singleton endpoint carried by executionLive.
newtype PipelineHistory a = PipelineHistory { pipelineSnapshots :: [PState a] }

-- | One complete timed continuation, with its own history and charge. The
-- coordinated must-cache calculation is deterministic for each complete input;
-- the plural interface preserves distinct incoming CPU/context alternatives.
data PipelineExecution a = PipelineExecution
  { executionLive :: CPU a
  , executionHistory :: PipelineHistory a
  , executionCharge :: Int
  }

-- | The destination after Container.store has normalized branch controls and
-- updated the call stack. Evidence is separate and must not be resumed.
data FrontierTransfer a = FrontierTransfer
  { frontierRelation :: Rel (St (CPU a))
  , frontierLive :: Node (CPU a)
  , frontierEvidence :: Invs (CPU a)
  , frontierCharge :: Int
  }

-- | Pointwise lifting over complete alternatives. A PState alone omits the
-- outer resource state and call context; callers must supply those together.
-- Each evalStateT starts with that input's resources and full instruction sequence.
simulateAlternatives
  :: (Show a, Ord a, FiveStagePipeline a)
  => Rel (St (CPU a)) -> [CPU a] -> IO [PipelineExecution a]
simulateAlternatives r inputs = do
  supportedRelation r
  fmap concat $ forM inputs $ \cpu -> do
    requireActiveCore cpu
    evalStateT (simulateLiveAlternativesUsing Nothing)
      SimContext { simRel = r, simCPU = cpu,
                   simInstrs = toListExpr (expr r) }

-- These public boundaries also enforce the control-transfer boundary used by
-- graph reduction. Conditional alternatives and calls/returns have their own
-- transfer; repeated ordinary instructions are distinguished by occurrence.
supportedRelation :: Rel (St (CPU a)) -> IO ()
supportedRelation r = do
  unless (sequential (expr r)) $
    ioError (userError "PIPELINE UNKNOWN: threaded/interleaved transfer requires separate semantics")
  let instructions = toListExpr (expr r)
  forM_ instructions $ \instruction -> case aluOperands instruction of
    Just (Left reason) -> ioError (userError ("SEMANTICS UNKNOWN: " ++ reason))
    _ -> return ()
  when (length instructions > 1 &&
        any (\instruction -> branchInstr instruction || mayWriteProgramCounter instruction) instructions) $
    ioError (userError "CONTROL FLOW UNKNOWN: a control transfer requires its own instruction boundary")
  where
    sequential (Exec _) = True
    sequential (Cons _ rest) = sequential rest
    sequential _ = False

requireActiveCore :: CPU a -> IO ()
requireActiveCore BottomCPU =
  ioError (userError "PIPELINE UNKNOWN: bottom CPU in a live alternative")
requireActiveCore cpu = unless (Data.Map.member (snd (active cpu)) (multi cpu)) $
  ioError (userError "PIPELINE UNKNOWN: missing active core")

-- | Each alternative has its own source map, context updates and PC check.
-- A failed transfer fails the whole collection, never silently removes it.
transfFrontiers
  :: (Show a, Ord a, FiveStagePipeline a)
  => Rel (St (CPU a)) -> [St (CPU a)] -> IO [FrontierTransfer a]
transfFrontiers r inputs = concat <$> mapM (transfFrontierAlternatives r) inputs

-- | Transfer a single live continuation. Unlike 'transf', this does not read
-- accumulated invariants, invoke chaotic iteration, or infer an edge count.
-- The caller supplies only the current source node and checks feasibility.
-- Keeping store separate from chaotic also handles a self-edge correctly.
transfFrontier
   :: (Show a, Cost a, Ord a, FiveStagePipeline a)
   => Rel (St (CPU a))
   -> St (CPU a)
   -> IO (FrontierTransfer a)
transfFrontier r s = transfFrontierAlternatives r s >>= uniqueCompletion

-- | A local certificate must not turn one closure obligation into an
-- unbounded scheduler run. Exhaustion is Unknown, never infeasibility.
transfFrontierBounded
   :: (Show a, Cost a, Ord a, FiveStagePipeline a)
   => Int -> Rel (St (CPU a)) -> St (CPU a) -> IO (FrontierTransfer a)
transfFrontierBounded limit r s = transfFrontierAlternativesBounded limit r s >>= uniqueCompletion

-- Single-result compatibility entry points cannot discard an alternative.
uniqueCompletion :: [a] -> IO a
uniqueCompletion [result] = return result
uniqueCompletion _ = ioError (userError "PIPELINE UNKNOWN: collecting transfer requires plural continuations")

transfFrontierAlternatives
   :: (Show a, Ord a, FiveStagePipeline a)
   => Rel (St (CPU a)) -> St (CPU a) -> IO [FrontierTransfer a]
transfFrontierAlternatives = transfFrontierUsing Nothing

transfFrontierAlternativesBounded
   :: (Show a, Ord a, FiveStagePipeline a)
   => Int -> Rel (St (CPU a)) -> St (CPU a) -> IO [FrontierTransfer a]
transfFrontierAlternativesBounded limit = transfFrontierUsing (Just limit)

transfFrontierUsing
   :: (Show a, Cost a, Ord a, FiveStagePipeline a)
   => Maybe Int -> Rel (St (CPU a)) -> St (CPU a) -> IO [FrontierTransfer a]
transfFrontierUsing budget r s = do
  supportedRelation r
  unless (ipoint (source r) == ipoint (labelSt s)) $
    ioError (userError "PIPELINE UNKNOWN: control-flow source mismatch")
  sourceNode <- maybe (ioError (userError "PIPELINE UNKNOWN: missing current source"))
                      return (Data.Map.lookup (ipoint (source r)) (invs s))
  requireActiveCore (value sourceNode)
  unless (active (value sourceNode) == activeSt s) $
    ioError (userError "PIPELINE UNKNOWN: live alternative active core disagrees with continuation")
  -- Accumulated destination evidence must not participate in store's context
  -- updates. The source is the only live input, including on a self-edge.
  let sourceInvs = Data.Map.singleton (ipoint (source r)) sourceNode
  cpu <- read sourceInvs r
  current <- updateCallingContext r cpu
  executions <- evalStateT (simulateLiveAlternativesUsing budget)
    SimContext { simRel = r, simCPU = current { active = activeSt s, stable = False },
                 simInstrs = toListExpr (expr r) }
  forM executions $ \execution -> do
    let result = executionLive execution
    actual <- returnCallingContext r result
    -- A syntactic return/call edge cannot stand in for a different computed
    -- program counter. Accept only a singleton control target matching this
    -- continuation; otherwise the frontier would omit possible executions.
    let core = multi result ! snd (active result)
        file = registers core
        expected = if exit (sink actual) && ppoint (sink actual) == -1
                     then 0 else 4 * ppoint (sink actual)
    unless (infeasiblePath file) $ do
      let (lo,hi) = fromValue (getReg file R15)
      unless (expected >= 0 && expected <= toInteger (maxBound :: Word32) &&
              lo == hi && toInteger lo == expected) $
        ioError (userError ("CONTROL FLOW UNKNOWN: computed program counter " ++ show (lo,hi) ++
          " does not match " ++ show (sink actual) ++ " after " ++ show (expr r) ++
          " from " ++ show (source r)))
    stored <- store sourceInvs actual result
    let destination = ipoint (sink actual)
    node <- maybe (ioError (userError "PIPELINE UNKNOWN: missing live destination"))
                  return (Data.Map.lookup destination stored)
    -- Container stores the post-call/return stack on Node. Make the live CPU
    -- agree with it too; never resume the pre-store CPU returned by simulation.
    let live = node { value = (value node) { context = contexts node } }
        evidence = Data.Map.insert destination
          (node { value = withHistory (executionHistory execution) (value node) }) stored
    return FrontierTransfer { frontierRelation = actual, frontierLive = live,
                              frontierEvidence = evidence,
                              frontierCharge = executionCharge execution }



simulate
   :: (Show a, Eq a, FiveStagePipeline a, Ord a) =>
   StateT (SimContext a) IO (CPU a)

simulate = do
  execution <- simulateLive
  return (withHistory (executionHistory execution) (executionLive execution))

-- The endpoint is returned explicitly by collection. It is not reconstructed
-- by taking the last member of a list whose meaning might be alternatives.
simulateLive
   :: (Show a, Ord a, FiveStagePipeline a)
   => StateT (SimContext a) IO (PipelineExecution a)
simulateLive = simulateLiveUsing Nothing

simulateLiveUsing
   :: (Show a, Ord a, FiveStagePipeline a)
   => Maybe Int -> StateT (SimContext a) IO (PipelineExecution a)
simulateLiveUsing budget = simulateLiveAlternativesUsing budget >>= liftIO . uniqueCompletion

-- Each input continuation carries its full CPU, pipeline and retirement history.
-- The common instruction boundary is identical inside and outside a Cons.
simulateLiveAlternativesUsing
   :: (Show a, Ord a, FiveStagePipeline a)
   => Maybe Int -> StateT (SimContext a) IO [PipelineExecution a]
simulateLiveAlternativesUsing budget = do
  initialContext <- get
  let relation = simRel initialContext
  liftIO (supportedRelation relation)
  input <- merge
  liftIO $ evalStateT (advance input initialContext input [] []) (0 :: Int)
  where
    advance origin context input snapshots occurrences = case simInstrs context of
      [] -> liftIO $ ioError (userError "PIPELINE UNKNOWN: empty instruction sequence")
      instruction:rest -> do
        (occurrence, selected) <- liftIO $ evalStateT (next instruction input) context
        completions <- completeAlternatives budget (simRel context) occurrence instruction selected
        fmap concat $ forM completions $ \(task,endpoint) -> do
          cpu <- liftIO $ evalStateT (update (task,[endpoint])) context
          let history = endpoint:snapshots
              identities = occurrence:occurrences
          if List.null rest then do
            -- The starting boundary belongs to this complete transfer. Each
            -- branch has the same initial CPU but its own subsequent clocks.
            charge <- liftIO $ chargeCompletions origin endpoint
              (zip (reverse identities) (toListExpr (expr (simRel context)))) (reverse history)
            return [PipelineExecution cpu (PipelineHistory (reverse history)) charge]
          else advance origin context {simCPU = cpu,simInstrs = rest}
                 (importResources cpu endpoint) history identities

completeAlternatives
  :: (Show a, Ord a, FiveStagePipeline a)
  => Maybe Int -> Rel (St (CPU a)) -> InstructionOccurrence -> Instruction
  -> PState a -> StateT Int IO [(Task,PState a)]
completeAlternatives budget relation occurrence instruction input = do
  prepared <- liftIO $ prepareBranch occurrence input
  go prepared
  where
    go state = do
      used <- get
      when (maybe False (used >=) budget) $
        liftIO $ ioError (userError "PIPELINE UNKNOWN: local transfer step budget exhausted")
      put (used + 1)
      outcomes <- liftIO $ stepAlternatives (sink relation) occurrence instruction state
      fmap concat $ forM outcomes $ \result -> do
        done <- liftIO $ isDone occurrence result
        case done of
          Nothing -> go result
          Just task
            | taskInstr task == instruction -> return [(task,keep result)]
            | otherwise -> liftIO $ ioError (userError "PIPELINE UNKNOWN: completed instruction mismatch")

-- Each chronological retirement pays at least the clock advance since the
-- preceding boundary and retains its original task-cost observation. Summing
-- these state-dependent charges telescopes over the model clock. The pipeline
-- transformer contract supplies the separate stage/composition premises.
chargeCompletions :: Cost a => PState a -> PState a
                 -> [(InstructionOccurrence, Instruction)] -> [PState a] -> IO Int
chargeCompletions input endpoint instructions history = do
  unless (length instructions == length history && not (List.null history)) $
    unknown "instruction/completion occurrence mismatch"
  (clock, total) <- foldM charge (simtime input, 0) (zip instructions history)
  unless (clock == simtime endpoint) $ unknown "completion clock differs from live endpoint"
  return total
  where
    unknown reason = ioError (userError ("TIMING UNKNOWN: " ++ reason))
    charge (previous, total) ((occurrence,instruction), current) = do
      let now = simtime current
          Coord slots = coords current
      unless (previous >= 0 && now >= previous) $ unknown "nonmonotone retirement clock"
      cost <- case [slot | slot <- Vec.toList slots, stage slot == WB] of
        [AbsTaskState { task = Done task, property = cost }]
          | taskInstr task == instruction && taskOccurrence task == Just occurrence -> return (relative cost)
        _ -> unknown "retirement has no unique matching writeback charge"
      unless (cost >= 0) $ unknown "negative retired instruction charge"
      let next = toInteger total + toInteger (max (now - previous) cost)
      unless (next <= toInteger (maxBound :: Int)) $ unknown "transfer charge overflow"
      return (now, fromInteger next)

withHistory :: PipelineHistory a -> CPU a -> CPU a
withHistory (PipelineHistory snapshots) cpu =
  cpu { multi = Data.Map.adjust (\core -> core { pipeline = snapshots })
                  (snd (active cpu)) (multi cpu) }


collection :: Show a
              => (InstructionOccurrence -> Instruction -> PState a -> StateT (SimContext a) IO (Task, PState a))
              -> PState a -> StateT (SimContext a) IO (Task, PState a, [PState a], [InstructionOccurrence])

collection f s
  = do
    instructions <- gets simInstrs
    (i,is) <- case instructions of
      [] -> liftIO $ ioError (userError "PIPELINE UNKNOWN: empty instruction sequence")
      first:rest -> return (first,rest)
    (occurrence, input) <- next i s
    (s', y) <- f occurrence i input
    -- updateCPU exports every completed instruction, not only the last one
    -- in a Cons block. Retain its full pipeline endpoint and chronological
    -- snapshot; importResources supplies updateHS for the next instruction.
    cpu <- update (s', [y])
    modify (\c -> c { simCPU = cpu })
    if is == []
       then return (s', y, [y], [occurrence])
       else do
            (s'', endpoint, ys, occurrences) <- withStateT (\c -> c { simInstrs = is })
              (collection f (importResources cpu y))
            return (s'', endpoint, y : ys, occurrence : occurrences)

next :: Instruction -> PState a -> StateT (SimContext a) IO (InstructionOccurrence, PState a)
next instruction input
  =  do
     rel <- gets simRel
     cpu <- gets simCPU
     remaining <- gets simInstrs
     let offset = toInteger (length (toListExpr (expr rel)) - length remaining)
         sourceAddress = 4 * (ppoint (source rel) + offset)
     unless (sourceAddress >= 0 && sourceAddress <= toInteger (maxBound :: Word32) - 4) $
       liftIO $ ioError (userError "CONTROL FLOW UNKNOWN: instruction address is outside the supported word range")
     occurrence <- liftIO (selectOccurrence (fromInteger sourceAddress) instruction input)
     pc <- liftIO $ targetPc_ offset rel instruction (context cpu)
     let t' = List.filter (\a -> fst a /= occurrence) (targets input)
     return (occurrence, input {targets = (occurrence, pc) : t'})


targetPc_ _ r (Ldmfd _ (Mrg regs)) []
  | any (`elem` [PC,R15]) regs
  = return 0

targetPc_ _ r (Ldmfd _ (Mrg regs)) (c:[])
  | any (`elem` [PC,R15]) regs
  = return $ fromIntegral $ 4 * (ppoint c)

targetPc_ _ r (Ldmfd _ (Mrg regs)) (c:cs)
  | any (`elem` [PC,R15]) regs
  =  do
     let pc =  let hook = takeWhile (== c) cs
               in case hook of
                       [] -> fromIntegral $ 4 * (ppoint c)
                       (h:hs) -> fromIntegral $ 4 * (ppoint h)
     return pc

targetPc_ offset r i _
  =  do
     let id = if branchInstr i
                 then (ppoint . sink) r
                 else 1 + offset + (ppoint . source) r
         pc = fromIntegral $ 4 * id
     return pc

targetPc (ExitL l, _) []
  = return 0

targetPc (ExitL l,_) (c:[])
  = return $ fromIntegral $ 4 * (ppoint c)

targetPc (ExitL l,_) (c:cs)
  =  do
     let pc =  let hook = takeWhile (== c) cs
               in case hook of
                       [] -> fromIntegral $ 4 * (ppoint c)
                       (h:hs) -> fromIntegral $ 4 * (ppoint h)
     return pc

targetPc (label,_) _
  =  do
     let pc = fromIntegral $ 4 * (ppoint label)
     return pc

squash
 :: (FiveStagePipeline a, Show a, Ord a) => InstructionOccurrence
 -> Instruction
 -> PState a
 -> StateT (SimContext a) IO (Task, PState a)

squash = squashUsing Nothing

squashUsing
 :: (FiveStagePipeline a, Show a, Ord a) => Maybe Int -> InstructionOccurrence
 -> Instruction -> PState a -> StateT (SimContext a) IO (Task, PState a)
squashUsing budget occurrence instr pipe
  = do
    rel <- gets simRel
    let go used state =
           do
           when (maybe False (used >=) budget) $
             liftIO $ ioError (userError "PIPELINE UNKNOWN: local transfer step budget exhausted")
           state' <- liftIO $ step (sink rel) occurrence instr state
           done <- liftIO $ isDone occurrence state'
           case  done of
                 Nothing -> go (used + 1) state'
                 Just task ->
                    if  instr == taskInstr task
                        then liftIO $ return (task, keep state')
                        else error ("instruction mismatch " ++ show (taskInstr task))
    prepared <- liftIO (prepareBranch occurrence pipe)
    go 0 prepared
