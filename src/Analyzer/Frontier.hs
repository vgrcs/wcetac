{-# LANGUAGE BangPatterns #-}
-- | Bounded exploration of the structured abstract execution semantics.
-- A resource limit produces Unknown, never a finite execution-count claim.
module Analyzer.Frontier ( explore, exploreAlternatives, exploreWithTiming,
                           exploreAlternativesWithTiming, defaultFlowBudget ) where

import Control.Monad (unless, when)
import qualified Data.List as List
import qualified Data.Map.Strict as Map

import Analyzer.Certificate
import Analyzer.Interpreter (transfFrontier, FrontierTransfer (..))
import qualified Analyzer.IR as IR
import Analyzer.Label
import Analyzer.Lattice
import Analyzer.PipelineModel (FiveStagePipeline)
import Analyzer.ProgramFlow (Forkable (compl))
import Analyzer.Semantics
import Analyzer.ValueAbstraction (Value (CtrVal))
import Arm.CPU
import Arm.Pipeline (Cost)
import Arm.Register (getReg)
import Arm.RegisterName (RegisterName (CPSR))

defaultFlowBudget :: Int
defaultFlowBudget = 10000

unknown :: String -> IO a
unknown reason = ioError (userError ("LOOP BOUND UNKNOWN: " ++ reason))

-- | Every work item has its own current CPU, call context and cumulative
-- counts. Certificate history is write-only during exploration. Only after
-- all work items terminate do we expose the componentwise maximum counts.
-- The budget counts attempted relation transfers, including infeasible ones.
explore
  :: (Show a, Cost a, Ord a, FiveStagePipeline a)
  => Int -> IR.CFG (St (CPU a)) -> St (CPU a) -> IO (St (CPU a))
explore limit graph initialState = exploreAlternatives limit graph [initialState]

exploreWithTiming
  :: (Show a, Cost a, Ord a, FiveStagePipeline a)
  => Int -> IR.CFG (St (CPU a)) -> St (CPU a) -> IO (St (CPU a), TimingEvidence)
exploreWithTiming limit graph initialState = exploreAlternativesWithTiming limit graph [initialState]

-- | Explore a collecting set of complete entry alternatives. Resource state,
-- call stack and the subsequently accumulated count vector stay separate.
-- The common graph starts at the same label/core for every input. The result
-- is evidence and maximum counts, not a CPU that may be resumed as a join.
exploreAlternatives
  :: (Show a, Cost a, Ord a, FiveStagePipeline a)
  => Int -> IR.CFG (St (CPU a)) -> [St (CPU a)] -> IO (St (CPU a))
exploreAlternatives limit graph initialStates =
  fst <$> exploreAlternativesWithTiming limit graph initialStates

-- | The ledger is write-only like invariant history. Its cost maxima cannot
-- influence simulation, branch feasibility, or termination of any work item.
exploreAlternativesWithTiming
  :: (Show a, Cost a, Ord a, FiveStagePipeline a)
  => Int -> IR.CFG (St (CPU a)) -> [St (CPU a)] -> IO (St (CPU a), TimingEvidence)
exploreAlternativesWithTiming _ _ [] = unknown "no initial alternatives supplied"
exploreAlternativesWithTiming limit graph initialStates@(initialState:_) = do
  when (limit <= 0) $ unknown "the exploration budget must be positive"
  let at = ipoint (labelSt initialState)
  unless (all (\s -> labelSt s == labelSt initialState && activeSt s == activeSt initialState)
              initialStates) $
    unknown "initial alternatives must share the entry label and active core"
  entries <- mapM (\s -> do
    start <- currentNode s
    case value start of
      BottomCPU -> unknown "bottom CPU in a live continuation"
      cpu -> unless (active cpu == activeSt s) $
        unknown "initial alternative active core disagrees with continuation"
    core <- activeCore (value start)
    unless (length (pipeline core) == 1) $
      unknown "a live continuation must have exactly one current pipeline state"
    let node = reset start
    return s { invs = Map.singleton at node, edges = Map.empty }) initialStates
  let history = Map.unionsWith mergeNode (map invs entries)
  (finished, counts, costs, observed) <- walk 0 0 Map.empty Map.empty history [([graph], s) | s <- entries]
  when (finished == 0) $ unknown "no feasible terminating continuation"
  let zeros = Map.fromList
        [ ((ipoint (source r), ipoint (sink r)), TopL 0) | r <- IR.toList graph ]
      finalCounts = Map.unions [counts, zeros, Map.map (const (TopL 0)) costs]
      -- Static return-to-exit placeholders may be unexecuted. Retaining them
      -- with zero capacity/charge is harmless; actual returns keep their own
      -- destination keys. No charge is silently invented for a visited edge.
      finalCosts = Map.union costs (Map.map (const 0) finalCounts)
  return (initialState { invs = Map.union observed (invs initialState),
                         edges = finalCounts },
          TimingEvidence at finalCosts)
  where
    walk !_ !finished counts costs history [] = return (finished, counts, costs, history)
    walk !used !finished counts costs history (([], s):pending) = do
      node <- currentNode s
      unless (exit (labelSt s) && ipoint (labelSt s) == -1 && null (contexts node)) $
        unknown ("unfinished continuation at " ++ show (labelSt s))
      walk used (finished + 1) (Map.unionWith max counts (edges s)) costs history pending
    walk !used !finished counts costs history ((cfg:todo, s):pending) = case cfg of
      IR.EmptyGraph -> walk used finished counts costs history ((todo, s):pending)
      IR.Seq a b -> walk used finished counts costs history ((a:b:todo, s):pending)
      IR.Leaf r -> do
        when (used >= limit) $
          unknown ("exploration budget exhausted after " ++ show used ++ " transfers")
        result <- advance r s
        case result of
          Nothing -> walk (used + 1) finished counts costs history pending
          Just (next, fresh, actual, charge) ->
            let history' = record actual fresh history
                pair = (ipoint (source actual), ipoint (sink actual))
                costs' = Map.insertWith max pair charge costs
            in walk (used + 1) finished counts costs' history' ((todo, next):pending)
      IR.Choice guard left right -> do
        alternative <- complement s
        walk used finished counts costs history
          ((IR.Leaf guard:left:todo, s):(right:todo, alternative):pending)
      -- MOP places the complementary fall-through after Rec. Retain that
      -- continuation at EVERY test; its transfer will check feasibility.
      IR.Rec (IR.Leaf guard) body -> do
        alternative <- complement s
        walk used finished counts costs history
          ((todo, alternative):(IR.Leaf guard:body:cfg:todo, s):pending)
      _ -> unknown "unsupported recursive or concurrent control-flow structure"

    complement s = do
      node <- currentNode s
      core <- activeCore (value node)
      case getReg (registers core) CPSR of
        CtrVal _ -> compl s
        _ -> unknown "missing comparison flags for complementary continuation"

    advance r s = do
      unless (ipoint (source r) == ipoint (labelSt s)) $
        unknown ("control-flow source mismatch at " ++ show (labelSt s))
      unless (sequential (expr r)) $
        unknown "threaded/interleaved transfer requires a separate frontier semantics"
      let instructions = toListExpr (expr r)
      unless (length instructions == length (List.nub instructions)) $
        unknown "repeated instruction in a block requires position-aware pipeline simulation"
      node <- currentNode s
      let current = reset node
          cpu = value current
      core <- activeCore cpu
      unless (length (pipeline core) == 1) $
        unknown "a live continuation must have exactly one current pipeline state"
      transfer <- transfFrontier r s
        { invs = Map.singleton (ipoint (source r)) current }
      let actual = frontierRelation transfer
          fresh = frontierEvidence transfer
          result = frontierLive transfer
          destination = ipoint (sink actual)
      -- store records the raw infeasibility flag before normalizing control.
      if infeasibleNode result then return Nothing else do
        let edge = (ipoint (source actual), destination)
            previous = Map.findWithDefault (TopL 0) edge (edges s)
        count <- case previous of
          TopL n | n >= 0 && n < maxBound -> return (TopL (n + 1))
          _ -> unknown "execution-count overflow or invalid counter"
        -- The interpreter returns the endpoint explicitly. Chronological
        -- snapshots are only passed to record, never selected or resumed.
        let next = s { labelSt = sink actual,
                       invs = Map.singleton destination (reset result),
                       edges = Map.insert edge count (edges s) }
        return (Just (next, fresh, actual, frontierCharge transfer))

    currentNode s = maybe (unknown "missing current continuation") return
                         (Map.lookup (ipoint (labelSt s)) (invs s))
    activeCore BottomCPU = unknown "bottom CPU in a live continuation"
    activeCore cpu = maybe (unknown "missing active core") return
                          (Map.lookup (snd (active cpu)) (multi cpu))

    -- Avoid Invs.join's coarse CPU equality shortcut: timing evidence must
    -- survive even when register values compare equal. Source control bits
    -- are transient; only its return redirects are accumulated.
    record actual fresh history =
      let dst = ipoint (sink actual)
          src = ipoint (source actual)
          result = fresh Map.! dst
          withDestination = Map.insertWith mergeNode dst (reset result) history
      in if src == dst then withDestination else
           case Map.lookup src fresh of
             Nothing -> withDestination
             Just sourceNode -> Map.adjust
               (\old -> old { redirect = mergeRedirects (redirect old) (redirect sourceNode) })
               src withDestination

    reset node = node { stableFixpoint = False, stableLoop = False,
                        stableValue = [], insideLoop = No,
                        value = case value node of
                          BottomCPU -> BottomCPU
                          cpu -> cpu { stable = False } }
    mergeNode new old = old
      { value = join (value old) (value new),
        contexts = List.nub (contexts old ++ contexts new),
        redirect = mergeRedirects (redirect old) (redirect new),
        infeasibleNode = False }

sequential :: Expr -> Bool
sequential (Exec _) = True
sequential (Cons _ rest) = sequential rest
sequential _ = False

mergeRedirects :: Redirects -> Redirects -> Redirects
mergeRedirects Nothing b = b
mergeRedirects a Nothing = a
mergeRedirects (Just a) (Just b) = Just (List.nub (a ++ b))
