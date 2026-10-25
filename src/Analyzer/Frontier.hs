{-# LANGUAGE BangPatterns #-}
-- | Bounded exploration of the structured abstract execution semantics.
-- A resource limit produces Unknown, never a finite execution-count claim.
module Analyzer.Frontier ( explore, defaultFlowBudget ) where

import Control.Monad (unless, when)
import qualified Data.List as List
import qualified Data.Map.Strict as Map

import Analyzer.Certificate
import Analyzer.Interpreter (transfFrontier)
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
explore limit graph initialState = do
  when (limit <= 0) $ unknown "the exploration budget must be positive"
  start <- currentNode initialState
  let at = ipoint (labelSt initialState)
      live = initialState { invs = Map.singleton at (reset start), edges = Map.empty }
      history = Map.singleton at (reset start)
  (finished, counts, observed) <- walk 0 0 Map.empty history [([graph], live)]
  when (finished == 0) $ unknown "no feasible terminating continuation"
  let zeros = Map.fromList
        [ ((ipoint (source r), ipoint (sink r)), TopL 0) | r <- IR.toList graph ]
  return initialState { invs = Map.union observed (invs initialState),
                        edges = Map.union counts zeros }
  where
    walk !_ !finished counts history [] = return (finished, counts, history)
    walk !used !finished counts history (([], s):pending) = do
      node <- currentNode s
      unless (exit (labelSt s) && ipoint (labelSt s) == -1 && null (contexts node)) $
        unknown ("unfinished continuation at " ++ show (labelSt s))
      walk used (finished + 1) (Map.unionWith max counts (edges s)) history pending
    walk !used !finished counts history ((cfg:todo, s):pending) = case cfg of
      IR.EmptyGraph -> walk used finished counts history ((todo, s):pending)
      IR.Seq a b -> walk used finished counts history ((a:b:todo, s):pending)
      IR.Leaf r -> do
        when (used >= limit) $
          unknown ("exploration budget exhausted after " ++ show used ++ " transfers")
        result <- advance r s
        case result of
          Nothing -> walk (used + 1) finished counts history pending
          Just (next, fresh, actual) ->
            let history' = record actual fresh history
            in walk (used + 1) finished counts history' ((todo, next):pending)
      IR.Choice guard left right -> do
        alternative <- complement s
        walk used finished counts history
          ((IR.Leaf guard:left:todo, s):(right:todo, alternative):pending)
      -- MOP places the complementary fall-through after Rec. Retain that
      -- continuation at EVERY test; its transfer will check feasibility.
      IR.Rec (IR.Leaf guard) body -> do
        alternative <- complement s
        walk used finished counts history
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
      (actual, fresh) <- transfFrontier r s
        { invs = Map.singleton (ipoint (source r)) current }
      let destination = ipoint (sink actual)
      result <- maybe (unknown "transfer omitted its destination") return
                      (Map.lookup destination fresh)
      -- store records the raw infeasibility flag before normalizing control.
      if infeasibleNode result then return Nothing else do
        let edge = (ipoint (source actual), destination)
            previous = Map.findWithDefault (TopL 0) edge (edges s)
        count <- case previous of
          TopL n | n >= 0 && n < maxBound -> return (TopL (n + 1))
          _ -> unknown "execution-count overflow or invalid counter"
        endCore <- activeCore (value result)
        case pipeline endCore of
          [] -> unknown "transfer produced no current pipeline state"
          states -> do
            -- Cons executes sequentially: retain all timing snapshots in the
            -- certificate, but only the final snapshot is the live state.
            let cpu' = value result
                liveCore = endCore { pipeline = [last states] }
                liveCPU = cpu' { multi = Map.insert (snd (active cpu')) liveCore (multi cpu') }
                liveNode = (reset result) { value = liveCPU }
                next = s { labelSt = sink actual, invs = Map.singleton destination liveNode,
                           edges = Map.insert edge count (edges s) }
            return (Just (next, fresh, actual))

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
