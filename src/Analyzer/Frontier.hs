{-# LANGUAGE BangPatterns #-}
-- | Bounded exploration of the structured abstract execution semantics.
-- A resource limit produces Unknown, never a finite execution-count claim.
module Analyzer.Frontier ( explore, exploreAlternatives, exploreWithTiming,
                           exploreAlternativesWithTiming, defaultFlowBudget ) where

import Control.Monad (forM, unless, when)
import Data.Binary (Binary, put)
import Data.Binary.Put (Put, putWord8, runPut)
import Data.Maybe (catMaybes)
import qualified Data.List as List
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set

import Analyzer.Certificate
import Analyzer.Interpreter (transfFrontierAlternatives, FrontierTransfer (..))
import qualified Analyzer.IR as IR
import Analyzer.Label
import Analyzer.Lattice
import Analyzer.PipelineModel (FiveStagePipeline)
import Analyzer.ProgramFlow (Forkable (compl))
import Analyzer.Semantics
import Analyzer.Serializer (sameEvidence)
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
-- The budget counts distinct attempted relation obligations, including
-- infeasible ones. Exact duplicate futures use collecting-union idempotence.
explore
  :: (Show a, Cost a, Ord a, Binary a, FiveStagePipeline a)
  => Int -> IR.CFG (St (CPU a)) -> St (CPU a) -> IO (St (CPU a))
explore limit graph initialState = exploreAlternatives limit graph [initialState]

exploreWithTiming
  :: (Show a, Cost a, Ord a, Binary a, FiveStagePipeline a)
  => Int -> IR.CFG (St (CPU a)) -> St (CPU a) -> IO (St (CPU a), TimingEvidence)
exploreWithTiming limit graph initialState = exploreAlternativesWithTiming limit graph [initialState]

-- | Explore a collecting set of complete entry alternatives. Resource state,
-- call stack and the subsequently accumulated count vector stay separate.
-- The common graph starts at the same label/core for every input. The result
-- is evidence and maximum counts, not a CPU that may be resumed as a join.
exploreAlternatives
  :: (Show a, Cost a, Ord a, Binary a, FiveStagePipeline a)
  => Int -> IR.CFG (St (CPU a)) -> [St (CPU a)] -> IO (St (CPU a))
exploreAlternatives limit graph initialStates =
  fst <$> exploreAlternativesWithTiming limit graph initialStates

-- | The ledger is write-only like invariant history. Its cost maxima cannot
-- influence simulation, branch feasibility, or termination of any work item.
exploreAlternativesWithTiming
  :: (Show a, Cost a, Ord a, Binary a, FiveStagePipeline a)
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
  (finished, counts, costs, observed) <- walk Set.empty 0 0 Map.empty Map.empty history [([graph], s) | s <- entries]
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
    -- Exact union removes duplicate future obligations, not alternatives with
    -- different timing, resources or trace counts. Incoming evidence is already
    -- recorded before an obligation enters this queue. The count vector is part
    -- of the key, so revisiting a loop cannot establish termination by itself.
    walk _ !_ !finished counts costs history [] = return (finished, counts, costs, history)
    walk seen !used !finished counts costs history ((todo, s):pending)
      | needsTransferKey todo = do
          node <- currentNode s
          let key = runPut $ do
                put (labelSt s)
                put node
                put (edges s)
                put (activeSt s)
                put (length todo)
                mapM_ putContinuation todo
          if Set.member key seen
            then walk seen used finished counts costs history pending
            else walkFresh (Set.insert key seen) used finished counts costs history todo s pending
      | otherwise = walkFresh seen used finished counts costs history todo s pending

    -- Structural expansion is free and finite before the next transfer. Keep
    -- one full serialized key there, instead of retaining redundant copies of
    -- the same CPU for each Seq/Choice/Rec syntax node on the way to it.
    needsTransferKey [] = True
    needsTransferKey (IR.Leaf _:_) = True
    needsTransferKey _ = False

    walkFresh seen !used !finished counts costs history [] s pending = do
      node <- currentNode s
      unless (exit (labelSt s) && ipoint (labelSt s) == -1 && null (contexts node)) $
        unknown ("unfinished continuation at " ++ show (labelSt s))
      walk seen used (finished + 1) (Map.unionWith max counts (edges s)) costs history pending
    walkFresh seen !used !finished counts costs history (cfg:todo) s pending = case cfg of
      IR.EmptyGraph -> walk seen used finished counts costs history ((todo, s):pending)
      IR.Seq a b -> walk seen used finished counts costs history ((a:b:todo, s):pending)
      IR.Leaf r -> do
        when (used >= limit) $
          unknown ("exploration budget exhausted after " ++ show used ++ " transfers")
        results <- catMaybes <$> advance r s
        let history' = List.foldl' (\h (_,fresh,actual,_) -> record actual fresh h) history results
            costs' = List.foldl' (\c (_,_,actual,charge) ->
              Map.insertWith max (ipoint (source actual),ipoint (sink actual)) charge c) costs results
            continuations = [(todo,next) | (next,_,_,_) <- results]
        walk seen (used + 1) finished counts costs' history' (continuations ++ pending)
      IR.Choice guard left right -> do
        alternative <- complement s
        walk seen used finished counts costs history
          ((IR.Leaf guard:left:todo, s):(right:todo, alternative):pending)
      -- MOP places the complementary fall-through after Rec. Retain that
      -- continuation at EVERY test; its transfer will check feasibility.
      IR.Rec (IR.Leaf guard) body -> do
        alternative <- complement s
        walk seen used finished counts costs history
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
      node <- currentNode s
      let current = reset node
          cpu = value current
      core <- activeCore cpu
      unless (length (pipeline core) == 1) $
        unknown "a live continuation must have exactly one current pipeline state"
      transfers <- transfFrontierAlternatives r s
        { invs = Map.singleton (ipoint (source r)) current }
      forM transfers $ \transfer -> do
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
    mergeNode new old
      | sameEvidence new old = old
      | otherwise = old
          { value = join (value old) (value new),
            contexts = List.nub (contexts old ++ contexts new),
            redirect = mergeRedirects (redirect old) (redirect new),
            infeasibleNode = False }

sequential :: Expr -> Bool
sequential (Exec _) = True
sequential (Cons _ rest) = sequential rest
sequential _ = False

-- Structural syntax identity is deliberately stronger than Rel/CFG equality,
-- which identifies relations by labels. Different remaining instructions or
-- control structures must never share a future exploration obligation. St
-- annotations stored inside relations are not read by frontier execution;
-- only the source/sink labels and expression determine its transfer.
putContinuation :: IR.CFG (St a) -> Put
putContinuation graph = case graph of
  IR.Seq a b -> binary 0 a b
  IR.Rec a b -> binary 1 a b
  IR.Iter a b -> binary 2 a b
  IR.Leaf r -> putWord8 3 >> relation r
  IR.Leaf2 r -> putWord8 4 >> relation r
  IR.End r -> putWord8 5 >> relation r
  IR.LeafInLv r a -> putWord8 6 >> relation r >> putContinuation a
  IR.Choice r a b -> putWord8 7 >> relation r >> putContinuation a >> putContinuation b
  IR.Conc r a b -> putWord8 8 >> relation r >> putContinuation a >> putContinuation b
  IR.InLv a b c -> putWord8 9 >> putContinuation a >> putContinuation b >> putContinuation c
  IR.EmptyGraph -> putWord8 10
  where
    binary tag a b = putWord8 tag >> putContinuation a >> putContinuation b
    relation r = put (source r) >> put (sink r) >> expression (expr r)
    expression e = case e of
      Exec instruction -> putWord8 0 >> put instruction
      Threaded instruction -> putWord8 1 >> put instruction
      Interleaved instruction -> putWord8 2 >> put instruction
      Cons instruction rest -> putWord8 3 >> put instruction >> expression rest

mergeRedirects :: Redirects -> Redirects -> Redirects
mergeRedirects Nothing b = b
mergeRedirects a Nothing = a
mergeRedirects (Just a) (Just b) = Just (List.nub (a ++ b))
