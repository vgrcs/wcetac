-- | The LP boundary for an explicit ledger of transfer charges.
--
-- A column counts one dynamic source/destination pair.  Every completed trace
-- from 'timingEntry' to -1 has net flow 1 at its entry, -1 at its exit, and 0
-- elsewhere.  Its nonnegative counts satisfy the recorded capacities, and
-- multiplying them by the maximum charge for each pair covers all its charges.
-- This construction does not infer occurrences from PCs or return hooks.
module Analyzer.TimingLP
  ( timingProgram, timingProgramWithWork, TimingProgramWork(..), calculationTimed
  ) where

import Control.Monad (unless)
import Data.List (foldl')
import qualified Data.Map as Map

import Analyzer.Certificate
import Analyzer.ILP (checkerProblem)
import qualified Analyzer.LPChecker as Checker
import Data.LinearProgram

-- | Build the continuous relaxation without invoking an optimizer.  Points
-- remain Integers; only the finite variable indices are used in column names.
-- All bounds are rows so that the exact checker sees the complete problem.
timingProgram :: EdgeCount -> TimingEvidence -> Either String (LP String Int)
timingProgram capacities evidence = fmap fst (timingProgramWithWork capacities evidence)

-- | Count edge visits and emitted nonzero flow coefficients in the incidence
-- construction. Map insertion still has logarithmic indexing cost; there is
-- no vertex-by-edge scan, even for disconnected or self-looping graphs.
data TimingProgramWork = TimingProgramWork
  { incidenceEdgeVisits :: !Integer
  , incidenceCoefficients :: !Integer
  , incidenceRows :: !Int
  } deriving (Eq, Show)

timingProgramWithWork :: EdgeCount -> TimingEvidence
                      -> Either String (LP String Int, TimingProgramWork)
timingProgramWithWork capacities evidence = do
  require (not (Map.null capacities)) "empty transfer graph"
  require (timingEntry evidence /= -1) "entry is the terminal point"
  require (Map.keys capacities == Map.keys (transferCosts evidence))
    "transfer-cost keys do not match edge-capacity keys"
  require (all ((>= 0) . fromEnum) (Map.elems capacities))
    "negative edge capacity"
  require (all (>= 0) (Map.elems (transferCosts evidence)))
    "negative transfer cost"
  let entries = zip [0 :: Int ..] (Map.toAscList capacities)
      name index = "d" ++ show index
      -- Every edge contributes at most two coefficients. Retain endpoints of
      -- self edges as empty rows: their flow contribution cancels, but their
      -- objective and capacity columns must remain present.
      addEdge (rows, visits, terms) (index,((from,to),_)) =
        let rows' = if from == to
              then Map.insertWith (++) from [] rows
              else Map.insertWith (++) from [(name index, 1)]
                     (Map.insertWith (++) to [(name index, -1)] rows)
            visits' = visits + 1
            terms' = terms + if from == to then 0 else 2
        in rows' `seq` visits' `seq` terms' `seq` (rows', visits', terms')
      (incidence, edgeVisits, terms) = foldl' addEdge
        (Map.fromList [(timingEntry evidence, []), (-1, [])], 0, 0) entries
      flow (point, coefficients) = Constr Nothing (Map.fromList coefficients)
        (Equ (if point == timingEntry evidence then 1
              else if point == -1 then -1 else 0))
      bounds (index,(_,capacity)) =
        [ Constr Nothing (Map.singleton (name index) (-1)) (UBound 0)
        , Constr Nothing (Map.singleton (name index) 1) (UBound (fromEnum capacity)) ]
      program = LP
        { direction = Max
        , objective = Map.fromList
            [(name index, cost) | (index,cost) <- zip [0 :: Int ..]
                                          (Map.elems (transferCosts evidence))]
        , constraints = map flow (Map.toAscList incidence) ++ concatMap bounds entries
        , varBounds = Map.empty
        , varTypes = Map.empty
        }
  return (program, TimingProgramWork edgeVisits terms (Map.size incidence))

-- | Supplier optimization and consumer checking use the very same integer
-- specification.  Consumer checking is exact and never invokes GLPK.
calculationTimed :: EdgeCount -> TimingEvidence -> ACC
                 -> Maybe (Double, Primal, Dual)
                 -> IO [(Bool, Double, Primal, Dual)]
calculationTimed capacities evidence side certificate = do
  program <- either unknown return (timingProgram capacities evidence)
  problem <- either (unknown . prefix) return (checkerProblem program)
  case side of
    Supplier -> do
      solved <- glpSolveVars simplexDefaults "default.lp" program
      case solved of
        (Success, Just (wcet, _, _, primal, dual)) -> do
          (bound, checkedPrimal, checkedDual) <- either
            (unknown . prefix . ("LP solver certificate rejected: " ++)) return
            (Checker.certifySolverResult problem (wcet, primal, dual))
          return [(True, bound, checkedPrimal, checkedDual)]
        (code, _) -> unknown (prefix
          ("GLPK did not return an optimal solution (termination: " ++ show code ++ ")"))
    Consumer -> case certificate of
      Nothing -> unknown (prefix "missing LP certificate")
      Just witness@(wcet, primal, dual) -> do
        let valid = either (const False) (const True) (Checker.checkCertificate problem witness)
        return [(valid, wcet, primal, dual)]

require :: Bool -> String -> Either String ()
require condition reason = unless condition (Left (prefix reason))

prefix :: String -> String
prefix = ("TIMING LP UNKNOWN: " ++)

unknown :: String -> IO a
unknown = ioError . userError
