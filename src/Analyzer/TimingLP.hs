-- | The LP boundary for an explicit ledger of transfer charges.
--
-- A column counts one dynamic source/destination pair.  Every completed trace
-- from 'timingEntry' to -1 has net flow 1 at its entry, -1 at its exit, and 0
-- elsewhere.  Its nonnegative counts satisfy the recorded capacities, and
-- multiplying them by the maximum charge for each pair covers all its charges.
-- This construction does not infer occurrences from PCs or return hooks.
module Analyzer.TimingLP (timingProgram, calculationTimed) where

import Control.Monad (unless)
import qualified Data.Map as Map
import qualified Data.Set as Set

import Analyzer.Certificate
import Analyzer.ILP (checkerProblem)
import qualified Analyzer.LPChecker as Checker
import Data.LinearProgram

-- | Build the continuous relaxation without invoking an optimizer.  Points
-- remain Integers; only the finite variable indices are used in column names.
-- All bounds are rows so that the exact checker sees the complete problem.
timingProgram :: EdgeCount -> TimingEvidence -> Either String (LP String Int)
timingProgram capacities evidence = do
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
      points = Set.toAscList $ Set.fromList
        (timingEntry evidence : (-1) : concatMap (\((a,b),_) -> [a,b])
                                                (Map.toAscList capacities))
      balance point (from,to) = fromEnum (from == point) - fromEnum (to == point)
      flow point = Constr Nothing
        (Map.fromList [(name index, coefficient)
                     | (index,(pair,_)) <- entries
                     , let coefficient = balance point pair
                     , coefficient /= 0])
        (Equ (if point == timingEntry evidence then 1
              else if point == -1 then -1 else 0))
      bounds (index,(_,capacity)) =
        [ Constr Nothing (Map.singleton (name index) (-1)) (UBound 0)
        , Constr Nothing (Map.singleton (name index) 1) (UBound (fromEnum capacity)) ]
  return LP
    { direction = Max
    , objective = Map.fromList
        [(name index, transferCosts evidence Map.! pair) | (index,(pair,_)) <- entries]
    , constraints = map flow points ++ concatMap bounds entries
    , varBounds = Map.empty
    , varTypes = Map.empty
    }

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
