module LPCheckerTests (runLPCheckerTests) where

import Analyzer.LPChecker
import Analyzer.ILP (checkerProblem)
import Control.Monad (forM_, unless)
import qualified Data.Map as Map
import qualified Data.LinearProgram.Spec as LP
import qualified Data.LinearProgram.Types as LP
import qualified Data.LinearProgram.GLPK.Solver as Solver
import qualified Data.LinearProgram.GLPK.Internal as Native
import qualified Data.LinearProgram.GLPK.Types as Native

runLPCheckerTests :: IO ()
runLPCheckerTests = do
  manuscriptCounterexampleTests
  sparseProductTests
  denseReferenceTests
  accepts "optimal diamond certificate" diamond optimal
  rejects "integer false optimum with negative capacity multiplier" diamond
    (1, branchFlows 0, vector [2,0,0,-2,2,-2,0,-1,0,0,0,-1,0,0])
  rejects "fractional false optimum formerly accepted after rounding" diamond
    (1.75, branchFlows 0.75, vector [1,0,0,-1,1,-2,0,-1,0,0,0.75,0,0,0])
  rejects "feasible but suboptimal primal" diamond (1.75, branchFlows 0.75, optimalDual)
  rejects "false WCET" diamond (1, branchFlows 1, optimalDual)

  -- The generated columns are free.  A^T y >= c is insufficient in that
  -- domain: the following invalid witness previously accepted -2 instead of -1.
  let negativeBound = oneVariable 1 (AtMost (-1)) 1
  accepts "negative primal allowed for a free column" negativeBound
    (-1, vector [-1], vector [1])
  rejects "free-column dual equality required" negativeBound
    (-2, vector [-2], vector [2])
  accepts "equality multiplier may be negative" (oneVariable 1 (EqualTo 1) (-1))
    (-1, vector [1], vector [-1])
  accepts "exact fractional optimum needs no integrality assertion"
    (oneVariable 2 (EqualTo 1) 1) (0.5, vector [0.5], vector [0.5])

  let (wcet, primal, dual) = optimal
  rejects "missing primal key" diamond (wcet, Map.delete 1 primal, dual)
  rejects "extra primal key" diamond (wcet, Map.insert 11 0 primal, dual)
  rejects "misindexed primal with correct size" diamond
    (wcet, Map.insert 0 1 (Map.delete 1 primal), dual)
  rejects "missing dual key" diamond (wcet, primal, Map.delete 1 dual)
  rejects "extra dual key" diamond (wcet, primal, Map.insert 15 0 dual)
  rejects "misindexed dual with correct size" diamond
    (wcet, primal, Map.insert 0 1 (Map.delete 1 dual))

  forM_ [0/0, 1/0, -1/0] $ \bad -> do
    rejects "nonfinite WCET" diamond (bad, primal, dual)
    rejects "nonfinite primal" diamond (wcet, Map.insert 1 bad primal, dual)
    rejects "nonfinite dual" diamond (wcet, primal, Map.insert 1 bad dual)
    case certifySolverResult diamond (bad, primal, dual) of
      Left _ -> return ()
      Right _ -> fail "supplier accepted a nonfinite objective"

  rejects "changed timing cost" diamond
    { objectiveCoefficients = Map.adjust (+1) 9 (objectiveCoefficients diamond) } optimal
  rejects "changed edge capacity" diamond
    { problemRows = Map.adjust (\r -> r { rowBound = AtMost 0 }) 11 (problemRows diamond) } optimal
  rejects "changed flow equality" diamond
    { problemRows = Map.adjust (\r -> r { rowBound = EqualTo 1 }) 4 (problemRows diamond) } optimal
  rejects "invalid dimensions" diamond { columnCount = 0 } optimal
  rejects "missing model row" diamond { rowCount = 15 } optimal
  rejects "missing objective coefficient" diamond
    { objectiveCoefficients = Map.delete 1 (objectiveCoefficients diamond) } optimal
  rejects "unknown matrix column" diamond
    { problemRows = Map.adjust (\r -> r { rowCoefficients = Map.singleton 11 1 })
                               1 (problemRows diamond) } optimal
  forM_ [-1,0,maxBound] $ \column ->
    rejects "matrix index rejected before array indexing" diamond
      { problemRows = Map.adjust (\r -> r { rowCoefficients = Map.singleton column 1 })
                                 1 (problemRows diamond) } optimal

  let residualWitness = (wcet + 1e-9, Map.map (+1e-9) primal, Map.map (+1e-9) dual)
  rejects "consumer does not round near-integral witnesses" diamond residualWitness
  case certifySolverResult diamond residualWitness of
    Left reason -> fail ("supplier reconstruction failed: " ++ reason)
    Right reconstructed -> do
      unless (reconstructed == optimal) (fail "supplier reconstructed an unexpected witness")
      accepts "supplier reconstruction is exactly verified" diamond reconstructed
  case certifySolverResult diamond
         (1, branchFlows 0, vector [2,0,0,-2,2,-2,0,-1,0,0,0,-1,0,0]) of
    Left _ -> return ()
    Right _ -> fail "supplier published an invalid integral witness"
  nativeSolverTests
  putStrLn "LP certificate checks passed (valid, tampered, malformed, and nonfinite witnesses)."

-- Both a wide row and many rows sharing one column must be processed in sparse
-- work, including zero-objective columns with no incident matrix coefficient.
sparseProductTests :: IO ()
sparseProductTests = forM_ [128,512,2048] $ \size -> do
  let dense = Map.fromDistinctAscList (zip [1..size] (repeat 1))
      wide = Problem 1 size
        (vector [Row dense (AtMost (toInteger size))]) dense
      shared = Problem size size
        (vector (replicate size (Row (Map.singleton 1 1) (AtMost 1))))
        (vector (toInteger size : replicate (size - 1) 0))
      diagonal = Problem (size + 1) size
        (vector ([Row (Map.singleton column 1) (AtMost 1) | column <- [1..size]] ++
                 [Row Map.empty (EqualTo 0)])) dense
      test name model witness expected =
        case checkCertificateWithWork model witness of
          Left reason -> fail (name ++ ": " ++ reason)
          Right work -> unless (work == expected)
            (fail (name ++ ": unexpected sparse traversal work " ++ show work))
      bound = fromIntegral size
      values = Map.map fromInteger dense
  test "wide sparse row" wide (bound, values, vector [1])
    (CertificateWork 1 size (toInteger size))
  test "shared sparse column" shared (bound, values, values)
    (CertificateWork size size (toInteger size))
  test "diagonal with empty row" diagonal (bound, values, vector (replicate size 1 ++ [3]))
    (CertificateWork (size + 1) size (toInteger size))

-- Compare the array products with an independent, deliberately dense formula
-- on small signed matrices. This covers absent coefficients, cancellations,
-- unrestricted equality multipliers and invalid dual signs.
denseReferenceTests :: IO ()
denseReferenceTests = do
  let matrices = sequence (replicate 4 [-1,0,1])
      bounds = [[EqualTo 0, AtMost 1], [AtMost 0, EqualTo (-1)]]
      costs = [(-1,1),(0,0),(1,2)]
      values = [[-1,0],[0,0],[0.5,1],[1,1]]
  forM_ matrices $ \[a,b,c,d] ->
    forM_ bounds $ \limits ->
      forM_ costs $ \(firstCost,secondCost) ->
        forM_ values $ \primal ->
          forM_ values $ \dual -> do
            let matrix = [[a,b],[c,d]]
                objective = [firstCost,secondCost]
                sparse = Map.filter (/= 0) . vector
                model = Problem 2 2
                  (vector (zipWith Row (map sparse matrix) limits)) (vector objective)
                claimed = sum (zipWith (\cost value -> fromInteger cost * value) objective primal)
                witness = (claimed, vector primal, vector dual)
                x = map toRational primal
                y = map toRational dual
                dot as bs = sum (zipWith (\coefficient value -> fromInteger coefficient * value) as bs)
                rhs (EqualTo value) = value
                rhs (AtMost value) = value
                feasible (row,limit,multiplier) = case limit of
                  EqualTo value -> dot row x == fromInteger value
                  AtMost value -> dot row x <= fromInteger value && multiplier >= 0
                reference = all feasible (zip3 matrix limits y) &&
                  dot [a,c] y == fromInteger firstCost &&
                  dot [b,d] y == fromInteger secondCost &&
                  dot objective x == dot (map rhs limits) y &&
                  toRational claimed == dot objective x
                actual = case checkCertificate model witness of
                  Right () -> True
                  Left _ -> False
            unless (actual == reference)
              (fail ("sparse/dense certificate disagreement: " ++ show (model,witness)))

-- The manuscript's three numerical checks omit the sign of capacity duals.
-- This unit flow split has optimum 2, but the integral candidate (0,1) and
-- multipliers (2,0,-1) satisfy the displayed equations with claimed value 1.
-- See docs/LP_CERTIFICATE_ARGUMENT.md for the calculation and its scope.
manuscriptCounterexampleTests :: IO ()
manuscriptCounterexampleTests = do
  let splitFlow = Problem 3 2
        (vector [ Row (vector [1,1]) (EqualTo 1)
                , Row (vector [1,0]) (AtMost 1)
                , Row (vector [0,1]) (AtMost 1) ])
        (vector [2,1])
      signError = "upper-bound dual multiplier is negative"
      rejectsSign name problem witness = case checkCertificate problem witness of
        Left reason -> unless (reason == signError)
          (fail (name ++ ": rejected for the wrong reason: " ++ reason))
        Right () -> fail (name ++ ": accepted the manuscript counterexample")
  rejectsSign "unit-flow manuscript counterexample" splitFlow
    (1, vector [0,1], vector [2,0,-1])
  accepts "unit-flow valid optimum" splitFlow
    (2, vector [1,0], vector [1,1,0])

  -- Preserve the equality as paired inequalities to match the manuscript's
  -- Ax <= b notation. The same missing-sign defect remains in that encoding.
  let inequalityForm = splitFlow
        { rowCount = 4
        , problemRows = vector
            [ Row (vector [1,1]) (AtMost 1)
            , Row (vector [-1,-1]) (AtMost (-1))
            , Row (vector [1,0]) (AtMost 1)
            , Row (vector [0,1]) (AtMost 1) ] }
  rejectsSign "paired-inequality manuscript counterexample" inequalityForm
    (1, vector [0,1], vector [2,0,0,-1])
  accepts "paired-inequality valid optimum" inequalityForm
    (2, vector [1,0], vector [1,0,1,0])

  -- TU and integral capacities give integral vertices, not integral values at
  -- every optimum: with equal branch costs, the midpoint is optimal as well.
  accepts "fractional optimum of an integral flow polytope"
    splitFlow { objectiveCoefficients = vector [1,1] }
    (1, vector [0.5,0.5], vector [1,0,0])

nativeSolverTests :: IO ()
nativeSolverTests = do
  let objective = Map.singleton "x" 1
      row bound = LP.Constr Nothing objective bound
      program bounds = LP.LP LP.Max objective (map row bounds) Map.empty Map.empty
        :: LP.LP String Int
      options = Solver.simplexDefaults { Solver.msgLev = Solver.MsgOff, Solver.presolve = False }
      feasible = program [LP.UBound 1]
      infeasible = program [LP.Equ 0, LP.Equ 1]

  result <- Solver.glpSolveVars options "unused.lp" feasible
  case result of
    (Solver.Success, Just (wcet, _, _, primal, dual)) ->
      accepts "native GLPK optimum passes exact checking"
        (oneVariable 1 (AtMost 1) 1) (wcet, primal, dual)
    _ -> fail "native GLPK did not return the known optimum"

  -- With presolving off, simplex can terminate normally while the solution
  -- remains infeasible.  ReturnCode alone therefore cannot certify optimality.
  (termination, status) <- Native.runGLPK $ do
    _ <- Native.writeProblem infeasible
    code <- Native.solveSimplex Solver.MsgOff 10 False
    solutionStatus <- Native.getStatus
    return (code, solutionStatus)
  unless (termination == Solver.Success && status == Native.SolutionNoFeasible)
    (fail ("unexpected native infeasible status: " ++ show (termination, status)))
  rejected <- Solver.glpSolveVars options "unused.lp" infeasible
  case rejected of
    (_, Nothing) -> return ()
    _ -> fail "native solver exposed an infeasible solution as an optimum"

  -- Extraction succeeds even for the infeasible problem: it must neither
  -- optimize it nor require a solution.  The original implementation did both.
  extracted <- Solver.glpSolveMatrix options infeasible
  case extracted of
    (Solver.Success, Just (2, 1, matrix, bounds, costs, variables)) -> do
      unless (matrix == [(1, [(1, 1)]), (2, [(1, 1)])] &&
              bounds == [(1, LP.Equ 0), (2, LP.Equ 1)] &&
              costs == [(1, 1)] && variables == Map.singleton "x" 1)
        (fail "matrix extraction changed the LP specification")
    _ -> fail "matrix extraction required an optimal solution"

  -- Ten columns deliberately produce lexical order x1,x10,x2,... in GLPK.
  -- Check the actual adapter against a native solver witness, independently of
  -- the hand-numbered fixtures used by the adversarial predicate tests above.
  let name index = "x" ++ show index
      named = Map.mapKeys name
      bound (EqualTo value) = LP.Equ (fromInteger value)
      bound (AtMost value) = LP.UBound (fromInteger value)
      network = LP.LP LP.Max
        (Map.map fromInteger (named (objectiveCoefficients diamond)))
        [LP.Constr Nothing (Map.map fromInteger (named (rowCoefficients r))) (bound (rowBound r))
        | r <- Map.elems (problemRows diamond)] Map.empty Map.empty :: LP.LP String Int
  model <- either fail return (checkerProblem network)
  solved <- Solver.glpSolveVars options "unused.lp" network
  case solved of
    (Solver.Success, Just (wcet, _, _, primal, dual)) -> do
      unless (wcet == 2) (fail "native network optimizer returned the wrong objective")
      accepts "LP adapter preserves native row/column numbering" model (wcet, primal, dual)
    _ -> fail "native network optimizer did not find the known optimum"
  case checkerProblem network { LP.varBounds = Map.singleton "x1" (LP.LBound 0) } of
    Left _ -> return ()
    Right _ -> fail "adapter silently changed the free-column model"

accepts :: String -> Problem -> (Double, Map.Map Int Double, Map.Map Int Double) -> IO ()
accepts name problem witness = case checkCertificate problem witness of
  Right () -> return ()
  Left reason -> fail (name ++ ": " ++ reason)

rejects :: String -> Problem -> (Double, Map.Map Int Double, Map.Map Int Double) -> IO ()
rejects name problem witness = case checkCertificate problem witness of
  Left _ -> return ()
  Right () -> fail (name ++ ": invalid certificate accepted")

vector :: [a] -> Map.Map Int a
vector = Map.fromList . zip [1..]

oneVariable :: Integer -> RowBound -> Integer -> Problem
oneVariable coefficient bound objective = Problem 1 1
  (vector [Row (vector [coefficient]) bound]) (vector [objective])

-- A diamond CFG in the exact row forms emitted by Analyzer.ILP.lp:
-- d0:0->1; d1:1->2; d2:1->3; d3:2->exit; d4:3->exit.
-- Columns: d0,d1,d2,d3,d4,x_exit,x0,x1,x2,x3.
-- Every arc capacity is 1; left/right branch costs are 2/1, so the optimum is 2.
diamond :: Problem
diamond = Problem 14 10 (vector (zipWith Row matrix bounds))
  (vector [0,0,0,0,0,0,0,0,2,1])
  where
    matrix = map Map.fromList
      [ [(1,1)]
      , [(4,1),(5,1),(6,-1)]
      , [(1,1),(7,-1)]
      , [(1,1),(8,-1)]
      , [(2,1),(3,1),(8,-1)]
      , [(2,1),(9,-1)]
      , [(4,1),(9,-1)]
      , [(3,1),(10,-1)]
      , [(5,1),(10,-1)]
      , [(1,1)], [(2,1)], [(3,1)], [(4,1)], [(5,1)] ]
    bounds = [EqualTo 1] ++ replicate 8 (EqualTo 0) ++ replicate 5 (AtMost 1)

branchFlows :: Double -> Map.Map Int Double
branchFlows left = vector [1,left,1-left,left,1-left,1,1,1,left,1-left]

optimalDual :: Map.Map Int Double
optimalDual = vector [1,0,0,-1,1,-2,0,-1,0,0,1,0,0,0]

optimal :: (Double, Map.Map Int Double, Map.Map Int Double)
optimal = (2, branchFlows 1, optimalDual)
