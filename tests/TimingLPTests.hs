module TimingLPTests (runTimingLPTests) where

import Control.Exception (SomeException, bracket, displayException, try)
import Control.Monad (forM_, unless)
import Data.List (isInfixOf)
import qualified Data.Map as Map
import qualified Data.Set as Set
import System.Directory (createDirectory, getTemporaryDirectory, removeFile,
                         removePathForcibly, withCurrentDirectory)
import System.IO (hClose, openTempFile)

import Analyzer.Certificate
import Analyzer.ILP (checkerProblem)
import qualified Analyzer.LPChecker as Checker
import Analyzer.TimingLP
import Data.LinearProgram (LP(..), Constraint(..), Bounds(..))

runTimingLPTests :: IO ()
runTimingLPTests = inScratch $ do
  malformedInputs
  sparseIncidenceTests
  -- A dynamically resolved helper return enters the loop at 6.  Together
  -- with its two backedges, this supplies all three visits to the loop body.
  -- Replacing 18->6 by the static return label 18->-1 loses this flow.
  let returning = Map.fromList
        [((0,18),TopL 1), ((18,6),TopL 1), ((6,7),TopL 3)
        ,((7,8),TopL 3), ((8,6),TopL 2), ((8,-1),TopL 1)]
      returnCosts = TimingEvidence 0 (Map.fromList
        [((0,18),1), ((18,6),5), ((6,7),7)
        ,((7,8),2), ((8,6),3), ((8,-1),11)])
      trace = [0,18,6,7,8,6,7,8,6,7,8,-1]
  program <- build returning returnCosts
  traceCovered "resolved return supplies loop and exit flow" program returning trace
    [1,5,7,2,3,7,2,3,7,2,11] 50
  witness <- solve "resolved return optimum" returning returnCosts 50
  let (bound,primal,dual) = witness
  tampered <- calculationTimed returning returnCosts Consumer (Just (bound - 1,primal,dual))
  check "consumer accepted a false elapsed-time bound" (accepted tampered == Just False)
  altered <- calculationTimed returning
    returnCosts {transferCosts = Map.adjust (+1) (18,6) (transferCosts returnCosts)}
    Consumer (Just witness)
  check "consumer accepted a certificate for different transfer charges"
    (accepted altered == Just False)

  -- Two returns from one source keep their actual destinations.  No numerical
  -- PC interval or assumption that the main entry is address zero is needed.
  let huge = toInteger (maxBound :: Int) + 100
      shared = Map.fromList
        [((huge,18),TopL 1), ((18,6),TopL 1), ((6,18),TopL 1)
        ,((18,4000),TopL 1), ((4000,-1),TopL 1)]
      sharedCosts = TimingEvidence huge (Map.map (const 4) shared)
  sharedProgram <- build shared sharedCosts
  traceCovered "shared return source and gapped points" sharedProgram shared
    [huge,18,6,18,4000,-1] [4,4,4,4,4] 20
  _ <- solve "shared return source optimum" shared sharedCosts 20

  -- Self-edges contribute a charge and a capacity, but no net flow.  Distinct
  -- visits can have different charges; their common coefficient is a maximum.
  let looping = Map.fromList [((5,5),TopL 2), ((5,-1),TopL 1), ((99,99),BottomL)]
      loopingCosts = TimingEvidence 5 (Map.fromList [((5,5),11), ((5,-1),6), ((99,99),0)])
  loopingProgram <- build looping loopingCosts
  traceCovered "self-edge cancellation and maximum charge" loopingProgram looping
    [5,5,5,-1] [11,7,6] 28
  check "self-edge survived in a flow equality"
    (all (\(Constr _ row bounds) -> case bounds of
      Equ _ -> Map.notMember "d1" row && Map.notMember "d2" row
      _ -> True) (constraints loopingProgram))
  _ <- solve "self-edge optimum" looping loopingCosts 28

  -- More than ten columns exercises the lexical ordering shared by the native
  -- solver and exact checker (d0,d1,d10,d11,d2,...).
  let chainPairs = zip [100..111] ([101..111] ++ [-1])
      chain = Map.fromList [(pair,TopL 1) | pair <- chainPairs]
      chainCosts = TimingEvidence 100 (Map.fromList (zip chainPairs [1..12]))
  _ <- solve "two-digit column ordering" chain chainCosts 78

  -- A structurally valid but infeasible flow has no optimum.  Consumer mode
  -- still performs only a certificate check and returns False, not a solver
  -- failure.  The pure constructor does not impose extra reachability rules.
  let unfinished = Map.singleton (0,1) (TopL 1)
      unfinishedCosts = TimingEvidence 0 (Map.singleton (0,1) 9)
  result <- calculationTimed unfinished unfinishedCosts Consumer
              (Just (0,Map.empty,Map.empty))
  check "consumer attempted to optimize an infeasible flow" (accepted result == Just False)
  missing <- try (calculationTimed returning returnCosts Consumer Nothing)
               :: IO (Either SomeException [(Bool,Double,Primal,Dual)])
  case missing of
    Left problem -> check "missing certificate diagnostic"
      ("TIMING LP UNKNOWN: missing LP certificate" `isInfixOf` displayException problem)
    Right _ -> fail "consumer accepted a missing certificate"
  putStrLn "Transfer timing LP tests passed."

sparseIncidenceTests :: IO ()
sparseIncidenceTests = do
  -- The mathematical incidence definition is an independent oracle for small
  -- graphs. Include disconnected endpoints, both directions and self edges.
  let pairs = [(from,to) | from <- [0,1,2], to <- [-1,0,1,2]]
      fixtures = [pairs, reverse pairs] ++ map (:[]) pairs ++
                 [[(0,1),(1,0),(2,2)], [(0,0),(1,1),(2,2)]]
  forM_ fixtures $ \fixture -> do
    let capacities = Map.fromList [(pair,TopL 2) | pair <- fixture]
        evidence = TimingEvidence 0 (Map.map (const 7) capacities)
        edges = Map.keys capacities
        points = Set.toAscList (Set.fromList (0 : (-1) : concatMap (\(a,b) -> [a,b]) edges))
        expected =
          [(Map.fromList
              [("d" ++ show index, coefficient)
              | (index,(from,to)) <- zip [0 :: Int ..] edges
              , let coefficient = fromEnum (point == from) - fromEnum (point == to)
              , coefficient /= 0]
           ,Equ (if point == 0 then 1 else if point == -1 then -1 else 0))
          | point <- points]
    (program,work) <- either fail return (timingProgramWithWork capacities evidence)
    let actual = [(row,bound) | Constr _ row bound <- take (length points) (constraints program)]
    check "edgewise incidence differs from the flow equation" (actual == expected)
    check "incidence visited an edge more than once"
      (incidenceEdgeVisits work == toInteger (length edges))
    check "self-edge incidence failed to cancel"
      (incidenceCoefficients work == 2 * toInteger (length (filter (uncurry (/=)) edges)))
    check "incidence discarded an isolated point" (incidenceRows work == length points)

  -- Long sparse chains used to incur a vertex-by-edge scan even though each
  -- flow row has at most two coefficients. Record actual edge accumulation
  -- visits instead of relying on a wall-clock threshold.
  forM_ [64,256,1024] $ \size -> do
    let pairs = zip [0..size - 1] ([1..size - 1] ++ [-1])
        capacities = Map.fromList [(pair,TopL 1) | pair <- pairs]
        evidence = TimingEvidence 0 (Map.map (const 1) capacities)
    (program,work) <- either fail return (timingProgramWithWork capacities evidence)
    check "sparse chain construction work grew beyond its incidence"
      (work == TimingProgramWork size (2 * size) (fromInteger size + 1))
    check "sparse chain lost flow rows or capacity constraints"
      (length (constraints program) == fromInteger (3 * size + 1))

malformedInputs :: IO ()
malformedInputs = do
  let capacity = Map.singleton (0,-1) (TopL 1)
      evidence = TimingEvidence 0 (Map.singleton (0,-1) 11)
      rejects name reason caps costs = case timingProgram caps costs of
        Left problem -> check (name ++ ": unexpected diagnostic " ++ problem)
          (("TIMING LP UNKNOWN: " ++ reason) `isInfixOf` problem)
        Right _ -> fail (name ++ ": accepted")
  rejects "empty graph" "empty transfer graph" Map.empty (TimingEvidence 0 Map.empty)
  rejects "terminal entry" "entry is the terminal point" capacity evidence {timingEntry = -1}
  rejects "missing charge" "transfer-cost keys" capacity evidence {transferCosts = Map.empty}
  rejects "extra charge" "transfer-cost keys" capacity
    evidence {transferCosts = Map.insert (9,-1) 0 (transferCosts evidence)}
  rejects "wrong charge pair" "transfer-cost keys" capacity
    evidence {transferCosts = Map.singleton (0,1) 11}
  rejects "negative capacity" "negative edge capacity"
    (Map.singleton (0,-1) (TopL (-1))) evidence
  rejects "negative charge" "negative transfer cost" capacity
    evidence {transferCosts = Map.singleton (0,-1) (-1)}
  boundary <- build capacity evidence {transferCosts = Map.singleton (0,-1) maxBound}
  check "largest representable charge was changed"
    (objective boundary == Map.singleton "d0" maxBound)

build :: EdgeCount -> TimingEvidence -> IO (LP String Int)
build capacities evidence = either fail return (timingProgram capacities evidence)

solve :: String -> EdgeCount -> TimingEvidence -> Double -> IO (Double,Primal,Dual)
solve name capacities evidence expected = do
  supplied <- calculationTimed capacities evidence Supplier Nothing
  witness <- case supplied of
    [(True,bound,primal,dual)] -> do
      check (name ++ ": incorrect optimum") (bound == expected)
      return (bound,primal,dual)
    _ -> fail (name ++ ": supplier did not produce one valid certificate")
  program <- build capacities evidence
  problem <- either fail return (checkerProblem program)
  either (fail . ((name ++ ": exact witness check: ") ++)) return
    (Checker.checkCertificate problem witness)
  consumed <- calculationTimed capacities evidence Consumer (Just witness)
  check (name ++ ": consumer refused the exact certificate") (accepted consumed == Just True)
  return witness

-- Evaluate the generated rows on an independently counted path.  The expected
-- charge is deliberately supplied by each regression, not computed by the LP.
traceCovered :: String -> LP String Int -> EdgeCount -> [Point] -> [Int] -> Integer -> IO ()
traceCovered name program capacities trace charges expected = do
  let pairs = zip trace (drop 1 trace)
      counts = Map.fromListWith (+) [(pair,1 :: Integer) | pair <- pairs]
      values = Map.fromList
        [("d" ++ show index, Map.findWithDefault 0 pair counts)
        | (index,pair) <- zip [0 :: Int ..] (Map.keys capacities)]
      activity row = sum [toInteger coefficient * Map.findWithDefault 0 column values
                         | (column,coefficient) <- Map.toList row]
  check (name ++ ": inconsistent charge fixture") (length pairs == length charges)
  check (name ++ ": missing trace edge") (all (`Map.member` capacities) pairs)
  forM_ (constraints program) $ \(Constr _ row bounds) ->
    check (name ++ ": trace violates a generated row") $ case bounds of
      Equ rhs -> activity row == toInteger rhs
      UBound rhs -> activity row <= toInteger rhs
      _ -> False
  let charged = activity (objective program)
  check (name ++ ": lost or duplicated a transfer charge") (charged == expected)
  check (name ++ ": elapsed charges exceed the LP objective")
    (sum (map toInteger charges) <= charged)

accepted :: [(Bool,Double,Primal,Dual)] -> Maybe Bool
accepted [(valid,_,_,_)] = Just valid
accepted _ = Nothing

check :: String -> Bool -> IO ()
check name condition = unless condition (fail name)

inScratch :: IO a -> IO a
inScratch action = bracket create removePathForcibly (\path -> withCurrentDirectory path action)
  where create = do
          temporary <- getTemporaryDirectory
          (path,handle) <- openTempFile temporary "wcetac-timing-lp-test"
          hClose handle
          removeFile path
          createDirectory path
          return path
