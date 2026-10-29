module FlowCertificateTests (runFlowCertificateTests) where

import Control.Exception (bracket)
import Control.Monad (forM_, unless)
import Data.Array (Array, (!), (//), assocs, elems, listArray)
import Data.Binary (decode, encode)
import Data.List (isInfixOf, sortOn)
import qualified Data.Map as Map
import System.Directory (createDirectory, getTemporaryDirectory, removeFile,
                         removePathForcibly, withCurrentDirectory)
import System.IO (hClose, openTempFile)

import Analyzer.Certificate (ACC(..), Loop(..), TimingEvidence(..))
import Analyzer.FlowCertificate
import Analyzer.ILP (checkerProblem)
import Analyzer.LPChecker (CertificateWork(..), checkCertificate)
import Analyzer.TimingLP (calculationTimed, timingProgram)

type Witness = (Double, Map.Map Int Double, Map.Map Int Double)

vector :: [a] -> Array Int a
vector values = listArray (0,length values - 1) values

witnessVector :: [a] -> Map.Map Int a
witnessVector = Map.fromDistinctAscList . zip [1..]

check :: String -> Bool -> IO ()
check name condition = unless condition (fail ("flow certificate: " ++ name))

runFlowCertificateTests :: IO ()
runFlowCertificateTests = inScratch $ do
  forM_ [1,2,12,128,512] $ \size -> do
    let edges = vector (zip [0..size - 1] ([1..size - 1] ++ [-1]))
        capacities = vector (replicate (fromInteger size) 1)
        costs = vector [1..size]
    layout <- either fail return (makeFlowLayout 0 edges)
    let count = fromInteger size
        vertexCount = length (elems (flowVertices layout))
        total = fromInteger (size * (size + 1) `div` 2)
        witness = (total, witnessVector (replicate count 1),
                   witnessVector (replicate vertexCount 0 ++ concatMap (\cost -> [0,fromInteger cost]) (elems costs)))
    work <- accepts "analytic chain" 0 edges capacities costs layout witness
    check "direct sparse work is not proportional to the network"
      (work == CertificateWork (3 * count + 1) count (4 * size))
    check "producer column layout differs from GLPK lexical names"
      (map snd (sortOn fst [("d" ++ show dimension, flowColumns layout ! dimension)
                          | dimension <- [0..count - 1]]) == [1..count])
    check "layout binary round trip changed indices"
      ((decode (encode layout) :: FlowLayout) == layout)
    compareGeneric "analytic chain" 0 edges capacities costs witness True
    if size == 12 then do
      malformedTests edges capacities costs layout witness
      let caps = Map.fromDistinctAscList [(pair,TopL 1) | pair <- elems edges]
          evidence = TimingEvidence 0 (Map.fromDistinctAscList
            [(pair,fromInteger (costs ! dimension)) | (dimension,pair) <- assocs edges])
      solved <- calculationTimed caps evidence Supplier Nothing
      case solved of
        [(True,bound,values,multipliers)] -> do
          _ <- accepts "native GLPK lexical witness" 0 edges capacities costs layout
            (bound,values,multipliers)
          check "native GLPK changed the analytic chain optimum" (bound == total)
        _ -> fail "native GLPK did not supply the expected flow certificate"
    else return ()

  let diamondEdges = vector [(0,1),(0,2),(1,-1),(2,-1)]
      diamondCaps = vector [1,1,1,1]
      diamondCosts = vector [2,0,0,1]
      diamondWitness = (2,witnessVector [1,0,1,0],
        witnessVector ([0,2,0,1] ++ [0,0,1,0,0,0,0,0]))
  diamondLayout <- either fail return (makeFlowLayout 0 diamondEdges)
  _ <- accepts "diamond with a zero-flow branch" 0 diamondEdges diamondCaps diamondCosts
    diamondLayout diamondWitness
  compareGeneric "diamond with a zero-flow branch" 0 diamondEdges diamondCaps diamondCosts
    diamondWitness True
  -- A feasible nonoptimal path must fail even though it obeys every capacity.
  let suboptimal = (1,witnessVector [0,1,0,1], let (_,_,dual) = diamondWitness in dual)
  rejects "suboptimal primal" "objectives differ" 0 diamondEdges diamondCaps diamondCosts diamondLayout suboptimal
  compareGeneric "suboptimal primal" 0 diamondEdges diamondCaps diamondCosts suboptimal False

  let selfEdges = vector [(5,-1),(5,5),(99,99)]
      selfCaps = vector [1,2,0]
      selfCosts = vector [6,11,0]
      selfWitness = (28,witnessVector [1,2,0],witnessVector [0,0,0,0,6,0,11,0,0])
  selfLayout <- either fail return (makeFlowLayout 5 selfEdges)
  selfWork <- accepts "self edges and disconnected zero-capacity vertex" 5 selfEdges selfCaps selfCosts selfLayout selfWitness
  check "self edges emitted nonzero vertex incidence" (checkedCoefficients selfWork == 8)
  compareGeneric "self edges" 5 selfEdges selfCaps selfCosts selfWitness True
  putStrLn "Direct flow certificate checks passed (dense layout, exact duality, sparse work and tampering)."

malformedTests :: Array Int (Integer,Integer) -> Array Int Integer -> Array Int Integer
               -> FlowLayout -> Witness -> IO ()
malformedTests edges capacities costs layout witness@(claimed,primal,dual) = do
  let verify name reason = rejects name reason 0 edges capacities costs
      columns = flowColumns layout
      endpoints = flowEndpoints layout
      vertices = flowVertices layout
      vertexCount = length (elems vertices)
      dimensionCount = length (elems edges)
  verify "duplicate columns" "not a permutation"
    layout {flowColumns = columns // [(1,columns ! 0)]} witness
  forM_ [0,dimensionCount + 1] $ \invalid ->
    verify "out-of-range column" "column index is out of range"
      layout {flowColumns = columns // [(0,invalid)]} witness
  verify "different endpoint" "different machine edges"
    layout {flowEndpoints = endpoints // [(0,(0,0))]} witness
  verify "out-of-range endpoint" "endpoint index is out of range"
    layout {flowEndpoints = endpoints // [(0,(-1,0))]} witness
  verify "missing layout dimension" "layout dimensions disagree"
    layout {flowColumns = vector (drop 1 (elems columns))} witness
  verify "unordered vertices" "not strictly ordered"
    layout {flowVertices = vector (reverse (elems vertices))} witness
  verify "duplicate vertex" "not strictly ordered"
    layout {flowVertices = vertices // [(1,vertices ! 0)]} witness
  verify "missing entry" "missing entry vertex"
    layout {flowVertices = vector ((-1) : [1..toInteger (vertexCount - 1)])} witness
  verify "missing terminal" "missing terminal vertex"
    layout {flowVertices = vertices // [(0,-2)]} witness
  let extra = layout {flowVertices = vector (elems vertices ++ [10000])}
      dualValues = Map.elems dual
      extraWitness = (claimed,primal,witnessVector
        (take vertexCount dualValues ++ [0] ++ drop vertexCount dualValues))
  verify "unused vertex" "unused vertex" extra extraWitness
  verify "missing primal key" "primal keys" layout (claimed,Map.delete 1 primal,dual)
  verify "extra dual key" "dual keys" layout (claimed,primal,Map.insert 10000 0 dual)
  verify "negative lower multiplier" "multiplier is negative" layout
    (claimed,primal,Map.insert (vertexCount + 1) (-1) dual)
  verify "incorrect claimed objective" "claimed WCET" layout (claimed + 1,primal,dual)
  forM_ [0/0,1/0,-1/0] $ \bad -> do
    verify "nonfinite claim" "NaN or infinity" layout (bad,primal,dual)
    verify "nonfinite primal" "NaN or infinity" layout (claimed,Map.insert 1 bad primal,dual)
    verify "nonfinite dual" "NaN or infinity" layout (claimed,primal,Map.insert 1 bad dual)
  rejects "negative capacity" "negative edge capacity" 0 edges
    (capacities // [(0,-1)]) costs layout witness
  rejects "negative cost" "negative transfer cost" 0 edges capacities
    (costs // [(0,-1)]) layout witness
  rejects "understated capacity" "primal witness is infeasible" 0 edges
    (capacities // [(0,0)]) costs layout witness
  rejects "changed cost" "free-column equality" 0 edges capacities
    (costs // [(0,costs ! 0 + 1)]) layout witness
  rejects "missing capacity" "dimensions disagree" 0 edges
    (vector (drop 1 (elems capacities))) costs layout witness
  rejects "duplicate edge" "edge identities are not strictly ordered" 0
    (edges // [(1,edges ! 0)]) capacities costs layout witness
  rejects "terminal entry" "entry is the terminal point" (-1) edges capacities costs layout witness
  rejects "empty network" "edge identifiers" 0 (vector []) (vector []) (vector []) layout witness

  -- Permutation is the soundness requirement, not the spelling convention.
  -- All chain flows are one, so reindexing these two primal entries leaves
  -- the same witness values and should still be accepted.
  _ <- accepts "valid noncanonical column permutation" 0 edges capacities costs
    layout {flowColumns = columns // [(0,columns ! 1),(1,columns ! 0)]} witness
  let shiftedDual = witnessVector
        (map (subtract 5) (take vertexCount dualValues) ++ drop vertexCount dualValues)
  _ <- accepts "negative equality multipliers are unrestricted" 0 edges capacities costs
    layout (claimed,primal,shiftedDual)
  return ()

accepts :: String -> Integer -> Array Int (Integer,Integer) -> Array Int Integer
        -> Array Int Integer -> FlowLayout -> Witness -> IO CertificateWork
accepts name entry edges capacities costs layout witness =
  either (fail . ((name ++ ": ") ++)) return
    (checkFlowCertificate entry edges capacities costs layout witness)

rejects :: String -> String -> Integer -> Array Int (Integer,Integer) -> Array Int Integer
        -> Array Int Integer -> FlowLayout -> Witness -> IO ()
rejects name reason entry edges capacities costs layout witness =
  case checkFlowCertificate entry edges capacities costs layout witness of
    Left problem -> check (name ++ ": wrong diagnostic: " ++ problem) (reason `isInfixOf` problem)
    Right _ -> fail ("flow certificate accepted " ++ name)

-- Compare against the existing generic matrix specification, including its
-- GLPK lexical column numbering and exact certificate predicate.
compareGeneric :: String -> Integer -> Array Int (Integer,Integer) -> Array Int Integer
               -> Array Int Integer -> Witness -> Bool -> IO ()
compareGeneric name entry edges capacities costs witness expected = do
  let caps = Map.fromDistinctAscList
        [(pair,TopL (fromInteger (capacities ! dimension))) | (dimension,pair) <- assocs edges]
      evidence = TimingEvidence entry (Map.fromDistinctAscList
        [(pair,fromInteger (costs ! dimension)) | (dimension,pair) <- assocs edges])
  program <- either fail return (timingProgram caps evidence)
  problem <- either fail return (checkerProblem program)
  let accepted = case checkCertificate problem witness of Right () -> True; Left _ -> False
  check (name ++ ": direct/generic LP predicates disagree") (accepted == expected)

inScratch :: IO a -> IO a
inScratch action = bracket create removePathForcibly (\path -> withCurrentDirectory path action)
  where create = do
          temporary <- getTemporaryDirectory
          (path,handle) <- openTempFile temporary "wcetac-flow-certificate-test"
          hClose handle
          removeFile path
          createDirectory path
          return path
