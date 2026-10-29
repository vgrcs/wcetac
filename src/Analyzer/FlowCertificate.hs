{-# LANGUAGE ScopedTypeVariables #-}
-- | Exact checking of a bounded network-flow LP without constructing a
-- generic sparse matrix. The supplied layout provides indices, not trusted
-- constraints: endpoint labels and column permutation are checked below.
module Analyzer.FlowCertificate
  ( FlowLayout(..), makeFlowLayout, checkFlowCertificate ) where

import Control.Monad (foldM, forM_, replicateM, unless)
import Control.Monad.ST (ST, runST)
import Data.Array (Array, (!), array, assocs, bounds, elems, listArray)
import Data.Array.ST (STArray, freeze, newArray, readArray, writeArray)
import Data.Binary (Binary(..), Get, Put)
import Data.List (findIndex, foldl')
import qualified Data.Map as Map
import qualified Data.Set as Set

import Analyzer.LPChecker (CertificateWork(..))

-- | Vertices are sorted labels. Endpoints and columns are indexed by the
-- zero-based edge dimension. Columns are a bijection to witness keys 1..K.
-- The producer uses GLPK's lexical d0,d1,d10,... convention; any consistently
-- checked bijection describes the same LP and is sound for the consumer.
data FlowLayout = FlowLayout
  { flowVertices :: Array Int Integer
  , flowEndpoints :: Array Int (Int, Int)
  , flowColumns :: Array Int Int
  } deriving (Eq, Show)

putDense :: (a -> Put) -> Array Int a -> Put
putDense putElement values = put (bounds values) >> mapM_ putElement (elems values)

getDense :: Get a -> Get (Array Int a)
getDense getElement = do
  limits@(lower,upper) <- get
  unless (lower == 0 && upper >= -1 && upper < maxBound) $
    fail "flow certificate array has invalid dense bounds"
  values <- replicateM (upper + 1) getElement
  return (listArray limits values)

instance Binary FlowLayout where
  put layout = do
    putDense put (flowVertices layout)
    putDense put (flowEndpoints layout)
    putDense put (flowColumns layout)
  get = FlowLayout <$> getDense get <*> getDense get <*> getDense get

require :: Bool -> String -> Either String ()
require condition reason = unless condition (Left ("FLOW CERTIFICATE: " ++ reason))

denseSize :: String -> Array Int a -> Either String Int
denseSize label values = do
  let (lower,upper) = bounds values
  require (lower == 0 && upper >= 0 && upper < maxBound)
    (label ++ " identifiers are not dense and nonempty")
  return (upper + 1)

strictlyOrdered :: Ord a => [a] -> Bool
strictlyOrdered values = and (zipWith (<) values (drop 1 values))

validateEdges :: Integer -> Array Int (Integer,Integer) -> Either String Int
validateEdges entry edges = do
  require (entry /= -1) "entry is the terminal point"
  count <- denseSize "edge" edges
  require (strictlyOrdered (elems edges)) "edge identities are not strictly ordered"
  return count

-- | Producer indexing may sort and use maps. The consumer validates the
-- resulting witnesses by direct array access and does not repeat this work.
makeFlowLayout :: Integer -> Array Int (Integer,Integer) -> Either String FlowLayout
makeFlowLayout entry edges = do
  count <- validateEdges entry edges
  let vertices = Set.toAscList $ Set.fromList
        (entry : (-1) : concatMap (\(source,target) -> [source,target]) (elems edges))
      indices = Map.fromDistinctAscList (zip vertices [0..])
      lexical = Map.fromList [("d" ++ show dimension, dimension) | dimension <- [0..count - 1]]
      columns = array (bounds edges)
        [(dimension,column) | (column,dimension) <- zip [1..] (Map.elems lexical)]
  return FlowLayout
    { flowVertices = listArray (0,length vertices - 1) vertices
    , flowEndpoints = listArray (bounds edges)
        [(indices Map.! source, indices Map.! target) | (source,target) <- elems edges]
    , flowColumns = columns
    }

-- | Check the exact same free-column LP as TimingLP: vertex flow equalities
-- followed by [-x_e <= 0, x_e <= capacity_e] for each edge. Every finite
-- Double is interpreted as its exact Rational; no tolerance or rounding is
-- used. Initial graph/trace, count and timing soundness are separate premises.
--
-- Checking takes O(V+E) arithmetic operations and array/key traversal, plus
-- operand bit costs. It includes layout validation and never sorts, builds a
-- generic LP, searches a map per coefficient, or invokes an optimizer.
checkFlowCertificate
  :: Integer -> Array Int (Integer,Integer) -> Array Int Integer -> Array Int Integer
  -> FlowLayout -> (Double, Map.Map Int Double, Map.Map Int Double)
  -> Either String CertificateWork
checkFlowCertificate entry edges capacities costs layout (claimed,primal,dual) = do
  edgeCount <- validateEdges entry edges
  let vertices = flowVertices layout
      endpoints = flowEndpoints layout
      columns = flowColumns layout
      edgeLimits = bounds edges
  vertexCount <- denseSize "vertex" vertices
  require (strictlyOrdered (elems vertices)) "vertex labels are not strictly ordered"
  require (bounds capacities == edgeLimits && bounds costs == edgeLimits)
    "cost or capacity dimensions disagree"
  require (bounds endpoints == edgeLimits && bounds columns == edgeLimits)
    "layout dimensions disagree"
  require (all (>= 0) (elems capacities)) "negative edge capacity"
  require (all (>= 0) (elems costs)) "negative transfer cost"
  entryIndex <- maybe (Left "FLOW CERTIFICATE: missing entry vertex") Right
    (findIndex (== entry) (elems vertices))
  exitIndex <- maybe (Left "FLOW CERTIFICATE: missing terminal vertex") Right
    (findIndex (== (-1)) (elems vertices))
  let validVertex vertex = vertex >= 0 && vertex < vertexCount
  forM_ (assocs edges) $ \(dimension,(source,target)) -> do
    let (from,to) = endpoints ! dimension
        column = columns ! dimension
    require (validVertex from && validVertex to) "endpoint index is out of range"
    require (vertices ! from == source && vertices ! to == target)
      "endpoint indices name different machine edges"
    require (column >= 1 && column <= edgeCount) "column index is out of range"
  let rowTotal = toInteger vertexCount + 2 * toInteger edgeCount
  require (rowTotal < toInteger (maxBound :: Int)) "row count is outside the supported index range"
  let rowCount = fromInteger rowTotal
  require (Map.keys primal == [1..edgeCount]) "primal keys do not match LP columns"
  require (Map.keys dual == [1..rowCount]) "dual keys do not match LP rows"
  require (all finite (claimed : Map.elems primal ++ Map.elems dual))
    "certificate contains NaN or infinity"
  let x = listArray (1,edgeCount) (map toRational (Map.elems primal))
      y = listArray (1,rowCount) (map toRational (Map.elems dual))
      (balances,usedVertices,uniqueColumns,primalBounds,dualSigns,dualEquations,
        primalObjective,boundObjective,terms) =
          scanEdges vertexCount edgeCount entryIndex exitIndex endpoints columns capacities costs x y
      vertexValid (feasible,allUsed,visits) (vertex,activity) =
        let required = if vertex == entryIndex then 1 else if vertex == exitIndex then -1 else 0
            feasible' = feasible && activity == required
            allUsed' = allUsed && usedVertices ! vertex
            visits' = visits + 1
        in feasible' `seq` allUsed' `seq` visits' `seq` (feasible',allUsed',visits')
      (flowFeasible,verticesUsed,vertexVisits) = foldl' vertexValid (True,True,0) (assocs balances)
      dualObjective = y ! (entryIndex + 1) - y ! (exitIndex + 1) + boundObjective
  require uniqueColumns "column indices are not a permutation"
  require verticesUsed "layout contains an unused vertex"
  require (flowFeasible && primalBounds) "primal witness is infeasible"
  require dualSigns "upper-bound dual multiplier is negative"
  require dualEquations "dual witness does not satisfy free-column equality"
  require (primalObjective == dualObjective) "primal and dual objectives differ"
  require (toRational claimed == primalObjective) "claimed WCET differs from the objective"
  return (CertificateWork (vertexVisits + 2 * edgeCount) edgeCount terms)

finite :: Double -> Bool
finite value = not (isNaN value || isInfinite value)

scanEdges
  :: Int -> Int -> Int -> Int -> Array Int (Int,Int) -> Array Int Int
  -> Array Int Integer -> Array Int Integer -> Array Int Rational -> Array Int Rational
  -> (Array Int Rational, Array Int Bool, Bool, Bool, Bool, Bool, Rational, Rational, Integer)
scanEdges vertices edges entry terminal endpoints columns capacities costs x y = runST scan
  where
    scan :: forall s. ST s
      (Array Int Rational, Array Int Bool, Bool, Bool, Bool, Bool, Rational, Rational, Integer)
    scan = do
      balances <- newArray (0,vertices - 1) 0 :: ST s (STArray s Int Rational)
      used <- newArray (0,vertices - 1) False :: ST s (STArray s Int Bool)
      seen <- newArray (1,edges) False :: ST s (STArray s Int Bool)
      writeArray used entry True
      writeArray used terminal True
      let addBalance vertex amount = do
            old <- readArray balances vertex
            let updated = old + amount
            updated `seq` writeArray balances vertex updated
          visit (unique,primalValid,signs,equations,objective,boundObjective,terms) dimension = do
            let (from,to) = endpoints ! dimension
                column = columns ! dimension
                value = x ! column
                capacity = capacities ! dimension
                cost = costs ! dimension
                lower = y ! (vertices + 2 * dimension + 1)
                upper = y ! (vertices + 2 * dimension + 2)
                flowDual = if from == to then 0 else y ! (from + 1) - y ! (to + 1)
            duplicate <- readArray seen column
            writeArray seen column True
            writeArray used from True
            writeArray used to True
            if from == to then return () else do
              addBalance from value
              addBalance to (negate value)
            let unique' = unique && not duplicate
                primalValid' = primalValid && value >= 0 && value <= fromInteger capacity
                signs' = signs && lower >= 0 && upper >= 0
                equations' = equations && flowDual - lower + upper == fromInteger cost
                objective' = objective + fromInteger cost * value
                boundObjective' = boundObjective + fromInteger capacity * upper
                terms' = terms + 2 + if from == to then 0 else 2
            unique' `seq` primalValid' `seq` signs' `seq` equations' `seq`
              objective' `seq` boundObjective' `seq` terms' `seq`
              return (unique',primalValid',signs',equations',objective',boundObjective',terms')
      (unique,primalValid,signs,equations,objective,boundObjective,terms) <-
        foldM visit (True,True,True,True,0,0,0) [0..edges - 1]
      finalBalances <- freeze balances
      finalUsed <- freeze used
      return (finalBalances,finalUsed,unique,primalValid,signs,equations,
              objective,boundObjective,terms)
