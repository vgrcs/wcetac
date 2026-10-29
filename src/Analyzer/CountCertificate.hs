{-# LANGUAGE ScopedTypeVariables #-}
-- | Local certificates for traversal counts on a finite obligation graph.
--
-- For counter i, the row at node v denotes the affine assertion
-- @c_i <= countAtNodes ! v ! i@.  Every incoming counter starts at zero;
-- a transition increments its selected counter by one, or increments none.
-- The checker verifies these assertions at every entry and across every edge,
-- and checks that every row is bounded by the advertised global vector.
-- Induction therefore bounds every represented finite execution prefix.
--
-- The caller must establish initial-state and transition coverage when it
-- constructs this graph.  This module neither decides machine feasibility nor
-- derives traversal bounds from stabilization of a reachability invariant.
-- In particular, count bounds alone do not exclude infinite epsilon paths.
-- The producer currently supports DAGs only; the checker does not rerun it.
module Analyzer.CountCertificate
  ( CountEdge(..), CountGraph(..), CountWitness(..), CountCheckStats(..)
  , produceCountCertificate, checkCountCertificate
  ) where

import Control.Monad (forM, forM_, replicateM, unless)
import Control.Monad.ST (ST, runST)
import Data.Array (Array, (!), accumArray, assocs, bounds, elems, listArray)
import Data.Array.ST (STArray, freeze, newArray, newListArray, readArray, writeArray)
import Data.Binary (Binary(..), Get, Put)
import Data.List (foldl')
import qualified Data.Sequence as Seq

-- | Array position supplies the dense edge identifier.  Several graph edges
-- may increment the same traversal counter.  'Nothing' is an epsilon edge.
data CountEdge = CountEdge
  { countSource :: Int
  , countTarget :: Int
  , countIndex :: Maybe Int
  } deriving (Eq, Show)

-- | Node and counter identifiers range from zero to their respective sizes
-- minus one.  Exits are boundary metadata: the theorem covers all prefixes,
-- and the caller separately establishes that its declared exits are complete.
data CountGraph = CountGraph
  { countNodes :: Int
  , countDimensions :: Int
  , countEntries :: [Int]
  , countExits :: [Int]
  , countTransitions :: Array Int CountEdge
  } deriving (Eq, Show)

data CountWitness = CountWitness
  { countAtNodes :: Array Int (Array Int Integer)
  , countUpperBounds :: Array Int Integer
  } deriving (Eq, Show)

-- | Scalar checks count exact nonnegativity, initialization, transfer and
-- global-bound inequalities.  Accepted checking uses
-- @K * (1 + 2*V + numberOfEntries + E)@ such inequalities.  It is linear in
-- the expanded local obligations, O((V+E)*(K+1)), rather than necessarily linear
-- in a V*K node table on a graph with unbounded outdegree.  Integer arithmetic
-- additionally depends on operand bit lengths.
data CountCheckStats = CountCheckStats
  { checkedCountNodes :: Int
  , checkedCountEdges :: Int
  , checkedCountDimensions :: Int
  , checkedCountScalars :: Integer
  } deriving (Eq, Show)

-- These arrays use an explicit dense transport format.  Decoding reads exactly
-- the announced number of elements, so an undersized array cannot hide an
-- undefined element inside a successfully decoded witness.
putVectorWith :: (a -> Put) -> Array Int a -> Put
putVectorWith putElement vector = do
  put (bounds vector)
  mapM_ putElement (elems vector)

getVectorWith :: Get a -> Get (Array Int a)
getVectorWith getElement = do
  limits@(lower, upper) <- get
  unless (lower == 0 && upper >= -1 && upper < maxBound) $
    fail "count certificate array has invalid dense bounds"
  values <- replicateM (upper + 1) getElement
  return (listArray limits values)

instance Binary CountEdge where
  put (CountEdge source target dimension) = put source >> put target >> put dimension
  get = CountEdge <$> get <*> get <*> get

instance Binary CountGraph where
  put graph = do
    put (countNodes graph)
    put (countDimensions graph)
    put (countEntries graph)
    put (countExits graph)
    putVectorWith put (countTransitions graph)
  get = CountGraph <$> get <*> get <*> get <*> get <*> getVectorWith get

instance Binary CountWitness where
  put witness = do
    putVectorWith (putVectorWith put) (countAtNodes witness)
    putVectorWith put (countUpperBounds witness)
  get = CountWitness <$> getVectorWith (getVectorWith get) <*> getVectorWith get

instance Binary CountCheckStats where
  put (CountCheckStats nodes edges dimensions scalars) =
    put nodes >> put edges >> put dimensions >> put scalars
  get = CountCheckStats <$> get <*> get <*> get <*> get

require :: Bool -> String -> Either String ()
require condition reason = unless condition (Left ("COUNT CERTIFICATE: " ++ reason))

validateGraph :: CountGraph -> Either String ()
validateGraph graph = do
  require (countNodes graph > 0) "the graph has no nodes"
  require (countDimensions graph >= 0) "negative counter dimension"
  require (not (null (countEntries graph))) "the graph has no entries"
  let validNode node = node >= 0 && node < countNodes graph
      validDimension dimension = dimension >= 0 && dimension < countDimensions graph
      uniqueNodes nodes = all (<= (1 :: Int)) $ elems $
        accumArray (+) 0 (0, countNodes graph - 1) [(node, 1) | node <- nodes]
  require (all validNode (countEntries graph)) "entry node is out of range"
  require (all validNode (countExits graph)) "exit node is out of range"
  require (uniqueNodes (countEntries graph)) "duplicate entry node"
  require (uniqueNodes (countExits graph)) "duplicate exit node"
  let (lower, upper) = bounds (countTransitions graph)
  require (lower == 0 && upper >= -1 && upper < maxBound)
    "transition identifiers are not dense and zero based"
  forM_ (elems (countTransitions graph)) $ \edge -> do
    require (validNode (countSource edge) && validNode (countTarget edge))
      "transition endpoint is out of range"
    require (maybe True validDimension (countIndex edge))
      "transition counter is out of range"

-- | Produce exact longest-path counter bounds on an acyclic obligation graph.
-- All graph components participate, including unreachable components: this
-- producer never silently removes an obligation on a feasibility assumption.
-- Cycles return Unknown, including cycles consisting solely of epsilon edges.
produceCountCertificate :: CountGraph -> Either String CountWitness
produceCountCertificate graph = do
  validateGraph graph
  let outgoing = outgoingEdges graph
  order <- topologicalOrder graph outgoing
  let rows = propagateBounds graph outgoing order
      dimensions = countDimensions graph
      upper = [foldl' (\largest row -> max largest (row ! dimension)) 0 (elems rows)
              | dimension <- [0 .. dimensions - 1]]
      witness = CountWitness rows (listArray (0, dimensions - 1) upper)
  -- Keep producer and consumer interfaces compositional: callers receive a
  -- checked witness, while the consumer only performs the local obligations.
  _ <- checkCountCertificate graph witness
  return witness

outgoingEdges :: CountGraph -> Array Int [CountEdge]
outgoingEdges graph = accumArray (flip (:)) [] (0, countNodes graph - 1)
  [(countSource edge, edge) | edge <- elems (countTransitions graph)]

topologicalOrder :: CountGraph -> Array Int [CountEdge] -> Either String [Int]
topologicalOrder graph outgoing = runST build
  where
    nodeLimits = (0, countNodes graph - 1)
    incoming = accumArray (+) (0 :: Int) nodeLimits
      [(countTarget edge, 1) | edge <- elems (countTransitions graph)]
    initialQueue = Seq.fromList [node | (node, degree) <- assocs incoming, degree == 0]
    build :: forall s. ST s (Either String [Int])
    build = do
      degrees <- newListArray nodeLimits (elems incoming) :: ST s (STArray s Int Int)
      let decrease queue [] = return queue
          decrease queue (edge:rest) = do
            let target = countTarget edge
            degree <- readArray degrees target
            writeArray degrees target (degree - 1)
            decrease (if degree == 1 then queue Seq.|> target else queue) rest
          visit queue visited total = case Seq.viewl queue of
            Seq.EmptyL -> return $
              if total == countNodes graph then Right (reverse visited)
              else Left "COUNT CERTIFICATE UNKNOWN: cyclic graph requires another counter invariant"
            node Seq.:< rest -> do
              next <- decrease rest (outgoing ! node)
              visit next (node:visited) (total + 1)
      visit initialQueue [] 0

propagateBounds :: CountGraph -> Array Int [CountEdge] -> [Int]
                -> Array Int (Array Int Integer)
propagateBounds graph outgoing order = runST build
  where
    dimensionLimits = (0, countDimensions graph - 1)
    zero = listArray dimensionLimits (replicate (countDimensions graph) 0)
    build :: forall s. ST s (Array Int (Array Int Integer))
    build = do
      rows <- newArray (0, countNodes graph - 1) zero
        :: ST s (STArray s Int (Array Int Integer))
      forM_ order $ \source -> do
        sourceBounds <- readArray rows source
        forM_ (outgoing ! source) $ \edge -> do
          old <- readArray rows (countTarget edge)
          lifted <- forM (assocs old) $ \(dimension, bound) -> do
            let next = max bound (sourceBounds ! dimension + increment edge dimension)
            next `seq` return next
          writeArray rows (countTarget edge) (listArray dimensionLimits lifted)
      freeze rows

increment :: CountEdge -> Int -> Integer
increment edge dimension = if countIndex edge == Just dimension then 1 else 0

-- | Check entry assertions, every transfer and every advertised bound once.
-- This accepts sound nonleast bounds and performs no worklist iteration,
-- longest-path computation or call to the producer.  It is a count-component
-- checker; semantic graph coverage remains a separate obligation.
checkCountCertificate :: CountGraph -> CountWitness -> Either String CountCheckStats
checkCountCertificate graph witness = do
  validateGraph graph
  let rows = countAtNodes witness
      upper = countUpperBounds witness
      dimensions = countDimensions graph
      dimensionLimits = (0, dimensions - 1)
      indices = [0 .. dimensions - 1]
  require (bounds rows == (0, countNodes graph - 1))
    "node witness does not cover every graph node exactly"
  require (bounds upper == dimensionLimits)
    "global bounds do not cover every counter exactly"
  forM_ (elems rows) $ \row ->
    require (bounds row == dimensionLimits)
      "node row does not cover every counter exactly"
  require (all (>= 0) (elems upper)) "negative global counter bound"
  forM_ (elems rows) $ \row -> forM_ indices $ \dimension -> do
    require (row ! dimension >= 0) "negative node counter bound"
    require (row ! dimension <= upper ! dimension)
      "node bound exceeds the advertised global bound"
  forM_ (countEntries graph) $ \entry -> forM_ indices $ \dimension ->
    require (0 <= rows ! entry ! dimension) "initial zero counter is not covered"
  forM_ (elems (countTransitions graph)) $ \edge -> forM_ indices $ \dimension ->
    require (rows ! countSource edge ! dimension + increment edge dimension
               <= rows ! countTarget edge ! dimension)
      "transition does not preserve the affine counter invariant"
  let nodes = countNodes graph
      edges = length (elems (countTransitions graph))
      scalarChecks = toInteger dimensions *
        (1 + 2 * toInteger nodes + toInteger (length (countEntries graph)) + toInteger edges)
  return (CountCheckStats nodes edges dimensions scalarChecks)
