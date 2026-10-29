module CountCertificateTests (runCountCertificateTests) where

import Analyzer.CountCertificate
import Control.Monad (forM_, unless)
import Data.Array (Array, (!), (//), elems, listArray)
import Data.Binary (decodeOrFail, encode)
import qualified Data.ByteString.Lazy as Bytes

runCountCertificateTests :: IO ()
runCountCertificateTests = do
  graphTests
  tamperingTests
  cycleTests
  transportTests
  linearObligationsTest
  putStrLn "Affine traversal-count certificates passed local, tampering and cycle checks."

vector :: [a] -> Array Int a
vector values = listArray (0, length values - 1) values

graph :: Int -> Int -> [Int] -> [Int] -> [(Int, Int, Maybe Int)] -> CountGraph
graph nodes dimensions entries exits edges = CountGraph nodes dimensions entries exits $
  vector [CountEdge source target dimension | (source, target, dimension) <- edges]

assert :: String -> Bool -> IO ()
assert name holds = unless holds (fail name)

produced :: String -> CountGraph -> IO CountWitness
produced name input = case produceCountCertificate input of
  Left reason -> fail (name ++ ": " ++ reason)
  Right witness -> accepted name input witness >> return witness

accepted :: String -> CountGraph -> CountWitness -> IO ()
accepted name input witness = case checkCountCertificate input witness of
  Left reason -> fail (name ++ ": " ++ reason)
  Right _ -> return ()

rejected :: String -> CountGraph -> CountWitness -> IO ()
rejected name input witness = case checkCountCertificate input witness of
  Left _ -> return ()
  Right _ -> fail (name ++ ": invalid count witness accepted")

diamond :: CountGraph
diamond = graph 5 3 [0] [4]
  [(0,1,Nothing), (0,2,Nothing), (1,3,Just 0), (2,3,Just 1), (3,4,Just 2)]

graphTests :: IO ()
graphTests = do
  witness <- produced "diamond" diamond
  assert "diamond independently maximizes each traversal counter"
    (elems (countUpperBounds witness) == [1,1,1])
  assert "diamond join preserves both predecessor counts"
    (elems (countAtNodes witness ! 3) == [1,1,0])
  let nested = graph 8 2 [0] [7]
        [(0,1,Nothing), (0,6,Nothing), (1,2,Just 0), (1,3,Just 0),
         (2,4,Just 0), (3,4,Just 1), (4,5,Just 1),
         (5,7,Just 0), (6,7,Just 1)]
  nestedWitness <- produced "nested alternatives" nested
  assert "nested paths accumulate repeated visits to one counted relation"
    (elems (countUpperBounds nestedWitness) == [3,2])
  let boundaries = graph 6 1 [0,1] [4,5]
        [(0,2,Just 0), (1,2,Nothing), (2,3,Just 0), (3,4,Just 0), (2,5,Nothing)]
  boundaryWitness <- produced "multiple entries and exits" boundaries
  assert "longest of multiple entry and exit paths" (elems (countUpperBounds boundaryWitness) == [3])
  -- A global bound is checked at every node, including a node not named as an
  -- exit.  The count theorem therefore does not depend on exit classification.
  accepted "prefix bounds do not require exit classification"
    boundaries { countExits = [] } boundaryWitness
  let disconnected = graph 5 1 [0] [1,4]
        [(0,1,Nothing), (2,3,Just 0), (3,4,Just 0)]
  disconnectedWitness <- produced "all graph components" disconnected
  assert "unreachable obligations are not silently discarded"
    (elems (countUpperBounds disconnectedWitness) == [2])
  let emptyCounters = graph 2 0 [0] [1] [(0,1,Nothing)]
  _ <- produced "control-only graph with no counted transfers" emptyCounters
  let large = 2 ^ (150 :: Int)
      relaxed = witness
        { countAtNodes = fmap (fmap (+ large)) (countAtNodes witness)
        , countUpperBounds = fmap (+ large) (countUpperBounds witness) }
  accepted "nonleast affine bounds with arbitrary precision integers" diamond relaxed
  assert "nonleast witness is different from producer optimum" (relaxed /= witness)

tamperingTests :: IO ()
tamperingTests = do
  witness <- produced "tampering baseline" diamond
  let rows = countAtNodes witness
      upper = countUpperBounds witness
      replaceRow node row = witness { countAtNodes = rows // [(node, vector row)] }
  rejected "missing node" diamond witness { countAtNodes = vector (take 4 (elems rows)) }
  rejected "extra node" diamond witness { countAtNodes = vector (elems rows ++ [rows ! 4]) }
  rejected "misindexed nodes" diamond witness { countAtNodes = listArray (1,5) (elems rows) }
  rejected "missing node counter" diamond (replaceRow 2 [0,0])
  rejected "extra node counter" diamond (replaceRow 2 [0,0,0,0])
  rejected "missing global counter" diamond witness { countUpperBounds = vector [1,1] }
  rejected "extra global counter" diamond witness { countUpperBounds = vector [1,1,1,0] }
  rejected "negative global bound" diamond witness { countUpperBounds = upper // [(0,-1)] }
  rejected "negative node bound" diamond (replaceRow 0 [-1,0,0])
  rejected "understated advertised bound" diamond witness { countUpperBounds = upper // [(2,0)] }
  rejected "understated edge target" diamond (replaceRow 4 [1,1,0])
  rejected "forgotten alternative at join" diamond (replaceRow 3 [1,0,0])
  rejected "larger source without larger successor" diamond (replaceRow 1 [1,0,0])
  rejected "changed counter label" diamond
    { countTransitions = countTransitions diamond // [(0, CountEdge 0 1 (Just 2))] } witness
  forM_ [ diamond { countNodes = 0 }
        , diamond { countDimensions = -1 }
        , diamond { countEntries = [] }
        , diamond { countEntries = [0,0] }
        , diamond { countEntries = [-1] }
        , diamond { countExits = [5] }
        , diamond { countExits = [4,4] }
        , diamond { countTransitions = vector [CountEdge 0 5 (Just 0)] }
        , diamond { countTransitions = vector [CountEdge 0 1 (Just 3)] }
        , diamond { countTransitions = vector [CountEdge 0 1 (Just (-1))] }
        , diamond { countTransitions = listArray (1,5) (elems (countTransitions diamond)) }
        ] $ \malformed -> rejected "malformed count graph" malformed witness
  -- Deleting a graph edge is not detectable by a count-component checker if
  -- the remaining obligations hold.  Binding this graph to the complete
  -- semantic transition graph is explicitly the enclosing checker's job.
  accepted "graph coverage is a separate semantic obligation"
    diamond { countTransitions = vector (drop 1 (elems (countTransitions diamond))) } witness

cycleTests :: IO ()
cycleTests = do
  let positiveCycle = graph 2 1 [0] [] [(0,1,Just 0), (1,0,Nothing)]
      epsilonCycle = graph 2 1 [0] [] [(0,1,Nothing), (1,0,Nothing)]
      bounded = CountWitness (vector [vector [0],vector [0]]) (vector [0])
  forM_ [positiveCycle, epsilonCycle] $ \cyclic ->
    case produceCountCertificate cyclic of
      Left reason -> assert "producer cycle diagnostic is explicit Unknown"
        (take 25 reason == "COUNT CERTIFICATE UNKNOWN")
      Right _ -> fail "acyclic count producer accepted a cyclic graph"
  rejected "a positive cycle cannot have a finite counter invariant" positiveCycle bounded
  rejected "raising the cycle bound does not certify its increments" positiveCycle
    (CountWitness (vector [vector [100],vector [100]]) (vector [100]))
  -- This certificate establishes a traversal count of zero, not termination.
  -- Its validity is independent of the producer's restricted DAG strategy.
  accepted "epsilon cycle has a valid count invariant but no termination claim" epsilonCycle bounded

transportTests :: IO ()
transportTests = do
  witness <- produced "transport baseline" diamond
  case decodeOrFail (encode witness) of
    Left (_,_,reason) -> fail ("count witness round trip: " ++ reason)
    Right (rest,_,decoded) -> do
      assert "count witness transport preserves all rows" (Bytes.null rest && decoded == witness)
      accepted "decoded count witness" diamond decoded
  case decodeOrFail (encode diamond) of
    Left (_,_,reason) -> fail ("count graph round trip: " ++ reason)
    Right (rest,_,decoded) -> assert "count graph transport preserves all edges"
      (Bytes.null rest && decoded == diamond)
  case decodeOrFail (Bytes.init (encode witness)) of
    Left _ -> return ()
    Right (_,_,decoded) -> fail ("truncated count witness decoded: " ++ show (decoded :: CountWitness))

linearObligationsTest :: IO ()
linearObligationsTest = do
  let nodes = 2000
      dimensions = 3
      input = graph nodes dimensions [0] [nodes - 1]
        [(node,node + 1,Just (node `mod` dimensions)) | node <- [0 .. nodes - 2]]
  witness <- produced "long obligation chain" input
  assert "long chain counters independently match edge occurrences"
    (elems (countUpperBounds witness) == [667,666,666])
  case checkCountCertificate input witness of
    Left reason -> fail reason
    Right stats -> assert "checker reports each expanded scalar obligation once"
      (stats == CountCheckStats nodes (nodes - 1) dimensions
        (toInteger dimensions * (1 + 2 * toInteger nodes + 1 + toInteger (nodes - 1))))
