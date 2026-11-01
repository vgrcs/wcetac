{-# LANGUAGE ScopedTypeVariables #-}
-- | Untrusted adapter to the extracted Rocq component checker.  Acceptance
-- must be sound for arbitrary supplied evidence; producer correctness is not
-- a premise.  The Haskell machine-semantic consumer remains outside the
-- extracted proof boundary, so component success is not a verified WCET result.
module Analyzer.FormalKernel
  ( encodeFormalComponents, checkFormalComponents ) where

import Control.Exception (SomeException, catch, displayException)
import Control.Monad (unless)
import Data.Array (accumArray, bounds, elems, (!), inRange)
import Data.List (stripPrefix)
import qualified Data.Map.Strict as Map
import Data.Ratio (numerator, denominator)
import System.Exit (ExitCode(..))
import System.Process (readProcessWithExitCode)
import Text.Read (readMaybe)

import Analyzer.CountCertificate
import Analyzer.FlowCertificate
import Analyzer.Label (ipoint)
import Analyzer.LocalCertificate
import Analyzer.LRService
import Analyzer.OnePass (localCostVector)
import Analyzer.TimingModel

type OptimizationWitness = (Double, Map.Map Int Double, Map.Map Int Double)

-- | This is an untrusted serializer: the extracted consumer parses and checks
-- every numeric witness.  Finite Doubles retain their exact binary rational
-- values, including those beyond decimal floating-point printing precision.
encodeFormalComponents :: TimingModel -> CountGraph -> LocalCertificate b
                       -> OptimizationWitness -> Either String String
encodeFormalComponents model graph certificate (claimed,primal,dual) = do
  contract <- case model of
    LRService lr -> Right lr
    _ -> Left "formal LR components do not cover the TDM comparator"
  let layout = localFlowLayout certificate
      vertices = flowVertices layout
      endpoints = flowEndpoints layout
      columns = flowColumns layout
      edges = localCountEdges certificate
      countWitness = localCounts certificate
      capacity = countUpperBounds countWitness
      costs = localCostVector certificate
      annotations = localAnnotations certificate
      entry = localEntry certificate
      edgeSize = length (elems edges)
      vertexSize = length (elems vertices)
      vertexIndex = Map.fromList (zip (elems vertices) [0 :: Int ..])
      -- Only control forks have uncounted successors.  Their structural
      -- locations decrease between forks; a transfer/terminal has rank zero.
      -- This is an untrusted proposed rank, checked on every epsilon edge by
      -- the extracted kernel (locations alone need not decrease into transfers).
      controlNodes = accumArray (||) False (bounds annotations)
        [(countSource edge, True) | edge <- elems (countTransitions graph),
          countIndex edge == Nothing]
      ranks = [if controlNodes ! i
                 then toInteger (annotationLocation (annotations ! i)) + 1
                 else 0 | i <- [fst (bounds annotations)..snd (bounds annotations)]]
      require condition message = unless condition (Left message)
      exact x = let r = toRational x in [numerator r, denominator r]
      rational r = [numerator r, denominator r]
      sized xs = toInteger (length xs) : xs
  require (all (\x -> not (isNaN x || isInfinite x))
    (claimed : Map.elems primal ++ Map.elems dual)) "nonfinite formal optimization witness"
  require (inRange (bounds annotations) entry) "formal entry reference outside annotations"
  require (bounds endpoints == bounds edges && bounds columns == bounds edges &&
           bounds capacity == bounds edges && bounds costs == bounds edges)
    "formal flow dimensions disagree"
  require (bounds vertices == (0, vertexSize - 1) && Map.size vertexIndex == vertexSize)
    "formal flow vertices are not dense and unique"
  require (bounds annotations == (0, countNodes graph - 1) &&
           all (\edge -> inRange (bounds annotations) (countSource edge) &&
                         inRange (bounds annotations) (countTarget edge))
             (elems (countTransitions graph))) "formal count node dimensions disagree"
  require (Map.keys primal == [1..edgeSize] &&
           Map.keys dual == [1..vertexSize + 2*edgeSize]) "formal witness keys disagree"
  let entryLabel = ipoint (annotationLabel (annotations ! entry))
  from <- maybe (Left "formal entry vertex missing") Right
    (Map.lookup entryLabel vertexIndex)
  to <- maybe (Left "formal exit vertex missing") Right
    (Map.lookup (-1) vertexIndex)
  -- This projection is proposed evidence, not an authoritative graph bridge.
  -- The extracted checker checks every entry and transition against the
  -- submitted flow endpoints, including preservation on epsilon edges.
  projection <- mapM (\a -> maybe (Left "formal annotation flow vertex missing") Right
    (Map.lookup (ipoint (annotationLabel a)) vertexIndex)) (elems annotations)
  let numbers = [57434554,2] ++ rational (lrLatency contract) ++ rational (lrRate contract) ++
        [toInteger (countNodes graph), toInteger (countDimensions graph)] ++
        sized (map toInteger (countEntries graph)) ++
        [toInteger (length (elems (countTransitions graph)))] ++
        concat [[toInteger (countSource edge),toInteger (countTarget edge),
                 maybe (-1) toInteger (countIndex edge)]
                | edge <- elems (countTransitions graph)] ++
        concatMap elems (elems (countAtNodes countWitness)) ++ elems capacity ++
        ranks ++ map toInteger projection ++
        [toInteger vertexSize,toInteger from,toInteger to,toInteger edgeSize] ++
        concat [[toInteger source,toInteger target,cap,cost]
                | ((source,target),cap,cost) <- zip3 (elems endpoints) (elems capacity) (elems costs)] ++
        map (\column -> toInteger column - 1) (elems columns) ++
        concatMap exact (Map.elems primal) ++
        concatMap (exact . (dual Map.!)) [1..vertexSize] ++
        concatMap (exact . (dual Map.!)) [vertexSize + 2*i + 1 | i <- [0..edgeSize-1]] ++
        concatMap (exact . (dual Map.!)) [vertexSize + 2*i + 2 | i <- [0..edgeSize-1]] ++
        exact claimed
  return (unwords (map show numbers) ++ "\n")

checkFormalComponents :: FilePath -> TimingModel -> CountGraph -> LocalCertificate b
                      -> OptimizationWitness -> IO (Either String ())
checkFormalComponents executable model graph certificate witness =
  case encodeFormalComponents model graph certificate witness of
    Left reason -> return (Left reason)
    Right input -> catch (invoke input) failed
  where
    invoke input = do
      (status,output,errors) <- readProcessWithExitCode executable [] input
      let (checks,statistics) = splitAt 5 (lines output)
          work prefix line = case stripPrefix prefix line >>= readMaybe of
            Just (n :: Integer) -> n >= 0
            Nothing -> False
          validStatistics = length statistics == 4 && and
            (zipWith work ["COUNT_VISITS=","CONTROL_VISITS=","COUNT_FLOW_VISITS=","FLOW_EDGE_VISITS="] statistics)
      if status == ExitSuccess && checks ==
           ["LR_PARAMETERS=OK","COUNT=OK","CONTROL_PROGRESS=OK","COUNT_FLOW=OK","FLOW=OK"] && validStatistics
        then do
          putStrLn ("ROCQ LOCAL WORK: " ++ unwords statistics)
          return (Right ())
        else return (Left ("formal component check did not succeed: " ++ output ++ errors))
    failed (err :: SomeException) = return
      (Left ("formal component checker unavailable: " ++ displayException err))
