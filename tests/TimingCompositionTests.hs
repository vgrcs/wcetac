{-# LANGUAGE TemplateHaskell #-}
module TimingCompositionTests (runTimingCompositionTests) where

import Control.Exception (bracket)
import Control.Monad (forM_, unless)
import Data.IORef (readIORef, writeIORef)
import qualified Data.Map.Strict as Map
import qualified Language.Haskell.TH.Syntax as TH
import System.Directory (createDirectory, getTemporaryDirectory, removeFile,
                         removePathForcibly, withCurrentDirectory)
import System.IO (hClose, openTempFile)
import System.Timeout (timeout)

import Analyzer.Analysis (ReductionMode (..), Relations, analysisWithTimingLimit)
import Analyzer.ARM5StagePipeline ()
import Analyzer.Certificate
import Analyzer.PipelineModel (WCET, lrServerOff)
import Analyzer.TimingLP (calculationTimed)
import Arm.CPU
import Arm.Pipeline (simtime)

type Result = (Relations WCET, Relations WCET, Relations WCET, Invs (CPU WCET),
               EdgeCount, EdgeCount, TimingEvidence)

-- Embed the real regression inputs so that the executable also works from a
-- scratch directory, independently of the caller's current directory.
sources :: [(String, String)]
sources = $(do
  let names = ["shared-return-tail", "helper-first"]
      path name = "tests/fixtures/timing/" ++ name ++ ".s"
  mapM_ (TH.qAddDependentFile . path) names
  contents <- TH.runIO (mapM (readFile . path) names)
  TH.lift (zip names contents))

sourceText :: String -> String
sourceText name = maybe (error ("missing embedded timing fixture " ++ name)) id
                        (lookup name sources)

check :: String -> Bool -> IO ()
check label condition = unless condition (fail ("timing composition regression: " ++ label))

bounded :: String -> IO a -> IO a
bounded label action = do
  result <- timeout (20 * 1000000) action
  maybe (fail ("timing composition regression: timed out: " ++ label)) pure result

terminalClock :: Invs (CPU WCET) -> IO Int
terminalClock nodes = case Map.lookup (-1) nodes of
  Nothing -> fail "timing composition regression: missing root-exit evidence"
  Just node -> case value node of
    BottomCPU -> fail "timing composition regression: bottom root-exit evidence"
    cpu -> case Map.lookup (snd (active cpu)) (multi cpu) of
      Nothing -> fail "timing composition regression: missing exit core"
      Just core -> case pipeline core of
        [] -> fail "timing composition regression: empty root-exit history"
        states -> pure (maximum (map simtime states))

analyze :: ReductionMode -> String -> IO Result
analyze mode name = analysisWithTimingLimit 2000 (sourceText name) Nothing mode

-- The fixture has exactly one concrete trace. The helper returns to the loop
-- body's first instruction, which also has two incoming back-edge traversals.
-- Static return-to-minus-one equations lost that extra incoming traversal and
-- forced the caller's entire tail to have zero count. The historical certified
-- LR bound was 135 while the explored terminal clock was 408 (414 reduced).
-- Assert the repaired coverage property rather than retaining that old defect
-- as an expected behavior of the legacy implementation.
expectedOriginal :: EdgeCount
expectedOriginal = Map.fromList $
  [((i,i+1),TopL 1) | i <- [0..4]] ++
  [((5,72),TopL 1), ((6,7),TopL 3), ((7,8),TopL 3),
   ((8,6),TopL 2), ((8,9),TopL 1)] ++
  [((i,i+1),TopL 1) | i <- [9..70]] ++
  [((71,-1),TopL 1)] ++
  [((i,i+1),TopL 1) | i <- [72..77]] ++
  [((78,6),TopL 1)]

expectedReduced :: EdgeCount
expectedReduced = Map.fromList
  [((0,5),TopL 1), ((5,72),TopL 1), ((6,8),TopL 3),
   ((8,6),TopL 2), ((8,9),TopL 1), ((9,71),TopL 1), ((71,-1),TopL 1),
   ((72,78),TopL 1), ((78,6),TopL 1)]

positiveCounts :: EdgeCount -> EdgeCount
positiveCounts = Map.filter ((> 0) . fromEnum)

verifyBound :: String -> Invs (CPU WCET) -> EdgeCount -> TimingEvidence -> IO Double
verifyBound label nodes counts evidence = do
  clock <- terminalClock nodes
  solutions <- calculationTimed counts evidence Supplier Nothing
  (bound,primal,dual) <- case solutions of
    [(True,w,p,d)] -> pure (w,p,d)
    _ -> fail ("timing composition regression: supplier did not certify " ++ label)
  -- Both fixtures use the loader's zero initial clock. This checks coverage
  -- of the analyzer's complete simulated execution, not measured hardware.
  check (label ++ ": certified LP bound omits elapsed simulator cycles")
    (not (isNaN bound || isInfinite bound) && toRational bound >= toRational clock)
  validated <- calculationTimed counts evidence Consumer (Just (bound,primal,dual))
  check (label ++ ": exact LP checker rejected the generated witness")
    (case validated of [(True,_,_,_)] -> True; _ -> False)
  putStrLn ("Timing composition witness: " ++ label ++ ", clock=" ++ show clock ++
            ", certified bound=" ++ show bound)
  pure bound

checkSharedReturn :: String -> ReductionMode -> IO ()
checkSharedReturn arbiter mode = bounded "shared return and caller tail" $ do
  (_,_,_,nodes,original,counts,evidence) <- analyze mode "shared-return-tail"
  let expected = case mode of NotReduced -> expectedOriginal; Reduced -> expectedReduced
      tailPair = case mode of NotReduced -> (70,71); Reduced -> (9,71)
      label = "shared return, " ++ arbiter ++ ", " ++ show mode
  check (label ++ ": original trace counts changed")
    (positiveCounts original == expectedOriginal)
  check (label ++ ": mapped trace counts omit a return or tail occurrence")
    (positiveCounts counts == expected)
  check (label ++ ": actual entry was not retained") (timingEntry evidence == 0)
  check (label ++ ": ledger/capacity keys disagree")
    (Map.keys (transferCosts evidence) == Map.keys counts)
  forM_ [(78,6),tailPair] $ \pair -> do
    check (label ++ ": actual transfer has zero count: " ++ show pair)
      (Map.lookup pair counts == Just (TopL 1))
    check (label ++ ": actual transfer has no positive charge: " ++ show pair)
      (maybe False (> 0) (Map.lookup pair (transferCosts evidence)))
  _ <- verifyBound label nodes counts evidence
  pure ()

checkHelperFirst :: String -> ReductionMode -> IO ()
checkHelperFirst arbiter mode = bounded "helper preceding main" $ do
  (_,_,_,nodes,original,counts,evidence) <- analyze mode "helper-first"
  let label = "helper first, " ++ arbiter ++ ", " ++ show mode
  check (label ++ ": the actual main entry was replaced by the smallest address")
    (timingEntry evidence == 15)
  check (label ++ ": first static instruction must execute twice")
    (Map.lookup (0,1) original == Just (TopL 2))
  check (label ++ ": actual main entry must execute once")
    (Map.lookup (15,16) original == Just (TopL 1))
  check (label ++ ": calls lost their distinct return destinations")
    (Map.lookup (14,21) original == Just (TopL 1) &&
     Map.lookup (14,22) original == Just (TopL 1))
  _ <- verifyBound label nodes counts evidence
  pure ()

runTimingCompositionTests :: IO ()
runTimingCompositionTests = bracket temporary removePathForcibly $ \directory ->
  withCurrentDirectory directory $
    bracket (readIORef lrServerOff) (writeIORef lrServerOff) $ \_ -> do
      forM_ [(False,"LR"),(True,"TDM")] $ \(tdm,label) -> do
        writeIORef lrServerOff tdm
        forM_ [NotReduced,Reduced] $ \mode -> do
          checkSharedReturn label mode
          checkHelperFirst label mode
      putStrLn "Timing composition checks passed (dynamic returns, caller tails, nonzero entry, LP coverage and exact witness checks)."
  where
    temporary = do
      base <- getTemporaryDirectory
      (path,handle) <- openTempFile base "wcetac-timing-composition"
      hClose handle
      removeFile path
      createDirectory path
      pure path
