-----------------------------------------------------------------------------
--
-- Module      :  Analyzer.Analysis
-- Copyright   :  None
-- License     :  BSD3
--
-- Maintainer  :  Vitor Rodrigues
-- Stability   :
-- Portability :
--
-- |
--
-----------------------------------------------------------------------------
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeSynonymInstances #-}
{-# LANGUAGE NamedFieldPuns #-}
module Analyzer.Analysis ( analysis, analysisWithLimit, analysisWithTimingLimit,
                           prepareAnalysis,
                           ReductionMode (..), transformACC, defaultCFG, defaultCFGBounded,
                           Relations

) where

-----------------------------------------------------------------------------
-- Standard libraries.
-----------------------------------------------------------------------------
import Data.Binary (Binary)
import qualified Data.Map as Map
import Data.List
import Data.Word
import Control.Monad
import Control.DeepSeq
import Control.Monad.State hiding (put)
import Control.Monad.Reader hiding (lift,join)
import Control.Monad.Writer hiding (lift,join)

-----------------------------------------------------------------------------
-- Local libraries.
-----------------------------------------------------------------------------
import Arm.CPU
import Arm.Loader
import Arm.Program
import Arm.Register (getReg)
import Arm.RegisterName (RegisterName(R15))
import Arm.Instruction
import Arm.Assembler
import Arm.Pipeline hiding (infeasible)
import Analyzer.Label
import Analyzer.ARM5StagePipeline (unsupportedSwi)
import Analyzer.Lattice
import Analyzer.Certificate
import Analyzer.Semantics hiding (infeasible)
import Analyzer.RelationalAbs
import Analyzer.Compiler
import Analyzer.Threads
import Analyzer.IR
import Analyzer.PipelineModel
import Analyzer.MOP hiding (insideLoop)
import Analyzer.GraphMLBackend
import Analyzer.Frontier (exploreWithTiming, defaultFlowBudget)
import Analyzer.ValueAbstraction (Value(RegVal,StdVal))


data ReductionMode = NotReduced | Reduced deriving (Show, Eq)



initialize
  :: (Show a,  Cost a, Ord a) => (CPU a)
  -> Integer
  -> Integer
  -> Invs (CPU a)

initialize cpu point size
  =  let size' = if point == 0 then size + 1 else size
         empty = replicate (1+fromInteger size')
                     (Node { value = bottom, stableFixpoint = False,
                             stableValue = [], insideLoop = No,
                             contexts = [], redirect = Nothing, stableLoop = False,
                             infeasibleNode = False })

         points = [-1] ++ [point ..size]
         cert = Map.fromList $ zip points empty
         start = Node { value = cpu, stableFixpoint = False,
                        stableValue = [], insideLoop = No,
                        contexts = [], redirect = Nothing, stableLoop = False,
                        infeasibleNode = False }
     in Map.insert point start cert

resetCert :: CPU a -> Integer -> Invs (CPU a) -> Invs (CPU a)
resetCert cpu point acc
  = let acc_ = Map.map (\node -> node { contexts = [] } ) acc
        start = acc Map.! point
        start_ = start { value = cpu, contexts = [] }
    in Map.insert point start_ acc_

analysis
  :: (Show a, Cost a, Ord a, Binary a, FiveStagePipeline a, Show (Node (CPU a)), Show (Core a)) => String
  -> Maybe (Cert (CPU a))
  -> ReductionMode
  -> IO (Relations a, Relations a, Relations a, Invs (CPU a), EdgeCount, EdgeCount)

analysis = analysisWithLimit defaultFlowBudget

-- | Complete exploration is required in both reduction passes. The limit is
-- a resource cap, not an execution bound; exhaustion raises Unknown.
analysisWithLimit
  :: (Show a, Cost a, Ord a, Binary a, FiveStagePipeline a, Show (Node (CPU a)), Show (Core a))
  => Int -> String -> Maybe (Cert (CPU a)) -> ReductionMode
  -> IO (Relations a, Relations a, Relations a, Invs (CPU a), EdgeCount, EdgeCount)
analysisWithLimit limit str cert mode = do
  (r, linear, rel, acc, original, counts, _) <- analysisWithTimingLimit limit str cert mode
  return (r, linear, rel, acc, original, counts)

-- | Explicit transfer costs travel with the very frontier that generated the
-- dynamic execution counts. The legacy six-component API remains available
-- for diagnostics, but certificate generation uses this evidence as well.
analysisWithTimingLimit
  :: (Show a, Cost a, Ord a, Binary a, FiveStagePipeline a, Show (Node (CPU a)), Show (Core a))
  => Int -> String -> Maybe (Cert (CPU a)) -> ReductionMode
  -> IO (Relations a, Relations a, Relations a, Invs (CPU a), EdgeCount, EdgeCount, TimingEvidence)
analysisWithTimingLimit limit str cert mode
  = do case cert of
         Nothing -> return ()
         Just _ -> ioError (userError "LOOP BOUND UNKNOWN: legacy one-pass consumption is unsupported; use reference replay")
       (cpu, rel) <- prepareAnalysis str
       accAnalysis limit cpu cert rel mode

-- | Parse/load and construct the program relations without executing an
-- analysis. Both certificate generation and local checking use this boundary.
prepareAnalysis
  :: (Show a, Cost a, Ord a, FiveStagePipeline a, Show (Core a))
  => String -> IO (CPU a, Relations a)
prepareAnalysis str = do
       progOrError <- asmString str
       let (lTab, program)  = case progOrError of
                                   Left parsed -> parsed
                                   Right err -> error ("Parser: " ++ show err)
       -- A software interrupt requires an exception-handler contract, even
       -- if a supplied invariant would make its path appear unreachable.
       forM_ (instructions program) $ \instruction -> case instruction of
         Swi _ -> unsupportedSwi
         _ -> return ()
       cpu <- loadProgram program bottom

       let instrs = instructions program
           s = initial
           s' = initial

       let emptyRelation = Rel (s', Exec Nop, s)
           lTab' = filter (\(s, (w, t)) -> case t of {Code -> True; _ -> False} ) lTab
           lTab'' = map (\(s,(w,t)) -> (s,w)) lTab'
           trace = initial { table = lTab'' }

       (TransSys rel, st )
         <- runStateT  (abstractProgram instrs ((toInteger.length) instrs) (TransSys [emptyRelation]))
                       trace
       either (ioError . userError) return (validateProgramRelations program rel)
       return (cpu, rel)



defaultCFG
  :: (Cost a, Show a, Ord a) =>
     Maybe (Cert (CPU a))
     -> CPU a
     -> Relations a
     -> IO (Label, Invs (CPU a), EdgeCount, CFG (St (CPU a)), St (CPU a), Relations a, Integer)

defaultCFG = defaultCFGWithFuel (Just 10000)

-- | Bound frontend expansion independently of execution and fixed-point
-- budgets. Exhaustion means that no complete CFG was admitted; no partial
-- graph, invariant or traversal bound is returned to the local checker.
defaultCFGBounded
  :: (Cost a, Show a, Ord a) =>
     Int -> Maybe (Cert (CPU a)) -> CPU a -> Relations a
     -> IO (Label, Invs (CPU a), EdgeCount, CFG (St (CPU a)), St (CPU a), Relations a, Integer)
defaultCFGBounded limit = defaultCFGWithFuel (Just limit)

defaultCFGWithFuel
  :: (Cost a, Show a, Ord a) =>
     Maybe Int -> Maybe (Cert (CPU a)) -> CPU a -> Relations a
     -> IO (Label, Invs (CPU a), EdgeCount, CFG (St (CPU a)), St (CPU a), Relations a, Integer)
defaultCFGWithFuel fuel fix cpu rel
  = do
    when (maybe False (<= 0) fuel) $ ioError (userError
      "CONTROL FLOW UNKNOWN: CFG construction budget must be positive")
    -- The loader's entry PC and the CFG entry denote the same occurrence.
    -- Guessing a procedure prologue (or falling back to the first relation)
    -- can start a different function when main is not first in the image.
    entry <- case cpu of
      BottomCPU -> ioError (userError "SOURCE CFG UNKNOWN: absent initial machine")
      _ -> case Map.lookup (snd (active cpu)) (multi cpu) of
        Nothing -> ioError (userError "SOURCE CFG UNKNOWN: absent initial core")
        Just core -> case getReg (registers core) R15 of
          StdVal address | address `mod` 4 == 0 -> return (toInteger address `div` 4)
          RegVal (lo,hi) | lo == hi && lo `mod` 4 == 0 -> return (toInteger lo `div` 4)
          _ -> ioError (userError "SOURCE CFG UNKNOWN: initial PC is not an instruction address")
    startLabel <- case [source r | r <- rel, ppoint (source r) == entry] of
      first:_ -> return first
      [] -> ioError (userError "SOURCE CFG UNKNOWN: initial PC has no source occurrence")
    let size = maximum (map (ppoint . source) rel)

        (invsS, iterationsS, edgesS)
            = case  fix of
              Nothing -> (initialize cpu (ppoint startLabel) size, bottom, bottom)
              Just c -> (invariants c, iterations c, edgeCount c)

        initialSt = St { labelSt = startLabel, invs = invsS, edges = edgesS, activeSt = (0,0) }

    cfg <- runStateT (mop EmptyGraph)
           initial { relational = rel, startLabel = startLabel, noConc = True,
                     debug = False, expansionFuel = fuel }
    let cfg' = (normalize . fst) cfg
    let rel'' =  toList cfg'
    either (ioError . userError) return (validateCFGRelations rel startLabel cfg')
    return (startLabel, invsS, iterationsS, cfg', initialSt, rel'', size)


type Relations a = [Rel (St (CPU a))]

accAnalysis
  :: (Show a, Cost a, Ord a, Binary a, FiveStagePipeline a, Show (Node (CPU a)), Show (Core a))
  => Int -> CPU a -> Maybe (Cert (CPU a)) -> Relations a -> ReductionMode
  -> IO (Relations a, Relations a, Relations a, Invs (CPU a), EdgeCount, EdgeCount, TimingEvidence)
accAnalysis limit cpu fix rel mode = do
  (_, _, _, cfg, initialSt, original, _) <- defaultCFG fix cpu rel
  (first, firstTiming) <- exploreWithTiming limit cfg initialSt
  case mode of
    NotReduced -> do
      -- Retain graph visualization, without evaluating the legacy iterator.
      ((_, logs), _) <- runStateT
        (runWriterT (runReaderT (generator Supplier return cfg) Nothing)) initial
      processGraphML logs
      return (original, original, original, invs first, edges first, edges first, firstTiming)
    Reduced -> do
      reduced <- evalStateT (transform cfg)
        (TransformState { count = edges first, traceT = False })
      either (ioError . userError) return
        (validateCFGRelations rel (labelSt initialSt) reduced)
      (second, secondTiming) <- exploreWithTiming limit reduced initialSt
      let relations = sort (toList reduced)
      return (original, relations, relations, invs second, edges first, edges second, secondTiming)


transformACC
  :: (Show a)
  =>  CFG a -> CFG a

transformACC (Rec (Leaf b) graph)
  = EmptyGraph

transformACC (Seq graphA graphB)
  = Seq (transformACC graphA) (transformACC graphB)

transformACC a
  = a
