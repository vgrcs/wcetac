{-# LANGUAGE FlexibleContexts #-}
module Main where
import qualified Data.Map as M
import qualified Data.Array as A
import System.Environment
import Analyzer.Analysis
import Analyzer.Certificate
import Analyzer.ValueAbstraction
import Analyzer.PipelineModel
import Analyzer.ARM5StagePipeline ()
import Arm.CPU
import Arm.Register
import Arm.RegisterName
import Arm.Pipeline
import Analyzer.Semantics
import Analyzer.Label
main = do
 [path] <- getArgs
 source <- readFile path
 (_,_,rels,nodes,original,counts) <- analysis source Nothing NotReduced :: IO (Relations WCET,Relations WCET,Relations WCET,Invs (CPU WCET),EdgeCount,EdgeCount)
 putStrLn "relations"
 mapM_ print rels
 putStrLn "counts"
 mapM_ print (M.toList counts)
 putStrLn "nodes (label,loopStable,fixStable,dataStable,infeasible; registers; branch-back)"
 mapM_ showNode (M.toList nodes)
showNode (point,node) = do
 print (point,stableLoop node,stableFixpoint node,stableValue node,infeasibleNode node)
 case value node of
  BottomCPU -> putStrLn "bottom"
  cpu -> do
   let core = multi cpu M.! snd (active cpu)
       regs@(Registers arr) = registers core
   print [(r,v) | (r,v) <- A.assocs arr, r /= CPSR, v /= Bottom]
   case getReg regs CPSR of
    CtrVal ctrl -> print ("branch-back",getControlB (control ctrl),back ctrl)
    _ -> pure ()
