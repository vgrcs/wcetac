{-# LANGUAGE FlexibleContexts #-}
import qualified Data.Map as M
import Data.List (nub,sort)
import Control.Monad
import System.Environment
import Analyzer.Analysis
import Analyzer.Certificate
import Analyzer.PipelineModel
import Analyzer.ARM5StagePipeline ()
import Analyzer.ILP
import Analyzer.Semantics
import Analyzer.Label
import Arm.CPU
import Arm.Pipeline
main = do
 [path,modeS] <- getArgs
 sourceText <- readFile path
 let mode = if modeS == "r" then Reduced else NotReduced
 (_,_,rels,nodes,_,counts) <- analysisWithLimit 10000 sourceText Nothing mode :: IO (Relations WCET,Relations WCET,Relations WCET,Invs (CPU WCET),EdgeCount,EdgeCount)
 props <- M.traverseWithKey convert nodes
 let (rdts,exits) = processCallingContexts props
     staticCounts = pairsToEdges counts rels
     n k = fromEnum (staticCounts M.! toInteger k)
     points = sort (nub [-1 | True] ++ nub [ppoint l | r <- rels,l <- [sourceLabel r,sink r]])
     sourceLabel = Analyzer.Semantics.source
 putStrLn "RELATIONS (index,source,sink,count,expr)"
 forM_ (zip [0::Int ..] rels) $ \(k,r) -> print (k,ppoint (sourceLabel r),ppoint(sink r),n k,show(expr r))
 putStrLn "DYNAMIC COUNTS"
 print (M.toList counts)
 putStrLn "STATIC FLOW MISMATCHES"
 forM_ (nub points) $ \p -> do
  let incoming = [k | (k,r)<-zip [0::Int ..] rels,ppoint(sink r)==p, p /= -1 || procName(parent(sink r))=="main"]
      outgoing = [k | (k,r)<-zip [0::Int ..] rels,ppoint(sourceLabel r)==p]
      ic = sum(map n incoming)
      oc = sum(map n outgoing)
  when (not(null incoming) && not(null outgoing) && ic/=oc) $ print(p,ic,oc)
 putStrLn "PROPS (node,(pc,syntax,cycles,connections))"
 forM_ (M.toList props) $ \(at,ps)-> unless(null ps) $ print(at,[(pc p,show(syntax p),relative(prop p),connections p)|p<-ps])
 putStrLn "REDIRECTS"
 print rdts
 putStrLn "COEFFICIENTS"
 mapM_ (maxCountAt rels props exits rdts >=> print) (nub points)
 putStrLn "LP SOLUTION"
 solved <- calculation rels props staticCounts mode Supplier Nothing
 print [(ok,w) | (ok,w,_,_) <- solved]
 putStrLn "EXIT CLOCKS"
 forM_ (M.toList nodes) $ \(at,node)-> when (at == -1) $ case value node of
  BottomCPU -> pure()
  cpu -> print [simtime p | p <- pipeline (multi cpu M.! snd(active cpu))]
