module Main where
import qualified Data.Map as M
import Analyzer.Analysis
import Analyzer.Semantics
import Analyzer.Certificate
import Analyzer.Label
import Analyzer.PipelineModel
import Analyzer.ARM5StagePipeline ()
import Arm.CPU
main :: IO ()
main = do
 sourceText <- readFile "/tmp/wcetac-helper-first.s"
 (_,_,relations,_,_,counts) <- analysisWithLimit 2000 sourceText Nothing NotReduced :: IO (Relations WCET,Relations WCET,Relations WCET,Invs (CPU WCET),EdgeCount,EdgeCount)
 let first=head relations
 print (ppoint (source first),ppoint (sink first),procName(parent(source first)))
 print (M.lookup (ppoint(source first),ppoint(sink first)) counts)
 print [(ppoint(source r),ppoint(sink r),M.lookup (ppoint(source r),ppoint(sink r)) counts) | r<-relations, root(source r)]
