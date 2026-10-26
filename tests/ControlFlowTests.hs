module ControlFlowTests (runControlFlowTests) where

import Control.Exception (SomeException, bracket, displayException, try)
import Control.Monad (forM_, unless)
import Data.List (isInfixOf)
import qualified Data.Map as Map
import System.Directory (createDirectory, getTemporaryDirectory, removeFile,
                         removePathForcibly, withCurrentDirectory)
import System.IO (hClose, openBinaryTempFile)
import System.Timeout (timeout)
import Analyzer.Analysis
import Analyzer.ARM5StagePipeline ()
import Analyzer.Certificate
import Analyzer.ILP (convert)
import Analyzer.Label
import Analyzer.PipelineModel (WCET)
import Arm.CPU

type Result = (Relations WCET,Relations WCET,Relations WCET,Invs (CPU WCET),EdgeCount,EdgeCount)

source :: [String] -> String
source body = unlines $
  ["\t.text","\t.align 2","\t.global main","\t.type main, %function","main:",
   "\tmov ip, sp","\tstmfd sp!, {fp, ip, lr, pc}",
   "\tsub fp, ip, #4","\tsub sp, sp, #4"] ++ map ('\t':) body ++
  ["\tsub sp, fp, #12","\tldmfd sp, {fp, sp, pc}","\t.size main, .-main"]

check :: String -> Bool -> IO ()
check description condition = unless condition (fail description)

analyze :: ReductionMode -> String -> IO Result
analyze mode input = do
  result <- timeout 10000000 (analysisWithLimit 2000 input Nothing mode)
  maybe (fail "control-flow analysis timed out") pure result

runControlFlowTests :: IO ()
runControlFlowTests = bracket temporary removePathForcibly $ \directory ->
  withCurrentDirectory directory $ do
    forM_ [NotReduced,Reduced] $ \mode -> do
      -- Data-only LDM must continue to the following instructions. The old
      -- frontend classified every LDMFD as a procedure return.
      (_,_,_,nodes,counts,_) <- analyze mode (source
        ["mov r0, #7","str r0, [sp]","ldmfd sp, {r0}","mov r0, #0"])
      let expected = Map.fromList ([((i,i+1),TopL 1) | i <- [0..8]] ++ [((9,-1),TopL 1)])
      check "data-only LDM truncated the concrete instruction trace"
        (Map.filter (/= TopL 0) counts == expected)

      -- A syntactic root-return edge cannot turn a corrupted saved return
      -- address into the expected root sentinel.
      invalid <- try (analyze mode (source ["mov r0, #4","str r0, [fp, #-4]"]))
        :: IO (Either SomeException Result)
      check "a mismatched computed return target was accepted"
        (case invalid of Left err -> "CONTROL FLOW UNKNOWN" `isInfixOf` displayException err; _ -> False)

      -- Every return redirect must survive extraction into LP timing evidence.
      let contexts = [NodeL (Identifier p (Proc 1 "main" "main") Nothing) | p <- [11,23]]
      converted <- mapM (\(point,node) -> convert point node {redirect=Just contexts}) (Map.toList nodes)
      let properties = concat converted
      check "redirect test has no completion evidence" (not (null properties))
      check "timing extraction discarded a possible return context"
        (all ((== Just contexts) . connections) properties)
    putStrLn "Control-flow checks passed (data LDM, actual return target, complete redirects)."
  where
    temporary = do
      base <- getTemporaryDirectory
      (path,handle) <- openBinaryTempFile base "wcetac-control-flow"
      hClose handle
      removeFile path
      createDirectory path
      pure path
