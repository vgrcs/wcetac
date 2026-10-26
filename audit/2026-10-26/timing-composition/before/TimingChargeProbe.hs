module Main where
import Control.Monad (forM_)
import qualified Data.Map as M
import qualified Data.Vec as V
import Data.IORef (writeIORef)
import Analyzer.ARM5StagePipeline ()
import Analyzer.Analysis
import Analyzer.Certificate
import Analyzer.Interpreter
import Analyzer.ILP
import Analyzer.Label
import Analyzer.Lattice
import Analyzer.PipelineModel
import Analyzer.Semantics hiding(source)
import Arm.Assembler
import Arm.CPU
import Arm.Instruction
import Arm.Loader
import Arm.Operand (Operand(Reg,Con))
import Arm.Pipeline
import Arm.Program
import Arm.RegisterName

source :: String
source = unlines ["\t.text","\t.align 2","\t.global main","\t.type main, %function","main:",
  "\tmov r0, #1","\tmov r2, #2","\tmov r3, #3","\tmov r4, #4","\t.size main, .-main"]

completeSource :: String
completeSource = unlines ["\t.text","\t.align 2","\t.global main","\t.type main, %function","main:",
  "\tmov ip, sp","\tstmfd sp!, {fp, ip, lr, pc}","\tsub fp, ip, #4","\tsub sp, sp, #4",
  "\tmov r0, #3","\tsub r0, r0, #1","\tsub sp, fp, #12","\tldmfd sp, {fp, sp, pc}","\t.size main, .-main"]

label n = NodeL (Identifier n (Proc 1 "main" "main") Nothing)
bare n = St (label n) M.empty M.empty (0,0) :: St (CPU WCET)
rel n i = Rel (bare (n+1),Exec i,bare n)
activeCore c = multi c M.! snd (active c)
live c = case pipeline (activeCore c) of [p] -> p; _ -> error "not singleton"
finished p = let Coord slots=coords p in
  [(taskInstr task,relative (property s),arrival (property s),finish (property s))
  | s <- V.toList slots,Done task <- [task s]]
summary p = let Coord slots=coords p in
  (simtime p,[(show (stage s),showTask (task s),relative (property s),arrival (property s),finish (property s)) | s<-V.toList slots])
showTask t = case t of
  Ready _ -> "Ready"
  Fetched task _ -> "Fetched "++show(taskInstr task)
  Decoded task _ -> "Decoded "++show(taskInstr task)
  Stalled r task _ -> "Stalled "++show r++" "++show(taskInstr task)
  Executed task _ -> "Executed "++show(taskInstr task)
  Done task -> "Done "++show(taskInstr task)
trace instruction count p = do
  print (summary p)
  if count==20 then error "trace exceeded 20 steps" else do
    next <- step (label 1) instruction p
    done <- isDone instruction next
    case done of Nothing -> trace instruction (count+1) next; Just _ -> print (summary next)

main :: IO ()
main = do
  writeIORef lrServerOff False
  parsed <- asmString source
  (_,program) <- either pure (fail.show) parsed
  initialCPU <- loadProgram program bottom :: IO (CPU WCET)
  let instruction=Mov(Reg R0)(Con 1)
  putStrLn "Default-loaded cold entry; first instruction cycle trace (time, stage, instruction, charge, arrival, finish):"
  trace instruction 0 ((live initialCPU){targets=[(instruction,4)]})
  first <- simulateAlternatives (rel 0 instruction) [initialCPU]
  let firstCPU=executionLive(head first)
  putStrLn ("FIRST: input="++show(simtime(live initialCPU))++" output="++show(simtime(live firstCPU))++" retired="++show(finished(live firstCPU)))
  second <- simulateAlternatives (rel 1 (Mov(Reg R2)(Con 2))) [firstCPU]
  let secondCPU=executionLive(head second)
  putStrLn ("SECOND: input="++show(simtime(live firstCPU))++" output="++show(simtime(live secondCPU))++" retired="++show(finished(live secondCPU)))
  let replacement i = if i==instruction then Printf(Con 100) else i
  summaryCPU <- loadProgram program{instructions=map replacement(instructions program)} bottom :: IO (CPU WCET)
  summarized <- simulateAlternatives (rel 0 (Printf(Con 100))) [summaryCPU]
  let summaryEnd=live(executionLive(head summarized))
  putStrLn ("SUMMARY: direct encoded Printf100 input="++show(simtime(live summaryCPU))++" output="++show(simtime summaryEnd)++" retired="++show(finished summaryEnd))
  let sourcePrintf=unlines[if line=="\tmov r0, #1" then "\tbl printf" else line | line<-lines source]
  parsedPrintf <- asmString sourcePrintf
  (_,programPrintf) <- either pure (fail.show) parsedPrintf
  initialPrintf <- loadProgram programPrintf bottom :: IO(CPU WCET)
  printfResult <- simulateAlternatives (rel 0 (Printf(Con 10))) [initialPrintf]
  let printfEnd=live(executionLive(head printfResult))
  putStrLn ("SUMMARY: parsed bl_printf input="++show(simtime(live initialPrintf))++" output="++show(simtime printfEnd)++" retired="++show(finished printfEnd))
  forM_ [False,True] $ \tdm -> do
    writeIORef lrServerOff tdm
    forM_ [NotReduced,Reduced] $ \mode -> do
      (_,_,relations,nodes,_,counts) <- analysisWithLimit 2000 completeSource Nothing mode :: IO(Relations WCET,Relations WCET,Relations WCET,Invs(CPU WCET),EdgeCount,EdgeCount)
      times <- M.traverseWithKey convert nodes
      estimates <- calculation relations times (pairsToEdges counts relations) mode Supplier Nothing
      let endpoints=pipeline(activeCore(value(nodes M.! (-1))))
      putStrLn ("COMPLETE: arbiter="++show tdm++" mode="++show mode++" finalClock="++show(maximum(map simtime endpoints))++" oldLP="++show[bound | (_,bound,_,_)<-estimates])
