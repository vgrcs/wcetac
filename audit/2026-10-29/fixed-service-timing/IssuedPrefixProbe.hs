import Control.Monad
import Data.IORef
import qualified Data.Array as Array
import qualified Data.Map.Strict as Map
import qualified Data.Sequence as Seq
import qualified Data.Vec as Vec
import Data.List (subsequences, sort)
import Data.Maybe (catMaybes)
import Analyzer.ARM5StagePipeline ()
import Analyzer.Interpreter
import Analyzer.Label
import Analyzer.Lattice (Lattice(bottom))
import Analyzer.LRU (L1Box(..))
import Analyzer.PipelineModel
import Analyzer.Semantics
import Arm.Assembler
import Arm.CPU
import Arm.Instruction
import Arm.Loader
import Arm.Memory (Memory(..))
import Arm.Pipeline
import Arm.Program (instructions)

core cpu = multi cpu Map.! snd (active cpu)
endpoint cpu = head (pipeline (core cpu))
relation instrs = Rel (at (toInteger (length instrs)), foldr1 (\(Exec i) rest -> Cons i rest) (map Exec instrs), at 0)
 where at p = St (NodeL (Identifier p (Proc 1 "main" "main") Nothing)) Map.empty Map.empty (0,0)
withCache guaranteed cpu = cpu {multi = Map.adjust change (snd (active cpu)) (multi cpu)}
 where change c = let m=instrMem c
                      entries=Seq.fromList [[(address,must m Array.! address) | address<-guaranteed,fromIntegral address==age] | age<-[0..1023::Int]]
                  in c {instrMem=m {mustL1=L1Box entries}}
signature p = let Coord v=coords p in (nextIssue p,sort [(occurrenceSerial o,occurrenceAddress o)|x<-Vec.toList v,Just o<-[taskOccurrence (pipelineTask (task x))]])
patterns =
 [ ("independent",["mov r"++show r++", #1"|r<-[0..7]])
 , ("chain","mov r0, #1":["add r"++show r++", r"++show (r-1)++", #1"|r<-[1..7]])
 , ("same-destination",replicate 8 "mov r0, #1")
 , ("alternating-dependency",["mov r0, #1","mov r1, #2","add r2, r0, r1","mov r3, #3","add r4, r2, r3","mov r5, #4","add r6, r4, r5","mov r7, #5"])
 ]
main = forM_ patterns $ \(name,body)->do
 parsed<-asmString (unlines ([".text",".global main",".type main, %function","main:"]++body++[".size main, .-main"]))
 (_,program)<-either pure (fail . show) parsed
 initial<-loadProgram program bottom :: IO (CPU WCET)
 forM_ [False,True] $ \tdm -> do
  writeIORef lrServerOff tdm
  rows<-forM (subsequences [0,1,2,3]) $ \subset -> do
   [r]<-simulateAlternatives (relation (take 6 (instructions program))) [withCache (subset++[4..7]) initial]
   let snapshots=pipelineSnapshots (executionHistory r)
   pure (subset,map simtime snapshots,map signature snapshots,executionCharge r)
  let expected=[(i+3,[(j,fromIntegral (4*j))|j<-[i..i+2]])|i<-[0..5]]
      bad=[row | row@(_,_,sigs,_)<-rows,sigs/=expected]
  print (name,tdm,"tested",length rows,"expected",expected,"mismatches",length bad)
  mapM_ print bad
  print ("sample-cold",head rows)
  print ("sample-warm",last rows)
