import Control.Monad
import Control.Monad.State (evalStateT)
import qualified Analyzer.Semantics as Semantics
import Analyzer.Serializer (sameEvidence)
import Data.IORef
import qualified Data.Array as Array
import qualified Data.Map.Strict as Map
import qualified Data.Sequence as Seq
import qualified Data.Vec as Vec
import Data.List (subsequences, sort, intersect)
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

slotInfo p = let Coord v=coords p in [(x,o)|x<-Vec.toList v,Just o<-[taskOccurrence (pipelineTask (task x))]]
issuedEvents n before after = [("I",fromInteger (occurrenceSerial o),n,if stage x==FI then 1 else 0)| (x,o)<-slotInfo after,occurrenceSerial o>=nextIssue before]
decodeEvents n before after = [("D",fromInteger (occurrenceSerial o),n,0)|(x,o)<-slotInfo after,stage x==EX,Decoded _ _<-[task x],not (any (\(y,p)->p==o&&stage y==EX) (slotInfo before))]
writeEvents n before after = [("W",fromInteger (occurrenceSerial o),n,0)|(x,o)<-slotInfo after,stage x==WB,Done _<-[task x],not (any (\(y,p)->p==o&&stage y==WB) (slotInfo before))]
traceProgram instrs cpu0 = go 0 0 cpu0 []
 where
 go n idx cpu events
  | idx>=6 = pure (n,cpu,events)
  | otherwise=do
    let instr=instrs!!idx
        p=importResources cpu (endpoint cpu)
    o<-selectOccurrence (fromIntegral (4*idx)) instr p
    let selected=p {targets=(o,fromIntegral (4*(idx+1))):filter ((/=o).fst) (targets p)}
    complete n idx cpu events o selected
 complete n idx cpu events occurrence before = do
   [after]<-stepAlternatives (NodeL (Identifier (toInteger idx+1) (Proc 1 "main" "main") Nothing)) occurrence (instrs!!idx) before
   let events'=events++issuedEvents n before after++decodeEvents n before after++writeEvents n before after
   done<-isDone occurrence after
   case done of
    Nothing->complete (n+1) idx cpu events' occurrence after
    Just task->do
      nextCPU<-evalStateT (Semantics.update (task,[keep after])) (SimContext (relation [instrs!!idx]) [instrs!!idx] cpu)
      go (n+1) (idx+1) nextCPU events'
prediction instrs events = foldl advance [] [0..7]
 where
  advance prior i = let h=head [h|(tag,j,_,h)<-events,tag=="I",j==i]
                        earlier stage j = let (_,a,b,c)=prior!!j in case stage of "I"->a;"D"->b;"W"->c
                        issue=maximum (0:[earlier "I" (i-1)+1|i>0]++[earlier "W" (i-3)+1|i>=3])
                        deps=[j|j<-[0..i-1],not (null (operators (instrs!!i) `intersect` operators (instrs!!j)))]
                        decode=maximum ([issue+1+h]++[earlier "D" (i-1)+1|i>0]++[earlier "W" j+1|j<-deps])
                    in prior++[(i,issue,decode,decode+2)]
main = forM_ patterns $ \(name,body)->do
 parsed<-asmString (unlines ([".text",".global main",".type main, %function","main:"]++body++[".size main, .-main"]))
 (_,program)<-either pure (fail . show) parsed
 initial<-loadProgram program bottom :: IO (CPU WCET)
 forM_ [False,True] $ \tdm -> do
  writeIORef lrServerOff tdm
  rows<-forM (subsequences [0,1,2,3]) $ \subset -> do
   let input=withCache (subset++[4..7]) initial
       instrs=instructions program
   (rounds,live,events)<-traceProgram instrs input
   [ordinary]<-simulateAlternatives (relation (take 6 instrs)) [input]
   let predicted=prediction instrs events
       failed=[(tag,i,n,expected)|(tag,i,n,_)<-events,let (_,a,b,c)=predicted!!i,let expected=case tag of "I"->a;"D"->b;"W"->c,n/=expected]
       misses=sum [h|(tag,_,_,h)<-events,tag=="I"]
       transport=sameEvidence live (executionLive ordinary)
       clockLaw=tdm||simtime (endpoint live)==rounds+2*misses
   unless (null failed&&transport&&clockLaw) $ print ("FAIL",name,tdm,subset,failed,transport,clockLaw,rounds,misses,simtime (endpoint live))
   pure (subset,events,predicted,rounds,misses,simtime (endpoint live))
  print ("COMPLETE",name,tdm,"cases",length rows)
  print ("sample",head rows)
