import Control.Monad
import Data.IORef
import qualified Data.Array as Array
import qualified Data.Map.Strict as Map
import qualified Data.Sequence as Seq
import qualified Data.Vec as Vec
import Data.List (subsequences, isSubsequenceOf)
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
withCache guaranteed clock cpu = cpu {multi = Map.adjust change (snd (active cpu)) (multi cpu)}
 where change c = let m=instrMem c
                      entries=Seq.fromList [[(address,must m Array.! address) | address<-guaranteed,fromIntegral address==age] | age<-[0..1023::Int]]
                  in c {instrMem=m {mustL1=L1Box entries},pipeline=[(endpoint cpu){simtime=clock}]}
cost p = let Coord v=coords p in sum [relative (property x) | x<-Vec.toList v,stage x==WB]
main = do
 parsed<-asmString (unlines [".text",".global main",".type main, %function","main:","mov r0, #1","mov r1, #1","mov r2, #1","mov r3, #1",".size main, .-main"])
 (_,program)<-either pure (fail . show) parsed
 initial<-loadProgram program bottom :: IO (CPU WCET)
 forM_ [False,True] $ \tdm -> do
  writeIORef lrServerOff tdm
  forM_ [0,1] $ \clock -> do
   rows<-forM (subsequences [0,1,2,3]) $ \subset -> do
    [r]<-simulateAlternatives (relation (instructions program)) [withCache subset clock initial]
    let snapshots=pipelineSnapshots (executionHistory r)
    pure (subset,map simtime snapshots,map cost snapshots,executionCharge r)
   print ("mode",tdm,"start",clock)
   mapM_ print rows
   forM_ [(a,b)|a@(as,_,_,_)<-rows,b@(bs,_,_,_)<-rows,as/=bs,as `isSubsequenceOf` bs] $ \(weaker@(_,wc,_,wq),stronger@(_,sc,_,sq))-> do
    when (last wc < last sc) $ print ("FINAL-CLOCK-REVERSAL",weaker,stronger)
    when (wq < sq) $ print ("CHARGE-REVERSAL",weaker,stronger)
