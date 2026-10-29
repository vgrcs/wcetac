import Control.Monad hiding (join)
import Data.IORef
import qualified Data.Map as Map
import qualified Data.Vec as Vec
import Data.Foldable (toList)
import Analyzer.ARM5StagePipeline ()
import Analyzer.Certificate
import Analyzer.InvariantState
import Analyzer.Serializer (sameEvidence)
import Analyzer.Interpreter
import Analyzer.Label
import Analyzer.Lattice
import Analyzer.PipelineModel
import Analyzer.Semantics
import Analyzer.LRU
import Arm.Assembler
import Arm.Loader
import Arm.CPU
import Arm.Pipeline
import Arm.Memory
import Arm.Instruction
import Arm.Operand (Operand (Reg, Con))
import Arm.RegisterName

assembly = unlines (["\t.text", "\t.align 2", "\t.global main", "\t.type main, %function", "main:"] ++ map ('\t':) ["mov r0, #1", "mov r1, #2", "mov r2, #3", "mov r3, #4", "mov r4, #5", "mov r5, #6", "mov r6, #7", "mov pc, lr"] ++ ["\t.size main, .-main"])
core c = multi c Map.! snd (active c)
endpoint c = head (pipeline (core c))
relation from to instruction = Rel (bare to, Exec instruction, bare from)
  where bare point = St (NodeL (Identifier point (Proc 1 "main" "main") Nothing)) Map.empty Map.empty (0,0)
cacheKeys m = let L1Box ls = mustL1 m in [(address, age) | (age, xs) <- zip [0..] (toList ls), (address,_) <- xs]
report label memory = do
  print (label, cacheKeys memory)
  cs <- forM [0,4,8,12] $ \address -> do
    (classification,_,_) <- readMemInstrWord memory address
    pure (address, fst classification)
  print cs
boundary n = n { value = cpu { multi = Map.map change (multi cpu) } }
  where
    cpu = value n
    change c = let p = head (pipeline c)
                   Coord slots = coords p
                   [t] = [t | slot <- Vec.toList slots, stage slot == WB, Done t <- [task slot]]
                   cache = join (mem p) (taskMemory t)
               in c { instrMem = cache, pipeline = [p {mem = cache}] }
main = do
  parsed <- asmString assembly
  (_,program) <- either pure (fail . show) parsed
  initial <- loadProgram program bottom :: IO (CPU WCET)
  forM_ [False,True] $ \tdm -> do
    writeIORef lrServerOff tdm
    [result] <- simulateAlternatives (relation 0 1 (Mov (Reg R0) (Con 1))) [initial]
    let live = executionLive result
        p = endpoint live
        Coord slots = coords p
        [oldTask] = [t | slot <- Vec.toList slots, stage slot == WB, Done t <- [task slot]]
        Just occurrence = taskOccurrence oldTask
    Just returned <- isDone occurrence p
    putStrLn ("TDM=" ++ show tdm ++ " clock=" ++ show (simtime p) ++ " charge=" ++ show (executionCharge result))
    report "current pipeline" (mem p)
    report "completed task snapshot" (taskMemory oldTask)
    report "returned task" (taskMemory returned)
    report "exported core" (instrMem (core live))
    report "next imported pipeline" (mem (importResources live p))
    let n = Node live False [] False No [] Nothing False
    normalized <- either fail pure (normalizeState n)
    normalizedBoundary <- either fail pure (normalizeState (boundary n))
    print ("boundary commutes with normalization", sameEvidence (boundary normalized) normalizedBoundary)
