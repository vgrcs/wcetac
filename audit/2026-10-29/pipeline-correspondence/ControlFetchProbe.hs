{-# LANGUAGE FlexibleContexts #-}
module Main where
import qualified Data.Array as A
import qualified Data.Vec as V
import qualified Data.Map as M
import Analyzer.ARM5StagePipeline ()
import Analyzer.Label
import Analyzer.Lattice
import Analyzer.LRU
import Analyzer.PipelineModel
import Analyzer.ValueAbstraction
import Arm.Encoder
import Arm.Instruction
import Arm.Memory
import Arm.Operand
import Arm.Pipeline
import Arm.Register
import Arm.RegisterName
main = do
 let branch = B (Rel 32)
     targetInstruction = Mov (Reg R0) (Con 7)
     memory = (bottom :: Memory) {must = A.listArray (0,4096) (repeat (OpCode (encode targetInstruction)))}
     regs = setReg bottom R15 (StdVal 4)
     identity = InstructionOccurrence 0 0
     task = Task branch 4 0 regs memory bottom (Just identity)
     initialCost = start 1 0 :: WCET
     ready = AbsTaskState initialCost FI (Ready task {taskInstr=Nop,taskOccurrence=Nothing})
     pending = AbsTaskState initialCost DI (Fetched task (M.singleton R15 (StdVal 4)))
     initial = PState 0 4 0 regs memory bottom (Coord (V.fromList [pending,ready,ready])) [(identity,32)] False False False 0 (0,0) 1
     at = NodeL (Identifier 0 (Proc 1 "main" "main") Nothing)
 a <- step at identity branch initial
 b <- step at identity branch a
 (classification,_,_) <- readMemInstrWord (mem b) 32
 let Coord slots = coords b
 putStrLn ("target classification before branch retirement=" ++ show classification)
 putStrLn ("nextpc before branch retirement=" ++ show (nextpc b))
 putStrLn ("pending stages=" ++ show [stage slot | slot <- V.toList slots])
