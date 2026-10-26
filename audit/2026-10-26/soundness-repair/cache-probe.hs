{-# LANGUAGE FlexibleContexts #-}
module Main where
import qualified Data.Array as A
import qualified Data.Vec as V
import qualified Data.Sequence as S
import Analyzer.ARM5StagePipeline ()
import Analyzer.Label
import Analyzer.Lattice
import Analyzer.LRU
import Analyzer.PipelineModel
import Arm.Encoder
import Arm.Instruction
import Arm.Memory
import Arm.Operand
import Arm.Pipeline
import Arm.Register
import Arm.RegisterName
main = do
 let instr = Mov (Reg R0) (Con 0)
     opcode = OpCode (encode instr)
     cache = S.fromList [[(fromIntegral i,opcode)] | i <- [0..1023]]
     memory = (bottom :: Memory) {must = A.listArray (0,4096) (repeat opcode), mustL1 = L1Box cache}
     regs = bottom
     ready = AbsTaskState (start 1 0 :: WCET) FI (Ready (Task Nop 4092 0 regs memory bottom))
     initial = PState 0 4092 0 regs memory bottom (Coord (V.fromList [ready,ready,ready])) [(instr,4096)] False False False 0 (0,0)
     at = NodeL (Identifier 1 (Proc 1 "main" "main") Nothing)
 (_,_,reference1) <- readMemInstrWord memory 4092
 actual1 <- step at instr initial
 putStrLn ("hit commits full updated cache: " ++ show (mem actual1 == reference1))
 (_,_,reference2) <- readMemInstrWord reference1 4096
 actual2 <- step at instr actual1
 (expected,_,_) <- readMemInstrWord reference2 4088
 (observed,_,_) <- readMemInstrWord (mem actual2) 4088
 putStrLn ("after oldest hit then new miss, next-oldest classification expected=" ++ show expected ++ ", observed=" ++ show observed)
