
-----------------------------------------------------------------------------
--
-- Module      :  Analyzer.ARM5StagePipeline
-- Copyright   :  None
-- License     :  BSD3
--
-- Maintainer  :  Vitor Rodrigues
-- Stability   :
-- Portability :
--
-- |
--
-----------------------------------------------------------------------------
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE CPP #-}
{-# LANGUAGE NamedFieldPuns #-}
module Analyzer.ARM5StagePipeline where

-----------------------------------------------------------------------------
-- Local libraries.
-----------------------------------------------------------------------------

import Arm.CPU
import Arm.Pipeline
import Arm.Memory
import Arm.Register
import Arm.Decoder
import Arm.RegisterName
import Arm.Operand
import Arm.Instruction
import Arm.BinaryNumber
import Analyzer.Lattice
import Analyzer.LRU
import Analyzer.PipelineModel
import Analyzer.Stack
import Analyzer.ValueAbstraction
import Analyzer.WordSemantics
import Data.Number.PartialOrd
-----------------------------------------------------------------------------
-- Standard libraries.
-----------------------------------------------------------------------------
import Data.Word
import Data.Bits hiding (And)
import Data.Vec
import Data.Array
import qualified Data.Map as Map
import qualified Data.List as List
import Data.Number.PartialOrd
import System.IO.Unsafe
import Control.Monad (foldM, unless, when)


-- |  Abstract the collection of concrete values to a Register domain

abstraction
  :: (Num t, Num t1) => [Word32]
  -> ((t, t1) -> Value)
  -> Value

abstraction [] t
  = Bottom

abstraction c1 t
  = let c1' = List.map toInt32 c1
        l = fromIntegral $ List.minimum c1'
        u = fromIntegral $ List.maximum c1'
     in t (l, u)

concretization Bottom = []
concretization (RegVal (l,u))
  = List.map fromIntegral [toInt32 l.. toInt32 u]

pairs2
  :: Stubs
  ->  Operand
  ->  Operand
  ->  Int
  -> IO (Value, Value)

pairs2 stub (Reg reg1) op2 0
  = do
    let  (l1,h1) = fromValueToInt32 $ getRegStub stub reg1
         (l2,h2) = case op2 of
                        Con c -> (toInt32 c, toInt32 c)
                        Reg r -> fromValueToInt32 $ getRegStub stub r

         a = l1
         c = if h1 < h2 then h1 else h2-1

         b = if l1 < l2 then l2 else l1+1
         d = h2

         i1 = abstraction [fromInteger a, fromInteger c] RegVal
         i2 = abstraction [fromInteger b, fromInteger d] RegVal
    return $ if l1 > h2
                then (Bottom, Bottom)
                else (i1, i2)

pairs
  :: Stubs
  -> Operand
  -> Operand
  -> Int
  -> IO ([Word32], [Word32])


pairs stub (Reg reg1) op2 0
  = do
    let  (l1,h1) = fromValueToInt32 $ getRegStub stub reg1
         (l2,h2) = case op2 of
                        Con c -> (toInt32 c, toInt32 c)
                        Reg r -> fromValueToInt32 $ getRegStub stub r

         a = l1
         c = if h1 < h2 then h1 else h2-1

         b = if l1 < l2 then l2 else l1+1
         d = h2

    return $ if l1 > h2 || a > c || b > d
                then ([], [])
                else ([fromInteger a, fromInteger c], [fromInteger b, fromInteger d])

pairs stub (Reg reg1) op2 3
  = return (unsignedPairs stub reg1 op2 True)



pairs stub (Reg reg1) op2 1
  = do
    let  (l1,h1) = fromValueToInt32 $ getRegStub stub reg1
         (l2,h2) = case op2 of
                        Con c -> (toInt32 c, toInt32 c)
                        Reg r -> fromValueToInt32 $ getRegStub stub r
         l = max l1 l2
         h = min h1 h2
    if l <= h
       then return ([fromInteger l, fromInteger h], [fromInteger l, fromInteger h])
       else return ([],[])

pairs stub (Reg reg1) op2 2
  = do
    let  (l1,h1) = fromValueToInt32 $ getRegStub stub reg1
         (l2,h2) = case op2 of
                        Con c -> (toInt32 c, toInt32 c)
                        Reg r -> fromValueToInt32 $ getRegStub stub r

         a = if l1 > l2 then l1 else l2+1
         c = h1

         b = l2
         d = if h1 > h2 then h2 else h1-1
    return $ if h1 < l2 || a > c || b > d
                then ([], [])
                else ([fromInteger a, fromInteger c], [fromInteger b, fromInteger d])

pairs stub (Reg reg1) op2 4
  = return (unsignedPairs stub reg1 op2 False)

-- A signed interval crossing zero is disconnected in unsigned order.  Split
-- it before projecting the guard, and calculate strict bounds in Integer so
-- that 0-1 and 0xffffffff+1 cannot wrap into feasible machine values.
unsignedSegments :: Interval -> [(Integer, Integer)]
unsignedSegments (lo, hi)
  | lower > upper = []
  | upper < 0 = [(lower + modulus, upper + modulus)]
  | lower >= 0 = [(lower, upper)]
  | otherwise = [(0, upper), (lower + modulus, modulus - 1)]
  where
    lower = toInt32 lo
    upper = toInt32 hi
    modulus = 4294967296

unsignedPairs :: Stubs -> RegisterName -> Operand -> Bool -> ([Word32], [Word32])
unsignedPairs stub reg1 op2 lessThan
  = let left = unsignedSegments (fromValue (getRegStub stub reg1))
        right = unsignedSegments (case op2 of
                    Con c -> (c,c)
                    Reg r -> fromValue (getRegStub stub r)
                    _ -> error "unsigned comparison: expected a register or constant")
        projectLT (a,b) (c,d)
          | a < d = [((a, min b (d-1)), (max c (a+1), d))]
          | otherwise = []
        project a b = if lessThan then projectLT a b else List.map swap (projectLT b a)
        swap (a,b) = (b,a)
        projected = List.concat [project a b | a <- left, b <- right]
        endpoints (a,b) = [fromInteger a, fromInteger b]
    -- Every projected segment stays within one signed half.  abstraction takes
    -- the signed hull of these endpoints, including all feasible projections.
    in (List.concatMap (endpoints . fst) projected, List.concatMap (endpoints . snd) projected)


-- | Definition of backward analysis for the interval abstraction.
--   Also returns if the output predicate is the empty interval
backwardAnalysis
  :: Stubs
  -> Operand
  -> Value
  -> (Bool, Value)

backwardAnalysis _ _ Bottom  = (False, Bottom)

backwardAnalysis stub operand value
  = let value' =  case  operand of
                        Con c -> RegVal (c,c)
                        Reg r -> getRegStub stub r
    in case meet value' value of
            Bottom -> (False, Bottom)
            RegVal value'' -> (True, BackVal value'')
            MemVal value'' -> (True, MemVal value'')



compareRegs stub (Reg reg1) op2 op
  =  do
     combinations <- pairs  stub (Reg reg1) op2 op
     let i1 = abstraction (fst combinations) RegVal
         i2 = abstraction (snd combinations) RegVal

     let (left, right) =
           case op of
                0 -> ( (below i2) - (RegVal (fromInteger 1)) ,
                      (above i1) + (RegVal (fromInteger 1)) )
                3 -> ( (below i2) - (RegVal (fromInteger 1)) ,
                      (above i1) + (RegVal (fromInteger 1)) )
                1 -> (i2, i1)
                2 -> ( (above i2) + (RegVal (fromInteger 1)) ,
                      (below i1) - (RegVal (fromInteger 1)) )
                4 -> ( (above i2) + (RegVal (fromInteger 1)) ,
                      (below i1) - (RegVal (fromInteger 1)) )
     let (bool1, reg1') =  backwardAnalysis stub (Reg reg1) left
         (bool2, op2')  =  backwardAnalysis stub op2 right

     let  m = bool1 && bool2
          stub' = setRegStub Map.empty reg1 reg1'
          stub'' = case op2 of
                        Con c -> stub'
                        Reg r -> setRegStub stub' r op2'
     return (m, stub'')


backwardAnalysis2
  :: Stubs
  -> Operand
  -> Value
  -> IO Stubs
backwardAnalysis2 stub (Con c) value
  = let member = case value of
                   Bottom -> False
                   RegVal (l,u) -> toInt32 l <= toInt32 c && toInt32 c <= toInt32 u
                   _ -> error "backwardAnalysis2: expected an interval or Bottom"
    -- Enumerating the concretization can require billions of steps for an
    -- ordinary comparison once an interval spans the full signed word range.
    in return (if member then stub else bottom)

backwardAnalysis2 stub (Reg r) value
  = do
    let prev = getRegStub stub r
    let value' = meet prev value
    return $ setRegStub stub r value'


widening :: (Value, Value) -> Int -> (Value, Value)
-- The cases returned by pairs are already the interval projections of
-- the guard relation.  Guard bounds are mathematical constraints, not machine
-- instructions: expanding to a word limit and adding/subtracting one would
-- wrap and discard the refinement needed to bound countdown loops.
widening (i1, i2) 0 = (i1, i2) -- signed less-than
widening (i1, i2) 1
  = ( i1, i2 )
widening (i1, i2) 2 = (i1, i2) -- signed greater-than
widening (i1, i2) 3 = (i1, i2) -- unsigned less-than, after segment projection
widening (i1, i2) 4 = (i1, i2) -- unsigned greater-than, after segment projection

-- Saved projections deliberately exclude the instruction-local PC. Until a
-- projection rule for that operand is derived, do not remove it and then try
-- to read a nonexistent register constraint.
compareRegs2 _ (Reg reg1) op2 _
  | canonicalRegister reg1 == R15 || readsPc op2 =
      ioError (userError "SEMANTICS UNKNOWN: PC comparison projection is unsupported")
  where readsPc (Reg reg) = canonicalRegister reg == R15
        readsPc _ = False
compareRegs2 _ (Reg reg1) (Reg reg2) op
  | reg1 == reg2 && op `elem` [0,2,3,4] = return Map.empty
compareRegs2 stub (Reg reg1) op2 op
  =  do
     combinations <- pairs  stub (Reg reg1) op2 op
     let i1 = abstraction (fst combinations) RegVal
         i2 = abstraction (snd combinations) RegVal
     let (left, right) = widening (i1,i2) op
     stub'   <-  backwardAnalysis2 (Map.delete R15 (Map.delete CPSR stub)) (Reg reg1) left
     stub''  <-  backwardAnalysis2 (Map.delete R15 (Map.delete CPSR stub)) op2 right
     let  stub''' =  meet stub' stub''
     return (meet stub' stub'')


-- | Definition of the ARM 5 stages pipeline
instance (Cost a, Show a) => (FiveStagePipeline a) where
  -- Keep the plural interface used to lift the stage over a collecting set.
  -- Fetch itself has one abstract continuation for each supplied input state.
  fetchInstrAlternatives cycles parallel task@Task { taskNextPc=nextpc, taskMemory=m, taskRegisters=r }
     = do
       (classification, opcode, m') <- readMemInstrWord m nextpc
       let instr = case opcode of
                        OpCode op -> decode op
                        BottomW   -> Nothing
       let  pc' = nextpc + 4
            stub' = setRegStub bottom R15 (StdVal pc')
       case  instr of
             Just i  -> do
                       -- The coordinated must analysis gives one abstract
                       -- timing continuation per input pipeline state. Only
                       -- a guaranteed L1 hit takes the hit timing; absence of
                       -- that guarantee receives the conservative service
                       -- delay under the declared composition premise. This
                       -- does not assert a definite concrete cache miss.
                       let task' = task { taskInstr = i, taskNextPc = pc', taskMemory = m' }
                       case classification of
                         (HR1,_) -> return [AbsTaskState
                           { property = fetchedInstr cycles, stage = DI,
                             task = Fetched task' stub' }]
                         _ -> do
                           p' <- sharedAccess cycles
                           return [AbsTaskState { property = p', stage = FI,
                             task = Stalled Structural task' stub' }]
             Nothing -> do
                        let task' = task { taskInstr = Nop, taskOccurrence = Nothing }
                        return [AbsTaskState { property = fetchFailed cycles,
                                                stage = FI,
                                                task = Ready task' }]

-- | The decode transfer function detects data hazards.
-- The stubs are kept unmodified.
  decodeInstr cycles task stub
    = let  i = taskInstr task
           cpsr = taskCpsr task
           mask = List.map (blocked cpsr) (operators i)
           flag = List.foldl (||) False mask
      in if  not flag
             then return $ AbsTaskState { property = decodedOps cycles, stage = EX,
                                          task = Decoded task stub }
             else return $ AbsTaskState { property = dataHazard cycles, stage = DI,
                                          task = Stalled Data task stub }

  executeInstr _ _ Task { taskInstr = Swi _ } _ = unsupportedSwi

  executeInstr _ _ Task { taskInstr = instruction } _
    | Just (Left reason) <- aluOperands instruction =
        ioError (userError ("SEMANTICS UNKNOWN: " ++ reason))

  executeInstr cycles stable task@Task { taskRegisters = file} stub
    = case getReg file CPSR of
           CtrVal status@Control { control = cpsr } ->
                if  1 == getControlI cpsr || stable
                    then do
                         return $ AbsTaskState { property = infeasible cycles, stage = MEM,
                                                 task = Executed task stub }
                    else executeInstr_ cycles task stub
           _ -> executeInstr_ cycles task stub


  memoryInstr _ _ Task { taskInstr = Swi _ } _ = unsupportedSwi

  memoryInstr cycles stable task@Task { taskRegisters = file} stub
    = case getReg file CPSR of
           CtrVal status@Control { control = cpsr } ->
                if  1 == getControlI cpsr || stable
                    then do
                         return $ AbsTaskState { property = infeasible cycles, stage = WB, task = Done task }
                    else memoryInstr_ cycles task stub
           _ -> memoryInstr_ cycles task stub


-- | TODO: everything should be an interval?
executeInstr_ _ Task {taskInstr = instruction} _
  | Just (Left reason) <- aluOperands instruction =
      ioError (userError ("SEMANTICS UNKNOWN: " ++ reason))

executeInstr_ cycles task@Task { taskInstr = And (Reg destination) (Reg left) right } stub
  = executeBitwise WordAnd cycles task stub destination left right

executeInstr_ cycles task@Task { taskInstr = Bic (Reg destination) (Reg left) right } stub
  = executeBinaryWord clearBitsWord cycles task stub destination left right

executeInstr_ cycles task@Task { taskInstr = Orr (Reg destination) (Reg left) right } stub
  = executeBitwise WordOr cycles task stub destination left right

executeInstr_ cycles task@Task { taskInstr = Eor (Reg destination) (Reg left) right } stub
  = executeBitwise WordXor cycles task stub destination left right

executeInstr_ cycles task@Task { taskInstr = Add (Reg reg1) (Reg reg2) (Con con1) } stub
  = do
    let  r2 = getRegStub stub reg2
         reg1' = r2 + RegVal (con1, con1)
         stub' = setRegStub stub reg1 reg1'
    return $ AbsTaskState { property = executedALU cycles, stage = MEM,
                            task =  Executed task stub' }

executeInstr_ cycles task@Task {taskInstr = Add (Reg reg1) (Reg reg2) (Reg reg3) } stub
  = do
    let  r2 = getRegStub stub reg2
         r3 = getRegStub stub reg3
         stub' = setRegStub stub reg1 (r2 + r3)
    return $ AbsTaskState { property = executedALU cycles, stage = MEM,
                            task = Executed task stub' }

executeInstr_ cycles task@Task {taskInstr = Mul (Reg reg1) (Reg reg2) (Reg reg3) } stub
  = do
    let  r2 = getRegStub stub reg2
         r3 = getRegStub stub reg3
         stub' = setRegStub stub reg1 (r2 * r3)
    return $ AbsTaskState { property = executedALU cycles, stage = MEM,
                            task = Executed task stub' }

executeInstr_ cycles task@Task {taskInstr = SMul (Reg rl) (Reg rh) (Reg reg3) (Reg reg4) } stub
  = do
    when (canonicalRegister rl == canonicalRegister rh) $
      ioError (userError "SEMANTICS UNKNOWN: long multiply destinations must be distinct")
    let  r3 = fromValue $ getRegStub stub reg3
         r4 = fromValue $ getRegStub stub reg4
         (lo,hi) = multiplyLong r3 r4
         stub' = setRegStub stub rl (RegVal lo)
         stub'' = setRegStub stub' rh (RegVal hi)
    return $ AbsTaskState { property = executedALU cycles, stage = MEM,
                            task = Executed task stub'' }

executeInstr_ cycles  task@Task { taskInstr = Sub (Reg reg1) (Reg reg2) (Con con1) } stub
  = do
    let  r2 = getRegStub stub reg2
         reg1' = r2 - RegVal (con1, con1)
         stub' = setRegStub stub reg1 reg1'
    return $ AbsTaskState { property = executedALU cycles, stage = MEM,
                              task = Executed task stub' }

executeInstr_ cycles  task@Task { taskInstr = Sub (Reg reg1) (Reg reg2) (Reg reg3) } stub
  = do
    let  r2 = getRegStub stub reg2
         r3 = getRegStub stub reg3
         stub' = setRegStub stub reg1 (r2 - r3)
    return $ AbsTaskState { property = executedALU cycles, stage = MEM,
                            task = Executed task stub' }

executeInstr_ cycles  task@Task { taskInstr = Rsb (Reg reg1) (Reg reg2) (Reg reg3) } stub
  = let  r2 = getRegStub stub reg2
         r3 = getRegStub stub reg3
         stub' = setRegStub stub reg1 (r3 - r2)
    in return $ AbsTaskState { property = executedALU cycles, stage = MEM,
                               task = Executed task stub' }

executeInstr_ cycles  task@Task { taskInstr = Rsb (Reg reg1) (Reg reg2) (Con c) } stub
  = do
    let  r2 = fromValue $ getRegStub stub reg2
         stub' = setRegStub stub reg1 (RegVal ((c,c) - r2))
    return $ AbsTaskState { property = executedALU cycles, stage = MEM,
                            task = Executed task stub' }

executeInstr_ cycles task@Task { taskInstr = Mov (Reg reg) (Con con) } stub
  = do
    let  r = getRegStub stub reg
         stub' = setRegStub stub reg (RegVal (con, con))
    return $ AbsTaskState { property = executedALU cycles, stage = MEM,
                            task = Executed task stub' }

executeInstr_ cycles task@Task { taskInstr = Mov (Reg reg) (ArithRegShiftL r1 r2) } stub
  = executeRegisterShift WordLSL cycles task stub reg r1 r2

executeInstr_ cycles task@Task { taskInstr = Mov (Reg reg) (ArithRegShiftR r1 r2) } stub
  = executeRegisterShift WordASR cycles task stub reg r1 r2


executeInstr_ cycles task@Task { taskInstr = Mov (Reg reg1) (Reg reg2) } stub
  = do
    let  reg2' = case (getRegStub stub reg2, reg2) of
                      (MemVal (val,_), _) -> RegVal val
                      (val, _) -> val
         stub' = setRegStub stub reg1 reg2'
    return $ AbsTaskState { property = executedALU cycles, stage = MEM,
                            task = Executed task stub' }

executeInstr_ cycles task@Task { taskInstr = Movne (Reg reg1) operand } stub
  = executeConditionalMove cycles task stub reg1 operand
      [getControlLT, getControlGT] [getControlEQ]

executeInstr_ cycles task@Task { taskInstr = Moveq (Reg reg1) operand } stub
  = executeConditionalMove cycles task stub reg1 operand
      [getControlEQ] [getControlLT, getControlGT]

executeInstr_ cycles task@Task { taskInstr = Movls (Reg reg1) operand } stub
  = executeConditionalMove cycles task stub reg1 operand
      [getControlLO, getControlEQ] [getControlHI]

executeInstr_ cycles task@Task { taskInstr = Movhi (Reg reg1) operand } stub
  = executeConditionalMove cycles task stub reg1 operand
      [getControlHI] [getControlLO, getControlEQ]

executeInstr_ cycles task@Task { taskInstr = Movge (Reg reg1) operand } stub
  = executeConditionalMove cycles task stub reg1 operand
      [getControlGT, getControlEQ] [getControlLT]

executeInstr_ cycles task@Task { taskInstr = Movlt (Reg reg1) operand } stub
  = executeConditionalMove cycles task stub reg1 operand
      [getControlLT] [getControlGT, getControlEQ]

executeInstr_ cycles task@Task { taskInstr = Mov (Reg reg1) (ArithShiftL reg2 off) } stub
  = executeImmediateShift WordLSL cycles task stub reg1 reg2 off

executeInstr_ cycles task@Task { taskInstr = Mov (Reg reg1) (BinShiftL reg2 off) } stub
  = executeImmediateShift WordLSL cycles task stub reg1 reg2 off

executeInstr_ cycles task@Task { taskInstr = Mov (Reg reg1) (ArithShiftR reg2 off) } stub
  = executeImmediateShift WordASR cycles task stub reg1 reg2 off

executeInstr_ cycles task@Task { taskInstr = Mov (Reg reg1) (BinShiftR reg2 off) } stub
  = executeImmediateShift WordLSR cycles task stub reg1 reg2 off

executeInstr_ cycles task@Task { taskInstr = Mvn (Reg reg1) operand } stub
  = do
    value <- dataOperand stub operand
    let stub' = setRegStub stub reg1 (RegVal (complementWord (fromValue value)))
    return $ AbsTaskState { property = executedALU cycles, stage = MEM,
                            task = Executed task stub' }

executeInstr_ cycles  task@Task { taskInstr = Beq (Rel offset) } stub
  = let status@Control { control = cpsr } = branchComparison stub
    in  if getControlC cpsr == 0
        then  do
              let  StdVal pc = getRegStub stub R15
                   pc' = pc - 4
                   pc'' = if  offset < 0
                              then StdVal $ pc' - (fromIntegral (-offset))
                              else StdVal $ pc' + (fromIntegral offset)
                   lt = getControlLT $ control status
                   eq = getControlEQ $ control status
                   gt = getControlGT $ control status

              stub' <- if   eq == 1
                            then do
                                 let val = equal status
                                     set = status { control = setControlB (control status),
                                                    back = val }
                                     stub'  = setRegStub stub CPSR (CtrVal set )
                                 return $ setRegStub stub' R15 pc''
                            else do
                                 let val' = joinFeasibleProjections status
                                          [(getControlLT,lessthan),(getControlGT,greaterthan)]
                                     clear = status { control = setControlI (clearControlB (control status)),
                                                      back = val' }
                                     stub' = setRegStub stub CPSR (CtrVal clear)
                                 return stub'
              return $ AbsTaskState { property = executedALU cycles, stage = MEM,
                                        task = Executed task stub' }
        else  do
              let task' = task {  taskInstr = Bne (Rel offset) }
                  status' = status { control = clearControlC cpsr }
                  stub' =  setRegStub stub CPSR $ CtrVal status'
              absTask@AbsTaskState { task = Executed t s } <- executeInstr cycles False task' stub'
              let t' = t {  taskInstr = Beq (Rel offset) }
                  s' =  setRegStub s R15 (getRegStub stub R15)
              return $ absTask { task = Executed t' s' }

executeInstr_ cycles  task@Task { taskInstr = Bne (Rel offset) } stub
  = let status@Control { control = cpsr } = branchComparison stub
    in  if getControlC cpsr == 0
        then  do
              let  StdVal pc = getRegStub stub R15
                   pc' = pc - 4
                   pc'' = if  offset < 0
                              then StdVal $ pc' - (fromIntegral $ -offset)
                              else StdVal $ pc' + (fromIntegral offset)
                   lt = getControlLT $ control status
                   eq = getControlEQ $ control status
                   gt = getControlGT $ control status

              stub' <- if   eq == 0 || lt == 1 || gt == 1
                           then do
                                let val' = joinFeasibleProjections status
                                          [(getControlLT,lessthan),(getControlGT,greaterthan)]
                                    set  = status { control = setControlB (control status),
                                                    back = val' }
                                    stub'  = setRegStub stub CPSR (CtrVal set)
                                return $ setRegStub stub' R15  pc''
                           else do
                                let val = equal status
                                    clear = status { control = setControlI (clearControlB (control status)),
                                                     back = val }
                                    stub'  = setRegStub stub CPSR (CtrVal clear)
                                return stub'

              return $ AbsTaskState { property = executedALU cycles, stage = MEM,
                                      task = Executed task stub' }
        else  do
              let task' = task {  taskInstr = Beq (Rel offset) }
                  status' = status { control = clearControlC cpsr }
                  stub' =  setRegStub stub CPSR $ CtrVal status'
              absTask@AbsTaskState { task = Executed t s } <- executeInstr cycles False task' stub'
              let t' = t {  taskInstr = Bne (Rel offset) }
                  s' =  setRegStub s R15 (getRegStub stub R15)
              return $ absTask { task = Executed t' s' }



executeInstr_ cycles  task@Task { taskInstr = Bgt (Rel offset) }  stub
  = let  status@Control { control = cpsr } = branchComparison stub
    in if getControlC cpsr == 0
       then  do
             let StdVal pc = getRegStub stub R15
                 pc' = pc - 4
                 pc'' = if  offset < 0
                            then StdVal $ pc' - (fromIntegral $ -offset)
                            else StdVal $ pc' + (fromIntegral offset)

             let lt = getControlLT $ control status
                 eq = getControlEQ $ control status
                 gt = getControlGT $ control status

             stub' <-  if gt == 1
                          then do
                               let val = greaterthan status
                                   set = status { control = setControlB (control status) ,
                                                  back = val }
                                   stub' = setRegStub stub CPSR (CtrVal set)
                               return $ setRegStub stub' R15  pc''
                          else do
                               let val' = joinFeasibleProjections status
                                          [(getControlEQ,equal),(getControlLT,lessthan)]
                                   clear = status { control = setControlI (clearControlB (control status)),
                                                    back = val' }
                                   stub' = setRegStub stub CPSR (CtrVal clear)
                               return stub'
             return $ AbsTaskState { property = executedALU cycles, stage = MEM,
                                     task = Executed task stub' }

       else  do
             let task' = task {  taskInstr = Ble (Rel offset) }
                 status' = status { control = clearControlC cpsr }
                 stub' =  setRegStub stub CPSR $ CtrVal status'

             absTask@AbsTaskState { task = Executed t s } <- executeInstr cycles False task' stub'
             let t' = t {  taskInstr = Bgt (Rel offset) }
                 s' =  setRegStub s R15 (getRegStub stub R15)
             return $ absTask { task = Executed t' s' }

executeInstr_ cycles  task@Task { taskInstr = Blt (Rel offset) }  stub
  = let  status@Control { control = cpsr } = branchComparison stub
    in if getControlC cpsr == 0
       then  do
             let StdVal pc = getRegStub stub R15
                 pc' = pc - 4
                 pc'' = if  offset < 0
                            then StdVal $ pc' - (fromIntegral $ -offset)
                            else StdVal $ pc' + (fromIntegral offset)

             let lt = getControlLT $ control status
                 eq = getControlEQ $ control status
                 gt = getControlGT $ control status

             stub' <- if  lt == 1
                          then do
                               let val = lessthan status
                                   set = status { control = setControlB (control status) ,
                                                  back = val }
                                   stub' = setRegStub stub CPSR (CtrVal set)
                               return $ setRegStub stub' R15  pc''
                          else do
                               let val' = joinFeasibleProjections status
                                          [(getControlEQ,equal),(getControlGT,greaterthan)]
                                   clear = status { control = setControlI (clearControlB (control status)),
                                                    back = val' }
                                   stub' = setRegStub stub CPSR (CtrVal clear)
                               return stub'
             return $ AbsTaskState { property = executedALU cycles, stage = MEM,
                                     task = Executed task stub' }

       else  do
             let task' = task {  taskInstr = Bge (Rel offset) }
                 status' = status { control = clearControlC cpsr }
                 stub' =  setRegStub stub CPSR $ CtrVal status'
             absTask@AbsTaskState { task = Executed t s } <- executeInstr cycles False task' stub'
             let t' = t {  taskInstr = Blt (Rel offset) }
                 s' =  setRegStub s R15 (getRegStub stub R15)
             return $ absTask { task = Executed t' s' }

executeInstr_ cycles  task@Task { taskInstr = Bge (Rel offset) } stub
  = let status@Control { control = cpsr } = branchComparison stub
    in  if getControlC cpsr == 0
        then  do
              let  StdVal pc = getRegStub stub R15
                   pc' = pc - 4
                   pc'' = if  offset < 0
                              then StdVal $ pc' - (fromIntegral $ -offset)
                              else StdVal $ pc' + (fromIntegral offset)

                   lt = getControlLT $ control status
                   eq = getControlEQ $ control status
                   gt = getControlGT $ control status

              stub' <- if  eq == 1 || gt == 1
                           then do
                                let val' = joinFeasibleProjections status
                                          [(getControlEQ,equal),(getControlGT,greaterthan)]
                                    set = status { control = setControlB (control status),
                                                   back = val' }
                                    stub'' = setRegStub stub CPSR (CtrVal set)
                                return $ setRegStub stub'' R15  pc''
                           else do
                                let val = lessthan status
                                    clear = status { control = setControlI (clearControlB (control status)),
                                                     back = val }
                                    stub' = setRegStub stub CPSR (CtrVal clear)
                                return stub'
              return $ AbsTaskState { property = executedALU cycles, stage = MEM,
                                      task = Executed task stub' }
        else  do
              let task' = task {  taskInstr = Blt (Rel offset) }
                  status' = status { control = clearControlC cpsr }
                  stub' =  setRegStub stub CPSR $ CtrVal status'
              absTask@AbsTaskState { task = Executed t s } <- executeInstr cycles False task' stub'
              let t' = t {  taskInstr = Bge (Rel offset) }
                  s' =  setRegStub s R15 (getRegStub stub R15)
              return $ absTask { task = Executed t' s' }


executeInstr_ cycles  task@Task { taskInstr = Ble (Rel offset) } stub
  = let status@Control { control = cpsr } = branchComparison stub
    in  if getControlC cpsr == 0
        then  do
              let  StdVal pc = getRegStub stub R15
                   pc' = pc - 4
                   pc'' = if  offset < 0
                              then StdVal $ pc' - (fromIntegral $ -offset)
                              else StdVal $ pc' + (fromIntegral offset)

                   lt = getControlLT $ control status
                   eq = getControlEQ $ control status
                   gt = getControlGT $ control status

              stub' <- if  lt == 1 || eq == 1
                           then do
                                let val' = joinFeasibleProjections status
                                          [(getControlLT,lessthan),(getControlEQ,equal)]
                                    set  = status { control = setControlB (control status),
                                                    back = val' }
                                    stub' = setRegStub stub CPSR (CtrVal set)
                                return $ setRegStub stub' R15  pc''
                           else do
                                let val = greaterthan status
                                    clear = status { control = setControlI (clearControlB (control status)),
                                                     back = val }
                                    stub' = setRegStub stub CPSR (CtrVal clear)
                                return stub'
              return $ AbsTaskState { property = executedALU cycles, stage = MEM,
                                      task = Executed task stub' }
        else  do
             let task' = task {  taskInstr = Bgt (Rel offset) }
                 status' = status { control = clearControlC cpsr }
                 stub' =  setRegStub stub CPSR $ CtrVal status'

             absTask@AbsTaskState { task = Executed t s } <- executeInstr cycles False task' stub'
             let t' = t {  taskInstr = Ble (Rel offset) }
                 s' =  setRegStub s R15 (getRegStub stub R15)
             return $ absTask { task = Executed t' s' }


executeInstr_ cycles  task@Task { taskInstr = Bls (Rel offset) } stub
  = let status@Control { control = cpsr } = branchComparison stub
    in  if getControlC cpsr == 0
        then  do
              let  StdVal pc = getRegStub stub R15
                   pc' = pc - 4
                   pc'' = if  offset < 0
                              then StdVal $ pc' - (fromIntegral $ -offset)
                              else StdVal $ pc' + (fromIntegral offset)

                   lo = getControlLO $ control status
                   eq = getControlEQ $ control status
                   hi = getControlHI $ control status

              stub' <- if  lo == 1 || eq == 1
                           then do
                                let val' = joinFeasibleProjections status
                                          [(getControlLO,lower),(getControlEQ,equal)]
                                    set  = status { control = setControlB (control status),
                                                    back = val' }
                                    stub' = setRegStub stub CPSR (CtrVal set)
                                return $ setRegStub stub' R15  pc''
                           else do
                                let val = higher status
                                    clear = status { control = setControlI (clearControlB (control status)),
                                                     back = val }
                                    stub' = setRegStub stub CPSR (CtrVal clear)
                                return stub'
              return $ AbsTaskState { property = executedALU cycles, stage = MEM,
                                      task = Executed task stub' }
        else  do
             let task' = task {  taskInstr = Bhi (Rel offset) }
                 status' = status { control = clearControlC cpsr }
                 stub' =  setRegStub stub CPSR $ CtrVal status'
             absTask@AbsTaskState { task = Executed t s } <- executeInstr cycles False task' stub'
             let t' = t {  taskInstr = Bls (Rel offset) }
                 s' =  setRegStub s R15 (getRegStub stub R15)
             return $ absTask { task = Executed t' s' }

executeInstr_ cycles  task@Task { taskInstr = Bhi (Rel offset) } stub
  = let status@Control { control = cpsr } = branchComparison stub
    in  if getControlC cpsr == 0
        then  do
              let  StdVal pc = getRegStub stub R15
                   pc' = pc - 4
                   pc'' = if  offset < 0
                              then StdVal $ pc' - (fromIntegral $ -offset)
                              else StdVal $ pc' + (fromIntegral offset)

                   lo = getControlLO $ control status
                   eq = getControlEQ $ control status
                   hi = getControlHI $ control status

              stub' <- if  hi == 1
                           then do
                                let val = higher status
                                    set  = status { control = setControlB (control status),
                                                    back = val }
                                    stub' = setRegStub stub CPSR (CtrVal set)
                                return $ setRegStub stub' R15  pc''
                           else do
                                let val' = joinFeasibleProjections status
                                          [(getControlLO,lower),(getControlEQ,equal)]
                                    clear = status { control = setControlI (clearControlB (control status)),
                                                     back = val' }
                                    stub' = setRegStub stub CPSR (CtrVal clear)
                                return stub'
              return $ AbsTaskState { property = executedALU cycles, stage = MEM,
                                      task = Executed task stub' }
        else  do
             let task' = task {  taskInstr = Bls (Rel offset) }
                 status' = status { control = clearControlC cpsr }
                 stub' =  setRegStub stub CPSR $ CtrVal status'
             absTask@AbsTaskState { task = Executed t s } <- executeInstr cycles False task' stub'
             let t' = t {  taskInstr = Bhi (Rel offset) }
                 s' =  setRegStub s R15 (getRegStub stub R15)
             return $ absTask { task = Executed t' s' }

executeInstr_ cycles  task@Task { taskInstr = Bl (Rel offset) } stub
  = let  StdVal pc = getRegStub stub R15
         pc' = pc - 4
         pc'' = if  offset < 0
                    then StdVal $ pc' - (fromIntegral $ -offset)
                    else StdVal $ pc' + (fromIntegral offset)
         stub' = setRegStub stub R14 (StdVal pc)
         stub'' = setRegStub stub' R15  pc''
    in return $ AbsTaskState { property = executedALU cycles, stage = MEM,
                               task = Executed task stub'' }


executeInstr_ cycles  task@Task { taskInstr = B (Rel offset) } stub
  = do
    let  StdVal pc = getRegStub stub R15
         pc' = pc - 4
         pc'' = if  offset < 0
                    then StdVal $ pc' - (fromIntegral $ -offset)
                    else StdVal $ pc' + (fromIntegral offset)
         stub' = setRegStub stub R15  pc''
    return $ AbsTaskState { property = executedALU cycles, stage = MEM,
                            task = Executed task stub' }


executeInstr_ cycles  task@Task { taskInstr = Cmp (Reg reg1) op2 } stub
  = do
    let v1 = getRegStub stub reg1
        v2 = case op2 of
                  Con c -> RegVal (c,c)
                  Reg r -> getRegStub stub r

    m0' <- compareRegs2 stub (Reg reg1) op2 0
    m1' <- compareRegs2 stub (Reg reg1) op2 1
    m2' <- compareRegs2 stub (Reg reg1) op2 2
    m3' <- compareRegs2 stub (Reg reg1) op2 3
    m4' <- compareRegs2 stub (Reg reg1) op2 4

    let control2 = bottom { lessthan = m0', equal = m1', greaterthan = m2', lower = m3', higher= m4' }
        pairs = [ (0, m0'), (1, m1'), (2, m2'), (3, m3'), (4, m4')]
        control3' = backwards'' pairs  control2
        stub_ = setRegStub stub CPSR (CtrVal control3')

    return $ AbsTaskState { property = executedALU cycles, stage = MEM,
                            task = Executed task stub_ }


executeInstr_ cycles  task@Task { taskInstr = Str (Reg reg1) op2 } stub
  =  return $ AbsTaskState { property = executedALU cycles, stage = MEM,
                             task = Executed task stub }

executeInstr_ cycles  task@Task { taskInstr = Strb (Reg reg1) op2 } stub
  =  return $ AbsTaskState { property = executedALU cycles, stage = MEM,
                             task = Executed task stub }

executeInstr_ cycles  task@Task { taskInstr = Strh (Reg reg1) op2 } stub
  =  return $ AbsTaskState { property = executedALU cycles, stage = MEM,
                             task = Executed task stub }

executeInstr_ cycles  task@Task { taskInstr = Ldr (Reg reg1) op2 } stub
  =  return $ AbsTaskState { property = executedALU cycles, stage = MEM,
                             task = Executed task stub }

executeInstr_ cycles  task@Task { taskInstr = Ldrb (Reg reg1) op2 } stub
  =  return $ AbsTaskState { property = executedALU cycles, stage = MEM,
                             task = Executed task stub }

executeInstr_ cycles  task@Task { taskInstr = Ldrh (Reg reg1) op2 } stub
  =  return $ AbsTaskState { property = executedALU cycles, stage = MEM,
                             task = Executed task stub }

executeInstr_ cycles  task@Task { taskInstr = Ldrsh (Reg reg1) op2 } stub
  =  return $ AbsTaskState { property = executedALU cycles, stage = MEM,
                             task = Executed task stub }

executeInstr_ _ Task { taskInstr = Swi _ } _ = unsupportedSwi

executeInstr_ cycles  task@Task { taskInstr = Printf (Con duration) } stub
  = let prop  =  constantBound (fromIntegral duration) cycles
    in return $ AbsTaskState { property = prop, stage = MEM, task = Executed task stub }

executeInstr_ cycles  task@Task { taskInstr = PThreadCreate (Con duration) } stub
  = let prop  =  constantBound (fromIntegral duration) cycles
    in return $ AbsTaskState { property = prop, stage = MEM, task = Executed task stub }

executeInstr_ cycles  task@Task { taskInstr = PThreadExit (Con duration) } stub
  = let prop  =  constantBound (fromIntegral duration) cycles
    in return $ AbsTaskState { property = prop, stage = MEM, task = Executed task stub }

executeInstr_ cycles  task@Task { taskInstr = Exit (Con duration) } stub
  = let prop  =  constantBound (fromIntegral duration) cycles
    in return $ AbsTaskState { property = prop, stage = MEM, task = Executed task stub }

executeInstr_ cycles  task@Task { taskInstr = PthreadMutexLock (Con duration) } stub
  = let prop  =  constantBound (fromIntegral duration) cycles
    in return $ AbsTaskState { property = prop, stage = MEM, task = Executed task stub }

executeInstr_ cycles  task@Task { taskInstr = PthreadCondWait (Con duration) } stub
  = let prop  =  constantBound (fromIntegral duration) cycles
    in return $ AbsTaskState { property = prop, stage = MEM, task = Executed task stub }

executeInstr_ cycles  task@Task { taskInstr = PthreadMutexUnlock (Con duration) } stub
  = let prop  =  constantBound (fromIntegral duration) cycles
    in return $ AbsTaskState { property = prop, stage = MEM, task = Executed task stub }

executeInstr_ cycles  task@Task { taskInstr = PthreadMutexDestroy (Con duration) } stub
  = let prop  =  constantBound (fromIntegral duration) cycles
    in return $ AbsTaskState { property = prop, stage = MEM, task = Executed task stub }

executeInstr_ cycles  task@Task { taskInstr = PthreadCondSignal (Con duration) } stub
  = let prop  =  constantBound (fromIntegral duration) cycles
    in return $ AbsTaskState { property = prop, stage = MEM, task = Executed task stub }

executeInstr_ cycles  task@Task { taskInstr = PthreadMutexattrInit (Con duration) } stub
  = let prop  =  constantBound (fromIntegral duration) cycles
    in return $ AbsTaskState { property = prop, stage = MEM, task = Executed task stub }

executeInstr_ cycles  task@Task { taskInstr = PthreadMutexattrSetpshared (Con duration) } stub
  = let prop  =  constantBound (fromIntegral duration) cycles
    in return $ AbsTaskState { property = prop, stage = MEM, task = Executed task stub }

executeInstr_ cycles  task@Task { taskInstr = ShmOpen (Con duration) } stub
  = let prop  =  constantBound (fromIntegral duration) cycles
    in return $ AbsTaskState { property = prop, stage = MEM, task = Executed task stub }

executeInstr_ cycles  task@Task { taskInstr = ShmUnlink (Con duration) } stub
  = let prop  =  constantBound (fromIntegral duration) cycles
    in return $ AbsTaskState { property = prop, stage = MEM, task = Executed task stub }

executeInstr_ cycles  task@Task { taskInstr = Ftruncate (Con duration) } stub
  = let prop  =  constantBound (fromIntegral duration) cycles
    in return $ AbsTaskState { property = prop, stage = MEM, task = Executed task stub }

executeInstr_ cycles  task@Task { taskInstr = Mmap (Con duration) } stub
  = let prop  =  constantBound (fromIntegral duration) cycles
    in return $ AbsTaskState { property = prop, stage = MEM, task = Executed task stub }

executeInstr_ cycles  task@Task { taskInstr = Munmap (Con duration) } stub
  = let prop  =  constantBound (fromIntegral duration) cycles
    in return $ AbsTaskState { property = prop, stage = MEM, task = Executed task stub }

executeInstr_ cycles  task@Task { taskInstr = PthreadMutexInit (Con duration) } stub
  = let prop  =  constantBound (fromIntegral duration) cycles
    in return $ AbsTaskState { property = prop, stage = MEM, task = Executed task stub }

executeInstr_ cycles  task@Task { taskInstr = PthreadMutexattrDestroy (Con duration) } stub
  = let prop  =  constantBound (fromIntegral duration) cycles
    in return $ AbsTaskState { property = prop, stage = MEM, task = Executed task stub }

executeInstr_ cycles  task@Task { taskInstr = Fork (Con duration) } stub
  = let prop  =  constantBound (fromIntegral duration) cycles
    in return $ AbsTaskState { property = prop, stage = MEM, task = Executed task stub }

executeInstr_ cycles  task@Task { taskInstr = Waitpid (Con duration) } stub
  = let prop  =  constantBound (fromIntegral duration) cycles
    in return $ AbsTaskState { property = prop, stage = MEM, task = Executed task stub }

executeInstr_ cycles  task@Task { taskInstr = Generic  (Con duration) } stub
  = let prop  =  constantBound (fromIntegral duration) cycles
        StdVal sp = getRegStub stub R13
        StdVal fp = getRegStub stub R11
        stub' = setRegStub stub R13 (StdVal (sp+4))
        stub'' = setRegStub stub' R11 (StdVal (fp+4))
    in return $ AbsTaskState { property = prop, stage = MEM, task = Executed task stub }


executeInstr_ cycles  task@Task { taskInstr = Stmfd op1 (Mrg regList) } stub
  =  return $ AbsTaskState { property = executedALU cycles, stage = MEM,
                             task = Executed task stub }

executeInstr_ cycles  task@Task { taskInstr = Stmia op1 (Mrg regList) } stub
  =  return $ AbsTaskState { property = executedALU cycles, stage = MEM,
                             task = Executed task stub }


executeInstr_ cycles  task@Task { taskInstr = Ldmfd op1 (Mrg regList) } stub
  =  return $ AbsTaskState { property = executedALU cycles, stage = MEM,
                             task = Executed task stub }

executeInstr_ cycles  task@Task { taskInstr = i } stub
  = ioError (userError ("SEMANTICS UNKNOWN: unsupported instruction " ++ show i))

-- Reading an ALU source forgets a saved load address, but retains its value.
dataOperand :: Stubs -> Operand -> IO Value
dataOperand stub operand = case operand of
  Reg register -> pure $ case getRegStub stub register of
    MemVal (value,_) -> RegVal value
    value -> value
  Con value -> pure (RegVal (value,value))
  _ -> ioError (userError "SEMANTICS UNKNOWN: expected a register or immediate ALU source")

executeBitwise operation = executeBinaryWord (bitwiseWord operation)

executeBinaryWord operation cycles task stub destination left right = do
  operand <- dataOperand stub right
  let result = operation (fromValue (getRegStub stub left)) (fromValue operand)
  pure (AbsTaskState { property = executedALU cycles, stage = MEM,
                      task = Executed task (setRegStub stub destination (RegVal result)) })

executeConditionalMove cycles task stub destination operand yes no = do
  assigned <- dataOperand stub operand
  conditionalMove cycles task stub destination assigned yes no

executeImmediateShift operation cycles task stub destination source amount = do
  let supported = case operation of
        WordLSL -> amount >= 0 && amount <= 31
        _ -> amount >= 1 && amount <= 32
  unless supported $ ioError (userError "SEMANTICS UNKNOWN: unsupported immediate shift")
  let result = shiftWord operation (fromValue (getRegStub stub source)) amount
  pure (AbsTaskState { property = executedALU cycles, stage = MEM,
                      task = Executed task (setRegStub stub destination (RegVal result)) })

executeRegisterShift operation cycles task stub destination source count = do
  let result = registerShiftWord operation (fromValue (getRegStub stub source))
                   (fromValue (getRegStub stub count))
  pure (AbsTaskState { property = executedALU cycles, stage = MEM,
                      task = Executed task (setRegStub stub destination (RegVal result)) })

-- Pipeline overlap may reach a conditional branch before the frontier
-- checks for a preceding comparison. Keep that unsupported case explicit.
branchComparison :: Stubs -> Control
branchComparison stub = case getRegStub stub CPSR of
  CtrVal status -> status
  _ -> error "SEMANTICS UNKNOWN: conditional branch requires comparison flags"

-- An SWI transfers to an exception/system-call environment. No handler,
-- register/memory effect or timing contract is supplied by this model, so it
-- cannot be admitted as an ordinary instruction with no architectural writes.
-- The public stages check this before stable/infeasible execution shortcuts.
unsupportedSwi :: IO a
unsupportedSwi = ioError (userError
  "SEMANTICS UNKNOWN: software interrupt requires exception/system-call semantics")

-- A saved projection is a sparse set of register constraints. A missing key
-- in a feasible alternative is unrestricted, so disjunction retains only
-- common keys. Feasibility comes from the relation bits: forgetting a written
-- register can leave an enabled relation with an empty projection map.
joinFeasibleProjections :: Control -> [(Word32 -> Word32, Control -> Stubs)] -> Stubs
joinFeasibleProjections status alternatives =
  case [projection status | (possible,projection) <- alternatives,
                             possible (control status) == 1] of
    [] -> Map.empty
    first:rest -> List.foldl (Map.intersectionWith join) first rest

-- Comparison bits describe possible relations, not a single concrete CPSR.
-- When both predicate outcomes are possible, retain both the old destination
-- and the assigned value. Missing predicate information also admits both.
conditionalMove cycles task stub destination assigned yes no = do
  let possible = case getRegStub stub CPSR of
        CtrVal status -> (any (\f -> f (control status) == 1) yes,
                          any (\f -> f (control status) == 1) no)
        _ -> (True, True)
      old = getRegStub stub destination
      result = case possible of
        (True, False) -> assigned
        (False, True) -> old
        _ -> joinRegisterValue old assigned
  return $ AbsTaskState { property = executedALU cycles, stage = MEM,
                          task = Executed task (setRegStub stub destination result) }


-- Comparison projections describe values at the comparison, not values
-- subsequently assigned to those registers. Preserve the flags, but forget
-- stale destination constraints before overlaying a completed instruction.
memoryInstr_ _ Task { taskInstr = Swi _ } _ = unsupportedSwi
memoryInstr_ cycles task stub = do
  let written = writtenRegisters (taskInstr task)
      destinations = List.filter (`notElem` [R15,CPSR]) written
      clear (CtrVal status) =
        let prune = Map.filterWithKey (\reg _ -> canonicalRegister reg `notElem` destinations)
        in CtrVal status { lower = prune (lower status), lowersame = prune (lowersame status),
                          lessthan = prune (lessthan status), equal = prune (equal status),
                          greaterthan = prune (greaterthan status), higher = prune (higher status),
                          highersame = prune (highersame status), back = prune (back status) }
      clear value = value
      Registers file = taskRegisters task
      current = task { taskRegisters = Registers (fmap clear file) }
  completed <- memoryInstrRaw cycles current (Map.map clear stub)
  case completed of
    AbsTaskState { task = Done result } -> do
      -- A PC source operand (for example in STM's register list) must remain
      -- available until the data transfer finishes. It is not the successor
      -- PC. Ordinary instructions continue at their fetched next address;
      -- explicit PC writers and branches use the computed destination.
      target <- if branchInstr (taskInstr task) || R15 `elem` written
        then let (lo,hi) = fromValue (getReg (taskRegisters result) R15)
             in if lo == hi then pure lo
                else ioError (userError "CONTROL FLOW UNKNOWN: nonsingleton computed program counter")
        else pure (taskNextPc task)
      let file' = setReg (taskRegisters result) R15 (StdVal target)
      pure completed { task = Done result { taskRegisters = file', taskNextPc = target } }
    _ -> ioError (userError "PIPELINE UNKNOWN: memory stage did not complete its instruction")

writtenRegisters :: Instruction -> [RegisterName]
writtenRegisters = either (error . ("SEMANTICS UNKNOWN: " ++)) id . instructionWrites

-- An operand buffer contains reads as well as results. Reading a register
-- does not give this instruction ownership of its current architectural value
-- or metadata: an intervening store may already have invalidated its link to
-- memory. Commit only the instruction's actual writes into the rebased file.
-- Buffered results may themselves predate that store (CMP projections and a
-- skipped conditional MOV are examples). Forget their load links while keeping
-- every numeric value. Fresh LDR results are handled separately at MEM, where
-- their provenance is established against the current memory.
commitBufferedWrites :: Instruction -> Registers -> Stubs -> IO Registers
commitBufferedWrites instruction file stub = foldM commit file (writtenRegisters instruction)
  where
    commit current register = case Map.lookup (canonicalRegister register) stub of
      Nothing -> ioError (userError "SEMANTICS UNKNOWN: missing instruction result at retirement")
      Just value -> pure (setReg current register (forgetBufferedProvenance value))

forgetBufferedProvenance :: Value -> Value
forgetBufferedProvenance (MemVal (value,_)) = RegVal value
forgetBufferedProvenance (CtrVal status) =
  let forget = Map.map forgetBufferedProvenance
  in CtrVal status { lower = forget (lower status), lowersame = forget (lowersame status),
                    lessthan = forget (lessthan status), equal = forget (equal status),
                    greaterthan = forget (greaterthan status), higher = forget (higher status),
                    highersame = forget (highersame status), back = forget (back status) }
forgetBufferedProvenance value = value


memoryInstrRaw _ Task { taskInstr = Swi _ } _ = unsupportedSwi
memoryInstrRaw cycles task@Task { taskInstr = Str (Reg reg1) op2, taskRegisters = file, taskShared = m } stub
  = do
    let memval = case getRegStub stub reg1 of
                      MemVal val -> RegVal $ fst val
                      value -> value

    (_, addrs) <- readAddrsFrom stub op2
    file' <- removeFromBack file reg1 addrs

    mem' <- writeMemAddrArray addrs memval m

    let task' = task { taskRegisters = file', taskShared = mem' }

    return $ AbsTaskState { property = memoryExchange cycles, stage = WB, task = Done task'}


memoryInstrRaw _ Task { taskInstr = Strb _ _ } _ = memoryUnknown "byte stores require byte-lane semantics"
memoryInstrRaw _ Task { taskInstr = Strh _ _ } _ = memoryUnknown "halfword stores require byte-lane semantics"
memoryInstrRaw _ Task { taskInstr = Strsh _ _ } _ = memoryUnknown "unsupported partial-width store"

memoryInstrRaw cycles task@Task { taskInstr =  Ldr (Reg reg1) op2, taskRegisters = file, taskShared = m } stub
 = do
   (_, mem', fromMem, memAddrs) <- readValueFrom m stub op2

   stub' <- addToBack file stub reg1 fromMem memAddrs

   -- The loaded destination is the only write. Address/source operands must
   -- not restore older register contents or invalidated provenance.
   let file' = setReg file reg1 (getRegStub stub' reg1)
       task' = task { taskRegisters = file' , taskShared = mem' }

   return $ AbsTaskState { property = memoryExchange cycles, stage = WB, task = Done task'}


memoryInstrRaw _ Task { taskInstr = Ldrb _ _ } _ = memoryUnknown "byte loads require byte-lane semantics"
memoryInstrRaw _ Task { taskInstr = Ldrh _ _ } _ = memoryUnknown "halfword loads require byte-lane semantics"
memoryInstrRaw _ Task { taskInstr = Ldrsh _ _ } _ = memoryUnknown "signed halfword loads require byte-lane semantics"
memoryInstrRaw _ Task { taskInstr = Ldrls _ _ } _ = memoryUnknown "conditional load requires conditional memory semantics"
memoryInstrRaw _ Task { taskInstr = Ldmia _ _ } _ = memoryUnknown "this load-multiple form is unsupported by the execution frontend"

memoryInstrRaw cycles task@Task { taskInstr = Stmfd base (Mrg regs) } stub =
  storeMultiple True cycles task stub base regs

memoryInstrRaw cycles task@Task { taskInstr = Stmia base (Mrg regs) } stub =
  storeMultiple False cycles task stub base regs

memoryInstrRaw cycles task@Task { taskInstr = Ldmfd base (Mrg regs) } stub =
  loadMultiple cycles task stub base regs

memoryInstrRaw cycles t@Task { taskRegisters = file, taskMemory = m } stub
 = do
   file' <- commitBufferedWrites (taskInstr t) file stub
   let task' = t { taskRegisters = file' }
   return $ AbsTaskState { property = writeBack cycles, stage = WB, task = Done task' }


-- Unknown memory semantics must not silently discard a possible execution.
memoryUnknown :: String -> IO a
memoryUnknown message = ioError (userError ("MEMORY UNKNOWN: " ++ message))

-- The array stores aligned words. An interval denotes every integer between
-- its signed endpoints; an endpoint pair alone supplies no alignment fact.
wordInterval :: Value -> IO (Integer, Integer)
wordInterval value = case value of
  StdVal n -> pure (toInt32 n, toInt32 n)
  CharVal n -> pure (toInt32 n, toInt32 n)
  RegVal i -> interval i
  ConVal i -> interval i
  BackVal i -> interval i
  PtrVal i -> interval i
  PcVal i -> interval i
  LrVal i -> interval i
  SpVal i -> interval i
  MemVal (i, _) -> interval i
  Bottom -> memoryUnknown "uninitialized value used by a memory operation"
  _ -> memoryUnknown "unsupported nonnumeric memory value"
  where
    interval (a,b)
      | toInt32 a <= toInt32 b = pure (toInt32 a, toInt32 b)
      | otherwise = memoryUnknown "invalid signed value interval"

singletonWord :: Value -> IO Integer
singletonWord value = do
  (lo,hi) <- wordInterval value
  unless (lo == hi) $ memoryUnknown "multiple-register transfer requires a singleton base"
  pure lo

-- Validate arithmetic before converting to Word32, so a wrap or invalid
-- address cannot be clipped into a smaller set of possible stores.
checkedAddresses :: [Integer] -> IO [Word32]
checkedAddresses addresses = do
  when (List.null addresses) $ memoryUnknown "empty address set"
  unless (List.all (\a -> a >= 0 && a <= 4 * toInteger stackSize && a `mod` 4 == 0) addresses) $
    memoryUnknown "word access may be unaligned or outside modeled memory"
  pure (List.nub (List.map fromInteger addresses))

readAddrsFrom :: Stubs -> Operand -> IO (Stubs, [Word32])
readAddrsFrom stub operand = do
  addresses <- case operand of
    Con addr -> checkedAddresses [toInteger addr]
    Ind reg -> resolve reg 0 (0,0) 1
    Bas reg offset -> resolve reg offset (0,0) 1
    BasShift base (Reg index) -> do
      indices <- wordInterval (getRegStub stub index)
      resolve base 0 indices 1
    BasShift base (ArithShiftL index bits) -> do
      unless (bits >= 0 && bits <= 31) $ memoryUnknown "unsupported address shift"
      indices@(lo,hi) <- wordInterval (getRegStub stub index)
      let scale = 2 ^ bits
      unless (lo * scale >= -(2^31) && hi * scale < 2^31) $
        memoryUnknown "address index shift may wrap"
      resolve base 0 indices scale
    _ -> memoryUnknown "unsupported address operand"
  pure (stub, addresses)
  where
    resolve reg offset (lo,hi) scale = do
      (baseLo,baseHi) <- wordInterval (getRegStub stub reg)
      -- A non-singleton contiguous base range includes unaligned addresses.
      unless (baseLo == baseHi) $ memoryUnknown "base interval does not establish word alignment"
      let first = baseLo + offset + lo * scale
          final = baseLo + offset + hi * scale
      unless (first >= 0 && final <= 4 * toInteger stackSize && lo <= hi) $
        memoryUnknown "address range escapes modeled memory"
      unless (lo == hi || scale `mod` 4 == 0) $
        memoryUnknown "index interval does not establish word alignment"
      checkedAddresses [baseLo + offset + index * scale | index <- [lo..hi]]

-- ARM register lists transfer in register-number order, regardless of syntax.
multipleOperands :: Stubs -> Operand -> [RegisterName] -> IO (RegisterName, Bool, Integer, [RegisterName])
multipleOperands stub operand input = do
  (reg, writeback) <- case operand of
    Reg r -> pure (canonicalRegister r, False)
    Aut (Reg r) -> pure (canonicalRegister r, True)
    _ -> memoryUnknown "unsupported multiple-register base operand"
  let regs = List.sortOn fromEnum (List.map canonicalRegister input)
  unless (not (List.null regs) && not (List.elem CPSR regs) && reg /= CPSR &&
          List.length regs == List.length (List.nub regs)) $
    memoryUnknown "invalid multiple-register list"
  when (writeback && List.elem reg regs) $
    memoryUnknown "base register in writeback transfer list"
  address <- singletonWord (getRegStub stub reg)
  pure (reg, writeback, address, regs)

storeMultiple descending cycles task stub base input = do
  (reg, writeback, address, regs) <- multipleOperands stub base input
  let width = 4 * toInteger (List.length regs)
      start = if descending then address - width else address
      final = if descending then address - width else address + width
  addresses <- checkedAddresses [start + 4 * i | i <- [0 .. toInteger (List.length regs) - 1]]
  memory' <- foldM (\memory (at,r) -> writeMemWord memory at (getRegStub stub r))
                   (taskShared task) (List.zip addresses regs)
  file <- removeFromBack (taskRegisters task) reg addresses
  let updated = if writeback then setRegStub stub reg (StdVal (fromInteger final)) else stub
  file' <- commitBufferedWrites (taskInstr task) file updated
  let -- The legacy stack mirror is not an authority for saved values.
      result = task { taskRegisters = file', taskShared = memory' { stack = emptyStack } }
  pure (AbsTaskState { property = memoryExchange cycles, stage = WB, task = Done result })

loadMultiple cycles task stub base input = do
  (reg, writeback, address, regs) <- multipleOperands stub base input
  addresses <- checkedAddresses [address + 4 * i | i <- [0 .. toInteger (List.length regs) - 1]]
  loaded <- foldM (\values (at,r) -> do
                    (value,_) <- readMemWord (taskShared task) at
                    -- Saved entry registers can be uninitialized. Restoring
                    -- one must preserve every possible word, not pass Bottom
                    -- to arithmetic that might interpret it as zero. An
                    -- unknown control target cannot be followed by this model.
                    restored <- case value of
                      Bottom | r == R15 -> memoryUnknown "uninitialized load-multiple control target"
                             | otherwise -> pure (RegVal (fromInteger (-(2^31)), fromInteger (2^31 - 1)))
                      _ -> wordInterval value >> pure value
                    pure (setRegStub values r restored)) stub (List.zip addresses regs)
  let final = address + 4 * toInteger (List.length regs)
      updated = if writeback then setRegStub loaded reg (StdVal (fromInteger final)) else loaded
  file <- commitBufferedWrites (taskInstr task) (taskRegisters task) updated
  let result = task { taskRegisters = file, taskShared = (taskShared task) { stack = emptyStack } }
  pure (AbsTaskState { property = memoryExchange cycles, stage = WB, task = Done result })


readValueFrom
  :: SharedMemory
  ->  Stubs
  ->  Operand
  ->  IO (Stubs, SharedMemory, Value, [Word32])

readValueFrom m stub op2
  = do
    (stub', addrs) <- readAddrsFrom stub  op2
    (val, m') <- readMemAddrArray addrs [] Bottom m
    return (stub', m', val, addrs)



-- A store changes memory, not the numeric value of registers loaded earlier.
-- Invalidate their memory links in every saved comparison projection too.
invalidateMemoryLink :: [Word32] -> Value -> Value
invalidateMemoryLink addresses (MemVal (value, origins))
  | not (List.null (List.intersect addresses origins)) = RegVal value
invalidateMemoryLink addresses (CtrVal status) =
  let clear = Map.map (invalidateMemoryLink addresses)
  in CtrVal status { lower = clear (lower status), lowersame = clear (lowersame status),
                    lessthan = clear (lessthan status), equal = clear (equal status),
                    greaterthan = clear (greaterthan status), higher = clear (higher status),
                    highersame = clear (highersame status), back = clear (back status) }
invalidateMemoryLink _ value = value

removeFromBack :: Registers -> RegisterName -> [Word32] -> IO Registers
removeFromBack (Registers values) _ addresses =
  pure (Registers (fmap (invalidateMemoryLink addresses) values))

-- A fresh load always describes the current cell, even if an earlier load
-- from the same address survives in a comparison's backward projection.
addToBack :: Registers -> Stubs -> RegisterName -> Value -> [Word32] -> IO Stubs
addToBack _ stub reg value addresses = do
  (lo,hi) <- wordInterval value
  pure (setRegStub stub reg (MemVal ((fromInteger lo, fromInteger hi), addresses)))

writeMemAddrArray :: [Address] -> Value -> SharedMemory -> IO SharedMemory
writeMemAddrArray addresses value memory = writeMemWords memory addresses value

readMemAddrArray :: [Address] -> [Address] -> Value -> SharedMemory -> IO (Value, SharedMemory)
readMemAddrArray addresses _ _ memory = do
  when (List.null addresses) $ memoryUnknown "empty load address set"
  intervals <- mapM (\address -> readMemWord memory address >>= wordInterval . fst) addresses
  let lo = List.minimum (List.map fst intervals)
      hi = List.maximum (List.map snd intervals)
  pure (RegVal (fromInteger lo, fromInteger hi), memory)


data Condition = LessThan | Equal | GreaterThan | LowerThan | HigherThan

backwards' :: Control ->  Control

backwards' c@Control{ lessthan, equal, greaterthan, lower, higher }
  = if lessthan /= bottom
       then let cpsr = setControlLT (control c)  in c { control = cpsr }
    else if equal /= bottom
       then let cpsr = setControlEQ (control c)  in c { control = cpsr }
    else if greaterthan /= bottom
       then let cpsr = setControlGT (control c)  in c { control = cpsr }
    else if lower /= bottom
       then let cpsr = setControlLO (control c)  in c { control = cpsr }
    else if higher /= bottom
       then let cpsr = setControlHI (control c)  in c { control = cpsr }
    else c

backwards'' :: [(Int, Stubs)] -> Control -> Control
backwards'' pairs c
  = let  f g cpsr = g cpsr
         k s = List.all (==bottom) (Map.elems s)
         update c@Control{ control = ctr } (0, lt) = if k lt then c else c { control = f setControlLT ctr }
         update c@Control{ control = ctr } (1, eq) = if k eq then c else c { control = f setControlEQ ctr }
         update c@Control{ control = ctr } (2, gt) = if k gt then c else c { control = f setControlGT ctr }
         update c@Control{ control = ctr } (3, lo) = if k lo then c else c { control = f setControlLO ctr }
         update c@Control{ control = ctr } (4, hi) = if k hi then c else c { control = f setControlHI ctr }
    in List.foldl update c pairs


backwards
  :: [(Condition, Bool)]
  ->  Control
  ->  Control

backwards pairs ctr
  = let back c (LessThan, False) = c { lessthan = bottom }
        back c (LessThan, True) = let cpsr = setControlLT (control c)  in c { control = cpsr }

        back c (Equal, False) = c { equal = bottom }
        back c (Equal, True) = let cpsr = setControlEQ (control c)  in c { control = cpsr }

        back c (GreaterThan, False) = c { greaterthan = bottom }
        back c (GreaterThan, True) = let cpsr = setControlGT (control c)  in c { control = cpsr }

        back c (LowerThan, False) = c { lower = bottom }
        back c (LowerThan, True) = let cpsr = setControlLO (control c)  in c { control = cpsr }

        back c (HigherThan, False) = c { higher = bottom }
        back c (HigherThan, True) = let cpsr = setControlHI (control c)  in c { control = cpsr }

    in List.foldl back ctr pairs

