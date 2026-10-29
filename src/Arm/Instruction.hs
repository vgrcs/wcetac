----------------------------------------------------------------------
-- FILE:              Instruction.hs
-- DATE:              2/6/2001
-- PROJECT:           HARM (was VARM (Virtual ARM)), for CSE240 Spring 2001
-- LANGUAGE PLATFORM: HUGS
-- OS PLATFORM:       RedHat Linux 6.2
-- AUTHOR:            Jeffrey A. Meunier
-- EMAIL:             jeffm@cse.uconn.edu
-- MAINTAINER:        Alex Mason
-- EMAIL:             axman6@gmail.com
----------------------------------------------------------------------



module Arm.Instruction
where



----------------------------------------------------------------------
-- Standard libraries.
----------------------------------------------------------------------
import Data.Word
import Data.List


----------------------------------------------------------------------
-- Local libraries.
----------------------------------------------------------------------
import Arm.Operand
import Arm.RegisterName


----------------------------------------------------------------------
-- Instruciton data type.
----------------------------------------------------------------------
data Instruction
  = Add   Operand Operand Operand
  | And   Operand Operand Operand
  | B     Operand
  | Beq   Operand
  | Bgt   Operand
  | Bic   Operand Operand Operand
  | Bl    Operand
  | Blt   Operand
  | Bx    Operand
  | Bne   Operand
  | Bge   Operand
  | Ble   Operand
  | Bls   Operand
  | Blo   Operand
  | Bhs   Operand
  | Bhi   Operand
  | Bcc   Operand
  | Adr   Operand Operand
  | Cmp   Operand Operand
  | Eor   Operand Operand Operand
  | Ldmia Operand Operand
  | Ldmfd Operand Operand
  | Ldr   Operand Operand
  | Ldrls Operand Operand
  | Ldrb  Operand Operand
  | Ldrh  Operand Operand
  | Ldrsh Operand Operand
  | Mov   Operand Operand
  | Movlt Operand Operand
  | Movne Operand Operand
  | Moveq Operand Operand
  | Movge Operand Operand
  | Movls Operand Operand
  | Movhi Operand Operand
  | Movcs Operand Operand
  | Movcc Operand Operand
  | Mvn   Operand Operand
  | Mul   Operand Operand Operand
  | SMul  Operand Operand Operand Operand
  | Orr   Operand Operand Operand
  | Stmfd Operand Operand
  | Stmia Operand Operand
  | Str   Operand Operand
  | Strb  Operand Operand
  | Strh  Operand Operand
  | Strsh Operand Operand
  | Sub   Operand Operand Operand
  | Rsb   Operand Operand Operand
  | Swi   Operand
  | Nop
  | Ann1  Operand
  | Ann2  Operand Operand
  | Ann3  Operand Operand Operand

  | Printf Operand
  | Const Operand
  | PThreadCreate Operand
  | PThreadExit Operand
  | Exit Operand

  | PthreadMutexLock Operand
  | PthreadCondWait Operand
  | PthreadMutexUnlock Operand
  | PthreadMutexDestroy Operand
  | PthreadCondSignal Operand
  | PthreadMutexattrInit Operand
  | PthreadMutexattrSetpshared Operand
  | ShmOpen Operand
  | ShmUnlink Operand
  | Ftruncate Operand
  | Mmap Operand
  | Munmap Operand
  | PthreadMutexInit Operand
  | PthreadMutexattrDestroy  Operand
  | Fork Operand
  | Waitpid Operand
  | Generic Operand
  deriving Eq


instance Show Instruction where
  show (Add   op1 op2 op3) = "add   " ++ show op1 ++ ", " ++ show op2 ++ ", " ++ show op3
  show (And   op1 op2 op3) = "and   " ++ show op1 ++ ", " ++ show op2 ++ ", " ++ show op3
  show (B     op1)         = "b     " ++ show op1
  show (Beq   op1)         = "beq   " ++ show op1
  show (Bgt   op1)         = "bgt   " ++ show op1
  show (Bic   op1 op2 op3) = "bic   " ++ show op1 ++ ", " ++ show op2 ++ ", " ++ show op3
  show (Bl    op1)         = "bl    " ++ show op1
  show (Blt   op1)         = "blt   " ++ show op1
  show (Bx    op1)         = "bx    " ++ show op1
  show (Bne   op1)         = "bne   " ++ show op1
  show (Bge   op1)         = "bge   " ++ show op1
  show (Ble   op1)         = "ble   " ++ show op1
  show (Blo   op1)         = "blo   " ++ show op1
  show (Bls   op1)         = "bls   " ++ show op1
  show (Bhi   op1)         = "bhi   " ++ show op1
  show (Bhs   op1)         = "bhs   " ++ show op1
  show (Bcc   op1)         = "bcc   " ++ show op1
  show (Cmp   op1 op2)     = "cmp   " ++ show op1 ++ ", " ++ show op2
  show (Eor   op1 op2 op3) = "eor   " ++ show op1 ++ ", " ++ show op2 ++ ", " ++ show op3
  show (Ldmia op1 op2)     = "ldmia " ++ show op1 ++ ", " ++ show op2
  show (Ldmfd op1 op2)     = "ldmfd " ++ show op1 ++ ", " ++ show op2
  show (Ldr   op1 op2)     = "ldr   " ++ show op1 ++ ", " ++ show op2
  show (Ldrls op1 op2)     = "ldrls " ++ show op1 ++ ", " ++ show op2
  show (Ldrb  op1 op2)     = "ldrb  " ++ show op1 ++ ", " ++ show op2
  show (Ldrh  op1 op2)     = "ldrh  " ++ show op1 ++ ", " ++ show op2
  show (Ldrsh op1 op2)     = "ldrsh " ++ show op1 ++ ", " ++ show op2
  show (Mov   op1 op2)     = "mov   " ++ show op1 ++ ", " ++ show op2
  show (Movlt op1 op2)     = "movlt " ++ show op1 ++ ", " ++ show op2
  show (Movne op1 op2)     = "movne " ++ show op1 ++ ", " ++ show op2
  show (Movge op1 op2)     = "movge " ++ show op1 ++ ", " ++ show op2
  show (Moveq op1 op2)     = "moveq " ++ show op1 ++ ", " ++ show op2
  show (Movls op1 op2)     = "movls " ++ show op1 ++ ", " ++ show op2
  show (Movcs op1 op2)     = "movcs " ++ show op1 ++ ", " ++ show op2
  show (Movhi op1 op2)     = "movhi " ++ show op1 ++ ", " ++ show op2
  show (Movcc op1 op2)     = "movcc " ++ show op1 ++ ", " ++ show op2
  show (Mvn   op1 op2)     = "mvn   " ++ show op1 ++ ", " ++ show op2
  show (Mul   op1 op2 op3) = "mul   " ++ show op1 ++ ", " ++ show op2 ++ ", " ++ show op3
  show (SMul  op1 op2 op3 op4) = "smul  " ++ show op1 ++ ", " ++ show op2 ++ ", " ++ show op3 ++ ", " ++ show op4
  show (Orr   op1 op2 op3) = "orr   " ++ show op1 ++ ", " ++ show op2 ++ ", " ++ show op3
  show (Stmfd op1 op2)     = "stmfd " ++ show op1 ++ ", " ++ show op2
  show (Stmia op1 op2)     = "stmia " ++ show op1 ++ ", " ++ show op2
  show (Str   op1 op2)     = "str   " ++ show op1 ++ ", " ++ show op2
  show (Strb  op1 op2)     = "strb  " ++ show op1 ++ ", " ++ show op2
  show (Strh  op1 op2)     = "strh  " ++ show op1 ++ ", " ++ show op2
  show (Sub   op1 op2 op3) = "sub   " ++ show op1 ++ ", " ++ show op2 ++ ", " ++ show op3
  show (Rsb   op1 op2 op3) = "rsb   " ++ show op1 ++ ", " ++ show op2 ++ ", " ++ show op3
  show (Swi   op1)         = "swi   " ++ show op1
  show (Nop)               = "nop   "
  show (Printf op1)        = "bl printf " ++ show op1
  show (PThreadCreate op1) = "bl pthread_create " ++ show op1
  show (PThreadExit op1)   = "bl pthread_exit " ++ show op1
  show (Exit op1)          = "bl exit " ++ show op1
  show (PthreadMutexLock op1) = "bl pthread_mutex_lock " ++ show op1
  show (PthreadCondWait op1) = "bl pthread_cond_wait " ++ show op1
  show (PthreadMutexUnlock op1) = "bl pthread_mutex_unlock " ++ show op1
  show (PthreadMutexDestroy op1) = "bl pthread_mutex_destroy " ++ show op1
  show (PthreadCondSignal op1) = "bl pthread_cond_signal " ++ show op1
  show (PthreadMutexattrInit op1) = "bl pthread_mutexattr_init " ++ show op1
  show (PthreadMutexattrSetpshared op1) = "bl pthread_mutexattr_setshared " ++ show op1
  show (ShmOpen op1) = "bl shm_open " ++ show op1
  show (ShmUnlink op1) = "bl shm_unlink " ++ show op1
  show (Ftruncate op1) = "bl ftruncate " ++ show op1
  show (Mmap op1) = "bl mmap " ++ show op1
  show (Munmap op1) = "bl munmap " ++ show op1
  show (PthreadMutexInit op1) = "bl pthread_mutex_init " ++ show op1
  show (PthreadMutexattrDestroy  op1) = "bl pthread_mutexattr_destroy " ++ show op1
  show (Fork op1) = "bl fork " ++ show op1
  show (Waitpid op1) = "bl waitpid " ++ show op1
  show (Generic op1) = "bl __system " ++ show op1
  show (Adr op1 op2) = "adr   " ++ show op1 ++ ", " ++ show op2
  show (Ann1 _ )     = "annotation"
  show (Ann2 _ _)    = "annotation"
  show (Ann3 _ _ _)  = "annotation"


-- | One operand contract for ALU dependency tracking and execution.  The
-- dependencies include destinations because the pipeline reserves all registers
-- in the instruction's stub, and predicated writes must retain the old value.
-- CPSR occurs only as implicit control state, never as a numeric operand.
data AluOperands = AluOperands
  { aluDependencies :: [RegisterName]
  , aluDestinations :: [RegisterName]
  } deriving (Eq, Show)

-- | Nothing identifies a non-ALU instruction; a recognized but unsupported ALU
-- form carries an explanation.  Encoding roundtrips are a separate obligation:
-- the historical representation can express forms absent from these semantics.
aluOperands :: Instruction -> Maybe (Either String AluOperands)
aluOperands instruction = case instruction of
  Add a b c -> Just (binary a b c)
  Sub a b c -> Just (binary a b c)
  Rsb a b c -> Just (binary a b c)
  And a b c -> Just (binary a b c)
  Orr a b c -> Just (binary a b c)
  Eor a b c -> Just (binary a b c)
  Bic a b c -> Just (binary a b c)
  Mul a b c -> Just $ do
    destination <- numericRegister a
    left <- numericRegister b
    right <- numericRegister c
    pure (operands [destination, left, right] [destination])
  SMul a b c d -> Just $ do
    low <- numericRegister a
    high <- numericRegister b
    left <- numericRegister c
    right <- numericRegister d
    if low == high
      then Left "long multiply requires distinct destination registers"
      else pure (operands [low, high, left, right] [low, high])
  Mov a b -> Just $ do
    destination <- numericRegister a
    source <- moveSource b
    pure (operands (destination : source) [destination])
  Mvn a b -> Just (unary False a b)
  Movlt a b -> Just (unary True a b)
  Movne a b -> Just (unary True a b)
  Moveq a b -> Just (unary True a b)
  Movls a b -> Just (unary True a b)
  Movhi a b -> Just (unary True a b)
  Movge a b -> Just (unary True a b)
  Movcs _ _ -> Just (Left "MOVCS predicate is unsupported")
  Movcc _ _ -> Just (Left "MOVCC predicate is unsupported")
  Cmp a b -> Just $ do
    left <- numericRegister a
    right <- registerOrConstant b
    if R15 `elem` (left : right)
      then Left "PC comparison projection is unsupported"
      else pure (operands (left : right ++ [CPSR]) [CPSR])
  _ -> Nothing
  where
    canonical = nub . map canonicalRegister
    operands dependencies destinations =
      AluOperands (canonical dependencies) (canonical destinations)

    numericRegister (Reg register)
      | canonicalRegister register /= CPSR = Right (canonicalRegister register)
      | otherwise = Left "CPSR cannot be a numeric ALU operand or destination"
    numericRegister _ = Left "ALU register operand is required"

    registerOrConstant (Con _) = Right []
    registerOrConstant operand@(Reg _) = (:[]) <$> numericRegister operand
    registerOrConstant _ = Left "ALU source must be a register or constant"

    binary a b c = do
      destination <- numericRegister a
      left <- numericRegister b
      right <- registerOrConstant c
      pure (operands (destination : left : right) [destination])

    unary conditional a b = do
      destination <- numericRegister a
      source <- registerOrConstant b
      let control = if conditional then [CPSR] else []
      pure (operands (destination : source ++ control) [destination])

    moveSource (ArithShiftL register amount) = immediateShift register amount 0 31
    moveSource (BinShiftL register amount) = immediateShift register amount 0 31
    moveSource (ArithShiftR register amount) = immediateShift register amount 1 32
    moveSource (BinShiftR register amount) = immediateShift register amount 1 32
    moveSource (ArithRegShiftL value amount) = registerShift value amount
    moveSource (ArithRegShiftR value amount) = registerShift value amount
    moveSource operand = registerOrConstant operand

    immediateShift register amount lo hi
      | amount < lo || amount > hi = Left "MOV immediate shift amount is unsupported"
      | otherwise = (:[]) <$> numericRegister (Reg register)
    registerShift value amount = do
      valueRegister <- numericRegister (Reg value)
      amountRegister <- numericRegister (Reg amount)
      pure [valueRegister, amountRegister]

-- | Architectural writes shared by retirement and control-boundary admission.
-- An operand buffer also contains reads; those do not confer write ownership.
-- Conditional destinations are possible writes and remain boundaries even
-- when a particular represented predicate later proves them unchanged.
instructionWrites :: Instruction -> Either String [RegisterName]
instructionWrites instruction = case aluOperands instruction of
  Just result -> aluDestinations <$> result
  Nothing -> Right (nub (map canonicalRegister (writes instruction)))
  where
    one (Reg register) = [register]
    one _ = []
    base (Aut (Reg register)) = [register]
    base _ = []
    writes (Ldr destination _) = one destination
    writes (Ldrb destination _) = one destination
    writes (Ldrh destination _) = one destination
    writes (Ldrsh destination _) = one destination
    writes (Stmfd operand _) = base operand
    writes (Stmia operand _) = base operand
    writes (Ldmfd operand (Mrg registers)) = base operand ++ registers
    writes (B _) = [R15]
    writes (Bl _) = [R14,R15]
    writes (Generic _) = [R13,R11]
    writes (Beq _) = [CPSR,R15]
    writes (Bne _) = [CPSR,R15]
    writes (Bgt _) = [CPSR,R15]
    writes (Bge _) = [CPSR,R15]
    writes (Ble _) = [CPSR,R15]
    writes (Blt _) = [CPSR,R15]
    writes (Blo _) = [CPSR,R15]
    writes (Bls _) = [CPSR,R15]
    writes (Bhi _) = [CPSR,R15]
    writes (Bhs _) = [CPSR,R15]
    writes _ = []

-- Malformed ALU forms retain their own boundary until ordinary instruction
-- admission reports Unknown; graph reduction must not hide that obligation.
mayWriteProgramCounter :: Instruction -> Bool
mayWriteProgramCounter = either (const True) (elem R15) . instructionWrites

-- | Registers reserved/read by an instruction.  ALU users share the same
-- admitted operand forms as execution instead of separate incomplete patterns.
names :: Instruction -> [RegisterName]
names instruction = case aluOperands instruction of
  Just (Right operands) -> aluDependencies operands
  Just (Left reason) -> error ("SEMANTICS UNKNOWN: " ++ reason ++ ": " ++ show instruction)
  Nothing -> nub (map canonicalRegister (legacyNames instruction))

legacyNames :: Instruction -> [RegisterName]
legacyNames (Beq _) = [CPSR]
legacyNames (Bne _) = [CPSR]
legacyNames (Bge _) = [CPSR]
legacyNames (Ble _) = [CPSR]
legacyNames (Bgt _) = [CPSR]
legacyNames (Blt _) = [CPSR]
legacyNames (Blo _) = [CPSR]
legacyNames (Bls _) = [CPSR]
legacyNames (Bhi _) = [CPSR]
legacyNames (Bhs _) = [CPSR]
legacyNames (Bx (Reg reg1)) = [reg1]
legacyNames (B _) = []
legacyNames (Bl _) = []
legacyNames (Str (Reg reg1) (Ind reg2))  = nub [reg1, reg2]
legacyNames (Str (Reg reg1) (Bas reg2 _))  = nub [reg1, reg2]
legacyNames (Strh (Reg reg1) (Bas reg2 _))  = nub [reg1, reg2]
legacyNames (Strh (Reg reg1) (Ind reg2))  = nub [reg1, reg2]
legacyNames (Str (Reg reg1) (BasShift baseReg (ArithShiftL shiftReg bits)))  = nub [reg1, baseReg, shiftReg]
legacyNames (Strb (Reg reg1) (BasShift baseReg (Reg shiftReg)))  = nub [reg1, baseReg, shiftReg]
legacyNames (Strb (Reg reg1) (Bas baseReg _))  = nub [reg1, baseReg]
legacyNames (Strb (Reg reg1) (Ind reg2))  = nub [reg1, reg2]
legacyNames (Swi _)  = []
legacyNames (Nop)  = []
legacyNames (Printf _)  = []
legacyNames (PThreadCreate _)  = []
legacyNames (PThreadExit _)  = []
legacyNames (Exit _)  = []
legacyNames (Ldr (Reg reg1) (Con _)) = [reg1]
legacyNames (Ldr (Reg reg1) (Ind reg2)) = nub [reg1, reg2]
legacyNames (Ldr (Reg reg1) (Bas reg2 _)) = nub [reg1, reg2]
legacyNames (Ldr (Reg reg1) (Aut (Bas reg2 _))) = nub [reg1, reg2]
legacyNames (Ldr (Reg reg1) (BasShift r1 (ArithShiftL r2 _))) = nub [reg1, r1, r2]
legacyNames (Ldr (Reg reg1) (BasShift r1 (ArithShiftR r2 _))) = nub [reg1, r1, r2]
legacyNames (Ldr (Reg reg1) (BasShift r1 (BinShiftL r2 _))) = nub [reg1, r1, r2]
legacyNames (Ldr (Reg reg1) (BasShift r1 (BinShiftR r2 _))) = nub [reg1, r1, r2]
legacyNames (Ldr (Reg reg1) (BasShift r1 (Reg r2))) = nub [reg1, r1, r2]

legacyNames (Ldrb (Reg reg1) (Con _)) = [reg1]
legacyNames (Ldrb (Reg reg1) (Ind reg2)) = nub [reg1, reg2]
legacyNames (Ldrb (Reg reg1) (Bas reg2 _)) = nub [reg1, reg2]
legacyNames (Ldrb (Reg reg1) (Aut (Bas reg2 _))) = nub [reg1, reg2]
legacyNames (Ldrb (Reg reg1) (BasShift r1 (ArithShiftL r2 _))) = nub [reg1, r1, r2]
legacyNames (Ldrb (Reg reg1) (BasShift r1 (ArithShiftR r2 _))) = nub [reg1, r1, r2]
legacyNames (Ldrb (Reg reg1) (BasShift r1 (BinShiftL r2 _))) = nub [reg1, r1, r2]
legacyNames (Ldrb (Reg reg1) (BasShift r1 (BinShiftR r2 _))) = nub [reg1, r1, r2]
legacyNames (Ldrb (Reg reg1) (BasShift r1 (Reg r2))) = nub [reg1, r1, r2]

legacyNames (Ldrh (Reg reg1) (Con _)) = [reg1]
legacyNames (Ldrh (Reg reg1) (Ind reg2)) = nub [reg1, reg2]
legacyNames (Ldrh (Reg reg1) (Bas reg2 _)) = nub [reg1, reg2]
legacyNames (Ldrh (Reg reg1) (Aut (Bas reg2 _))) = nub [reg1, reg2]
legacyNames (Ldrh (Reg reg1) (BasShift r1 (ArithShiftL r2 _))) = nub [reg1, r1, r2]
legacyNames (Ldrh (Reg reg1) (BasShift r1 (ArithShiftR r2 _))) = nub [reg1, r1, r2]
legacyNames (Ldrh (Reg reg1) (BasShift r1 (BinShiftL r2 _))) = nub [reg1, r1, r2]
legacyNames (Ldrh (Reg reg1) (BasShift r1 (BinShiftR r2 _))) = nub [reg1, r1, r2]
legacyNames (Ldrh (Reg reg1) (BasShift r1 (Reg r2))) = nub [reg1, r1, r2]

legacyNames (Ldrsh (Reg reg1) (Bas reg2 _)) =  nub  ([reg1, reg2])
legacyNames (Stmfd (Aut (Reg r)) (Mrg regList)) = r : regList
legacyNames (Stmfd (Reg r) (Mrg regList)) = r : regList
legacyNames (Stmia (Aut (Reg r)) (Mrg regList)) = r : regList
legacyNames (Stmia (Reg r) (Mrg regList)) = r : regList
legacyNames (Ldmfd (Aut (Reg r)) (Mrg regList)) = r : regList
legacyNames (Ldmfd (Reg r) (Mrg regList)) = r : regList

legacyNames (PthreadMutexLock  _) = []
legacyNames (PthreadCondWait  _) = []
legacyNames (PthreadMutexUnlock  _) = []
legacyNames (PthreadMutexDestroy  _) = []
legacyNames (PthreadCondSignal  _) = []
legacyNames (PthreadMutexattrInit  _) = []
legacyNames (PthreadMutexattrSetpshared  _) = []
legacyNames (ShmOpen  _) = []
legacyNames (ShmUnlink  _) = []
legacyNames (Ftruncate  _) = []
legacyNames (Mmap  _) = []
legacyNames (Munmap  _) = []
legacyNames (PthreadMutexInit  _) = []
legacyNames (PthreadMutexattrDestroy   _) = []
legacyNames (Fork  _) = []
legacyNames (Waitpid  _) = []
legacyNames (Generic  _) = [R13,R11]



legacyNames other = error $ "SEMANTICS UNKNOWN: unsupported dependency operands for " ++ show other


accessMemory ::
  Instruction
  -> Bool

accessMemory (Str _ _) = True
accessMemory (Ldr _ _) = True
accessMemory (Stmfd _ _) = True
accessMemory (Ldmfd _ _) =  True
accessMemory _ = False


complInstr (Bgt a) = (Ble a)
complInstr (Ble a) = (Bgt a)

complInstr (Blt a) = (Bge a)
complInstr (Bge a) = (Blt a)

complInstr (Beq a) = (Bne a)
complInstr (Bne a) = (Beq a)

----------------------------------------------------------------------
-- eof
----------------------------------------------------------------------
