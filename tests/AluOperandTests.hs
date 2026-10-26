module AluOperandTests (runAluOperandTests) where

import Control.Exception (SomeException, displayException, evaluate, try)
import Control.Monad (forM_, unless)
import Data.List (isInfixOf)
import qualified Data.Map as Map
import Analyzer.ARM5StagePipeline (writtenRegisters)
import Analyzer.Lattice (Lattice(bottom))
import Analyzer.PipelineModel (FiveStagePipeline(executeInstr), WCET, operators)
import Arm.Decoder (decode)
import Arm.Encoder (encode)
import Arm.Instruction
import Arm.Operand
import Arm.Pipeline (AbsTaskState, Cost(emptyCost), InstructionOccurrence(..), Task(..))
import Arm.RegisterName

check :: String -> Bool -> IO ()
check description condition = unless condition (fail description)

-- Expected dependencies and writes are stated independently of the contract.
-- Destinations are dependencies too: they reserve pipeline hazards and retain
-- the old value when a predicated assignment is not taken.
acceptedCases :: [(Instruction, [RegisterName], [RegisterName])]
acceptedCases =
  [ (constructor (Reg R0) (Reg R1) (Reg R2), [R0,R1,R2], [R0])
  | constructor <- binaryConstructors ] ++
  [ (constructor (Reg R0) (Reg R1) (Con 7), [R0,R1], [R0])
  | constructor <- binaryConstructors ] ++
  [ (constructor (Reg SL) (Reg R10) (Reg FP), [R10,R11], [R10])
  | constructor <- binaryConstructors ] ++
  [ (constructor (Reg R0) (Reg R1), [R0,R1,CPSR], [R0])
  | constructor <- predicatedConstructors ] ++
  [ (constructor (Reg R0) (Con 7), [R0,CPSR], [R0])
  | constructor <- predicatedConstructors ] ++
  [ (constructor (Reg SP) (Reg R13), [R13,CPSR], [R13])
  | constructor <- predicatedConstructors ] ++
  [ (Mul (Reg R0) (Reg R1) (Reg R2), [R0,R1,R2], [R0])
  , (Mul (Reg IP) (Reg R12) (Reg LR), [R12,R14], [R12])
  , (SMul (Reg R0) (Reg R1) (Reg R2) (Reg R3), [R0,R1,R2,R3], [R0,R1])
  , (SMul (Reg SL) (Reg FP) (Reg R10) (Reg IP), [R10,R11,R12], [R10,R11])
  , (Mov (Reg R0) (Con 7), [R0], [R0])
  , (Mov (Reg R0) (Reg R1), [R0,R1], [R0])
  , (Mov (Reg LR) (Reg R14), [R14], [R14])
  , (Mvn (Reg R0) (Con 7), [R0], [R0])
  , (Mvn (Reg R0) (Reg R1), [R0,R1], [R0])
  , (Mvn (Reg FP) (Reg R11), [R11], [R11])
  , (Cmp (Reg R1) (Con 7), [R1,CPSR], [CPSR])
  , (Cmp (Reg R1) (Reg R2), [R1,R2,CPSR], [CPSR])
  , (Cmp (Reg SL) (Reg R10), [R10,CPSR], [CPSR])
  , (Mov (Reg R0) (Reg PC), [R0,R15], [R0])
  , (Mov (Reg PC) (Reg R1), [R15,R1], [R15])
  , (Add (Reg PC) (Reg LR) (Reg PC), [R15,R14], [R15])
  , (Movne (Reg PC) (Reg PC), [R15,CPSR], [R15])
  ] ++
  [ (Mov (Reg R0) (shift R1 amount), [R0,R1], [R0])
  | shift <- [ArithShiftL, BinShiftL], amount <- [0,31] ] ++
  [ (Mov (Reg R0) (shift R1 amount), [R0,R1], [R0])
  | shift <- [ArithShiftR, BinShiftR], amount <- [1,32] ] ++
  [ (Mov (Reg R0) (shift R1 R2), [R0,R1,R2], [R0])
  | shift <- [ArithRegShiftL, ArithRegShiftR] ] ++
  [ (Mov (Reg SL) (shift R10 FP), [R10,R11], [R10])
  | shift <- [ArithRegShiftL, ArithRegShiftR] ]

binaryConstructors :: [Operand -> Operand -> Operand -> Instruction]
binaryConstructors = [Add, Sub, Rsb, And, Orr, Eor, Bic]

predicatedConstructors :: [Operand -> Operand -> Instruction]
predicatedConstructors = [Movlt, Movne, Moveq, Movls, Movhi, Movge]

unsupportedCases :: [Instruction]
unsupportedCases =
  [ constructor a b c
  | constructor <- binaryConstructors
  , (a,b,c) <- [(Con 0,Reg R1,Reg R2), (Reg R0,Con 1,Reg R2),
                (Reg R0,Reg R1,ArithShiftL R2 1),
                (Reg CPSR,Reg R1,Reg R2), (Reg R0,Reg CPSR,Reg R2),
                (Reg R0,Reg R1,Reg CPSR)] ] ++
  [ constructor a b
  | constructor <- Mov : Mvn : predicatedConstructors
  , (a,b) <- [(Con 0,Reg R1), (Reg CPSR,Reg R1),
              (Reg R0,Reg CPSR), (Reg R0,Ind R1)] ] ++
  [ constructor (Reg R0) (ArithShiftL R1 1)
  | constructor <- Mvn : predicatedConstructors ] ++
  [ Mov (Reg R0) (shift R1 amount)
  | shift <- [ArithShiftL,BinShiftL], amount <- [-1,32] ] ++
  [ Mov (Reg R0) (shift R1 amount)
  | shift <- [ArithShiftR,BinShiftR], amount <- [0,33] ] ++
  [ Mov (Reg R0) (shift CPSR 1)
  | shift <- [ArithShiftL,BinShiftL,ArithShiftR,BinShiftR] ] ++
  [ Mov (Reg R0) (shift a b)
  | shift <- [ArithRegShiftL,ArithRegShiftR]
  , (a,b) <- [(CPSR,R1),(R1,CPSR)] ] ++
  [ Mul (Reg R0) (Reg R1) (Con 1)
  , Mul (Reg CPSR) (Reg R1) (Reg R2)
  , Mul (Reg R0) (Reg CPSR) (Reg R2)
  , Mul (Reg R0) (Reg R1) (Reg CPSR)
  , SMul (Reg R0) (Reg R0) (Reg R2) (Reg R3)
  , SMul (Reg SL) (Reg R10) (Reg R2) (Reg R3)
  , SMul (Reg R0) (Reg CPSR) (Reg R2) (Reg R3)
  , SMul (Reg R0) (Reg R1) (Reg CPSR) (Reg R3)
  , SMul (Reg R0) (Reg R1) (Reg R2) (Con 3)
  , Cmp (Reg R0) (ArithShiftL R1 1)
  , Cmp (Reg CPSR) (Con 0)
  , Cmp (Reg R0) (Reg CPSR)
  , Cmp (Reg PC) (Con 0)
  , Cmp (Reg R0) (Reg R15)
  , Movcs (Reg R0) (Con 1)
  , Movcc (Reg R0) (Reg R1)
  ]

testAccepted :: IO ()
testAccepted = forM_ acceptedCases $ \(instruction, dependencies, destinations) -> do
  check ("ALU operand contract: " ++ show instruction)
    (aluOperands instruction == Just (Right (AluOperands dependencies destinations)))
  -- Compare constructor enumeration as well as semantic Eq so an alias cannot
  -- accidentally survive at the contract boundary while this assertion passes.
  check ("canonical dependency keys: " ++ show instruction)
    (map fromEnum (names instruction) == map fromEnum dependencies)
  check ("canonical destination keys: " ++ show instruction)
    (case aluOperands instruction of
      Just (Right operands) -> map fromEnum (aluDestinations operands) == map fromEnum destinations
      _ -> False)
  check ("pipeline hazard dependencies: " ++ show instruction)
    (operators instruction == map Reg dependencies)
  check ("writeback destinations: " ++ show instruction)
    (map fromEnum (writtenRegisters instruction) == map fromEnum destinations)
  check ("ALU instruction representation: " ++ show instruction)
    (decode (encode instruction) == Just instruction)

testUnsupported :: IO ()
testUnsupported = forM_ unsupportedCases $ \instruction -> do
  check ("unsupported ALU form classified: " ++ show instruction)
    (case aluOperands instruction of Just (Left _) -> True; _ -> False)
  result <- try (evaluate (length (names instruction))) :: IO (Either SomeException Int)
  check ("unsupported ALU dependencies report Unknown: " ++ show instruction)
    (case result of Left err -> "SEMANTICS UNKNOWN" `isInfixOf` displayException err; _ -> False)
  hazardResult <- try (evaluate (length (operators instruction))) :: IO (Either SomeException Int)
  check ("unsupported ALU hazard operands report Unknown: " ++ show instruction)
    (case hazardResult of Left err -> "SEMANTICS UNKNOWN" `isInfixOf` displayException err; _ -> False)
  writesResult <- try (evaluate (length (writtenRegisters instruction))) :: IO (Either SomeException Int)
  check ("unsupported ALU write operands report Unknown: " ++ show instruction)
    (case writesResult of Left err -> "SEMANTICS UNKNOWN" `isInfixOf` displayException err; _ -> False)
  forM_ [False, True] $ \stable -> do
    let task = Task instruction 0 0 bottom bottom bottom (Just (InstructionOccurrence 0 0))
    execution <- try (executeInstr (emptyCost :: WCET) stable task Map.empty)
      :: IO (Either SomeException (AbsTaskState WCET))
    check ("unsupported ALU execution reports Unknown before stable shortcut: " ++ show (instruction, stable))
      (case execution of Left err -> "SEMANTICS UNKNOWN" `isInfixOf` displayException err; _ -> False)

testPcComparison :: IO ()
testPcComparison = forM_ [PC,R15] $ \pc ->
  forM_ [Cmp (Reg pc) (Con 0), Cmp (Reg R0) (Reg pc)] $ \instruction ->
    check "PC comparison keeps its explicit unsupported projection diagnostic"
      (aluOperands instruction == Just (Left "PC comparison projection is unsupported"))

testRepresentationIsNotSupport :: IO ()
testRepresentationIsNotSupport = do
  -- These preserve their instruction syntax through the private codec, but the
  -- analyzer has no corresponding admitted transformer for their operand form.
  forM_ [ Mvn (Reg R0) (ArithShiftL R1 1)
        , Movne (Reg R0) (ArithShiftL R1 1)
        , Cmp (Reg R0) (ArithShiftL R1 1)
        , Mov (Reg R0) (ArithShiftL R1 32)
        ] $ \instruction -> do
    check "excluded ALU form can still be represented"
      (decode (encode instruction) == Just instruction)
    check "representation does not admit an unsupported transformer"
      (case aluOperands instruction of Just (Left _) -> True; _ -> False)
  forM_ [Nop, B (Rel 4), Ldr (Reg R0) (Ind R1), Adr (Reg R0) (Rel 4)] $ \instruction ->
    check "non-ALU instructions remain outside the ALU contract" (aluOperands instruction == Nothing)
  result <- try (evaluate (length (names (Adr (Reg R0) (Rel 4)))))
    :: IO (Either SomeException Int)
  check "unknown dependency family reports Unknown explicitly"
    (case result of Left err -> "SEMANTICS UNKNOWN" `isInfixOf` displayException err; _ -> False)

runAluOperandTests :: IO ()
runAluOperandTests = do
  testAccepted
  testUnsupported
  testPcComparison
  testRepresentationIsNotSupport
  putStrLn "ALU operand contract checks passed (dependencies, writes, aliases, operand exclusions)."
