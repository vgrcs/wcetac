module PipelineCorrespondenceTests (runPipelineCorrespondenceTests) where

import Control.Exception (bracket)
import Control.Monad (foldM, forM_, unless)
import Data.Bits (xor)
import Data.Int (Int32)
import Data.IORef (readIORef, writeIORef)
import qualified Data.Map.Strict as Map
import Data.Word (Word32)
import System.Timeout (timeout)

import Analyzer.ARM5StagePipeline ()
import Analyzer.Interpreter (PipelineExecution(..), simulateAlternatives)
import Analyzer.Label
import Analyzer.Lattice (Lattice(bottom))
import Analyzer.PipelineModel (WCET, lrServerOff)
import Analyzer.Semantics
import Analyzer.ValueAbstraction (Value(..))
import Arm.Assembler (asmString)
import Arm.CPU
import Arm.Loader (loadProgram)
import Arm.Memory (readMemInstrWord, readMemWord, writeMemWord)
import Arm.Program (instructions)
import Arm.Register (getReg, setReg)
import Arm.RegisterName (RegisterName(..))

-- This small concrete evaluator has its own register identity, operand reads,
-- word arithmetic and word memory. It never calls an abstract transformer,
-- instruction-effects helper or pipeline stage to obtain an expected result.
-- Assembly text is parsed and loaded independently for the implementation run.
data Ref = Ref Int String
data Operation
  = MoveImmediate Ref Word32 | CopyWord Ref Ref
  | AddWords Ref Ref Ref | SubtractWords Ref Ref Ref | XorWords Ref Ref Ref
  | LoadWord Ref Ref Word32 | StoreWord Ref Ref Word32

data Concrete = Concrete
  { concreteRegisters :: Map.Map Int Word32
  , concreteMemory :: Map.Map Word32 Word32
  }

ref :: Int -> Ref
ref n = Ref n ("r" ++ show n)

spelling :: Ref -> String
spelling (Ref _ name) = name

render :: Operation -> String
render operation = case operation of
  MoveImmediate destination word -> "mov " ++ spelling destination ++ ", #" ++ show word
  CopyWord destination source -> two "mov" destination source
  AddWords destination left right -> three "add" destination left right
  SubtractWords destination left right -> three "sub" destination left right
  XorWords destination left right -> three "eor" destination left right
  LoadWord destination base offset -> memory "ldr" destination base offset
  StoreWord source base offset -> memory "str" source base offset
  where
    two opcode a b = opcode ++ " " ++ spelling a ++ ", " ++ spelling b
    three opcode a b c = two opcode a b ++ ", " ++ spelling c
    memory opcode a b offset = opcode ++ " " ++ spelling a ++ ", [" ++
      spelling b ++ ", #" ++ show offset ++ "]"

concreteStep :: Int -> Operation -> Concrete -> Concrete
concreteStep index operation input = result
  {concreteRegisters = Map.insert 15 pc (concreteRegisters result)}
  where
    pc = fromIntegral (4 * (index + 1))
    readRegister (Ref 15 _) = pc
    readRegister (Ref n _) = concreteRegisters input Map.! n
    writeRegister (Ref n _) word = input
      {concreteRegisters = Map.insert n word (concreteRegisters input)}
    result = case operation of
      MoveImmediate destination word -> writeRegister destination word
      CopyWord destination source -> writeRegister destination (readRegister source)
      AddWords destination left right ->
        writeRegister destination (readRegister left + readRegister right)
      SubtractWords destination left right ->
        writeRegister destination (readRegister left - readRegister right)
      XorWords destination left right ->
        writeRegister destination (readRegister left `xor` readRegister right)
      LoadWord destination base offset -> writeRegister destination
        (concreteMemory input Map.! (readRegister base + offset))
      StoreWord source base offset -> input {concreteMemory = Map.insert
        (readRegister base + offset) (readRegister source) (concreteMemory input)}

initialConcrete :: Word32 -> Concrete
initialConcrete seed = Concrete registers memory
  where
    registers = Map.fromList
      ([(n,seed + fromIntegral (17 * n)) | n <- [0..14]] ++
       [(6,128),(7,128),(13,1024),(14,0),(15,0)])
    memory = Map.fromList [(128,3),(132,7),(136,11),(140,19)]

-- The signed interval concretization is checked directly, including each
-- numeric tag used by the implementation. Bottom contains no concrete word.
containsWord :: Value -> Word32 -> Bool
containsWord value word = case value of
  RegVal bounds -> within bounds
  BackVal bounds -> within bounds
  MemVal (bounds,_) -> within bounds
  PtrVal bounds -> within bounds
  PcVal bounds -> within bounds
  LrVal bounds -> within bounds
  SpVal bounds -> within bounds
  ConVal bounds -> within bounds
  StdVal exact -> word == exact
  CharVal exact -> word == exact
  _ -> False
  where
    signed = toInteger . (fromIntegral :: Word32 -> Int32)
    within (lo,hi) = signed lo <= signed word && signed word <= signed hi

check :: String -> Bool -> IO ()
check label condition = unless condition
  (fail ("pipeline correspondence regression: " ++ label))

currentCore :: CPU WCET -> Core WCET
currentCore cpu = multi cpu Map.! snd (active cpu)

checkArchitecture :: String -> Concrete -> CPU WCET -> IO ()
checkArchitecture label expected actual = do
  let file = registers (currentCore actual)
  forM_ (Map.toList (concreteRegisters expected)) $ \(number,word) -> do
    let value = getReg file (toEnum number :: RegisterName)
    check (label ++ ": r" ++ show number ++ " excludes " ++ show word ++
           " in " ++ show value) (containsWord value word)
  forM_ (Map.toList (concreteMemory expected)) $ \(address,word) -> do
    (value,_) <- readMemWord (memory actual) address
    check (label ++ ": memory[" ++ show address ++ "] excludes " ++ show word ++
           " in " ++ show value) (containsWord value word)

fixture :: Bool -> Concrete -> [Operation] -> IO (CPU WCET, [Expr])
fixture warm expected operations = do
  let sourceText = unlines
        (["\t.text", "\t.align 2", "\t.global main",
          "\t.type main, %function", "main:"] ++
         map (('\t':) . render) operations ++
         replicate 3 "\tmov r12, r12" ++ ["\t.size main, .-main"])
  parsed <- asmString sourceText
  (_,program) <- either pure (fail . show) parsed
  loaded <- loadProgram program bottom
  shared <- foldM (\m (address,word) -> writeMemWord m address (RegVal (word,word)))
    (memory loaded) (Map.toList (concreteMemory expected))
  let original = currentCore loaded
      file = foldl (\r (number,word) -> setReg r (toEnum number) (RegVal (word,word)))
        (registers original) (Map.toList (concreteRegisters expected))
  cached <- if warm then foldM (\m address -> do
        (_,_,updated) <- readMemInstrWord m address
        pure updated) (instrMem original)
        [fromIntegral (4 * n) | n <- [0 .. length (instructions program) - 1]]
    else pure (instrMem original)
  let initialized = loaded {memory = shared, multi = Map.insert (snd (active loaded))
        (original {registers = file, instrMem = cached}) (multi loaded)}
  pure (initialized, map Exec (take (length operations) (instructions program)))

relation :: Int -> Expr -> Rel (St (CPU WCET))
relation index expression = Rel (at (index + 1),expression,at index)
  where at point = St (NodeL (Identifier (toInteger point) (Proc 1 "main" "main") Nothing))
                    Map.empty Map.empty (0,0)

runCase :: Bool -> Bool -> String -> Word32 -> [Operation] -> IO ()
runCase tdm warm label seed operations = do
  let concrete = initialConcrete seed
      prefix = label ++ (if tdm then "/TDM" else "/LR") ++
        (if warm then "/warm" else "/cold") ++ "/seed=" ++ show seed
  (initial,expressions) <- fixture warm concrete operations
  checkArchitecture (prefix ++ "/entry") concrete initial
  _ <- foldM (\(expected,current) (index,operation,expression) -> do
    alternatives <- simulateAlternatives (relation index expression) [current]
    result <- case alternatives of
      [one] -> pure one
      _ -> fail "pipeline correspondence fixture lost its unique execution"
    let next = concreteStep index operation expected
        live = executionLive result
    checkArchitecture (prefix ++ "/retirement=" ++ show index ++ "/" ++ render operation)
      next live
    pure (next,live)) (concrete,initial) (zip3 [0..] operations expressions)
  pure ()

directed :: [(String,[Operation])]
directed =
  [("RAW-WAR-WAW",
    [AddWords (ref 0) (ref 1) (ref 2), CopyWord (ref 3) (ref 0),
     MoveImmediate (ref 0) 7, AddWords (ref 4) (ref 3) (ref 0),
     MoveImmediate (ref 1) 11, MoveImmediate (ref 1) 23,
     SubtractWords (ref 5) (ref 4) (ref 1), XorWords (ref 2) (ref 5) (ref 3)]),
   ("memory-aliases",
    [StoreWord (ref 0) (ref 6) 0, LoadWord (ref 1) (ref 7) 0,
     MoveImmediate (ref 0) 9, StoreWord (ref 0) (ref 7) 0,
     LoadWord (ref 2) (ref 6) 0, AddWords (ref 3) (ref 1) (ref 2),
     StoreWord (ref 3) (ref 6) 4, LoadWord (ref 4) (ref 7) 4,
     StoreWord (ref 5) (ref 7) 8, LoadWord (ref 5) (ref 6) 4]),
   ("register-aliases",
    [MoveImmediate (Ref 10 "sl") 13, AddWords (ref 0) (ref 10) (ref 1),
     MoveImmediate (ref 10) 29, CopyWord (ref 2) (Ref 10 "sl"),
     CopyWord (Ref 11 "fp") (ref 2), AddWords (ref 3) (ref 11) (ref 10),
     CopyWord (Ref 12 "ip") (ref 3), CopyWord (ref 4) (ref 12),
     CopyWord (ref 5) (Ref 13 "sp"), MoveImmediate (ref 13) 128,
     CopyWord (ref 8) (Ref 13 "sp"), MoveImmediate (Ref 14 "lr") 17,
     CopyWord (ref 9) (ref 14), CopyWord (ref 3) (Ref 15 "pc")])]

-- Deterministic finite generation changes overlap/dependency shapes while
-- keeping the oracle independent of the implementation's operand analysis.
generated :: [(String,[Operation])]
generated = [("generated-" ++ show shape,
  [case (index + shape) `mod` 4 of
     0 -> AddWords destination left right
     1 -> SubtractWords destination left right
     2 -> XorWords destination left right
     _ -> CopyWord destination left
  | index <- [0..6],
    let destination = ref ((index + shape) `mod` 6),
    let left = ref ((2 * index + shape + 1) `mod` 6),
    let right = ref ((index + 2 * shape + 2) `mod` 6)]) | shape <- [0..5]]

runPipelineCorrespondenceTests :: IO ()
runPipelineCorrespondenceTests =
  bracket (readIORef lrServerOff) (writeIORef lrServerOff) $ \_ -> do
    completed <- timeout (60 * 1000000) $
      forM_ [False,True] $ \tdm -> do
        writeIORef lrServerOff tdm
        forM_ [False,True] $ \warm ->
          forM_ [0,0x7fffffff,0x80000000,0xffffffff] $ \seed ->
            forM_ (directed ++ generated) $ \(label,operations) ->
              runCase tdm warm label seed operations
    check "whole-transfer oracle timed out" (case completed of Just () -> True; _ -> False)
    putStrLn "Whole-pipeline concrete word/memory correspondence checks passed."
