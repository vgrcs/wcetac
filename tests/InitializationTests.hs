module InitializationTests (runInitializationTests) where

import Control.Exception (SomeException, displayException, try)
import Control.Monad (forM_, unless)
import qualified Data.Array as Array
import Data.Bits (shiftL)
import Data.Char (chr, ord)
import Data.List (isInfixOf)
import qualified Data.Map as Map
import qualified Data.Sequence as Seq
import qualified Data.Vec as Vec
import Data.Word (Word32)

import Analyzer.Lattice
import Analyzer.LRU (L1Box(..), LRUCache(bottomLRU), OpCode(..))
import Analyzer.PipelineModel (WCET(..))
import Analyzer.ValueAbstraction (Value(..))
import Arm.CPU
import Arm.Decoder (decode)
import Arm.Instruction
import Arm.Loader
import Arm.Memory
import Arm.Operand
import Arm.Pipeline
import Arm.Program
import Arm.Register
import Arm.RegisterName

check :: String -> Bool -> IO ()
check message yes = unless yes (fail ("initialization regression: " ++ message))

unknown :: String -> IO a -> IO ()
unknown label action = do
  result <- try (action >> pure ()) :: IO (Either SomeException ())
  check label $ case result of
    Left problem -> "INITIALIZATION UNKNOWN" `isInfixOf` displayException problem
    Right _ -> False

program :: Program
program = Program 8 4 [(SL,17),(R1,0xffffffff)]
  [Mov (Reg R0) (Con 1), Add (Reg R0) (Reg R0) (Con 2)]
  [(0,Word 7),(4,Int (-2)),(8,Array 2 (Word 9)),
   (16,List [Word 11,Pair "resolved" (Word 12)]),(24,String "abcde")]

wordValue :: Value -> Word32
wordValue value = case value of
  RegVal (lo,hi) | lo == hi -> lo
  ConVal (lo,hi) | lo == hi -> lo
  StdVal word -> word
  CharVal word -> word
  _ -> error "fixture expected an exact initialized word"

testEntry :: IO ()
testEntry = do
  loaded <- loadProgram program (bottom :: CPU WCET)
  let core = multi loaded Map.! 0
      file = registers core
      DataMem cells = datam (memory loaded)
  check "entry PC is not the program's byte address" (getReg file PC == StdVal 4)
  check "entry stack convention changed" (getReg file SP == StdVal stackSize)
  check "caller return sentinel missing" (getReg file LR == StdVal 0)
  check "canonical explicit initializers changed"
    (wordValue (getReg file R10) == 17 && wordValue (getReg file R1) == 0xffffffff)
  check "unspecified register or flags were fabricated"
    (all ((== Bottom) . getReg file) [R0,R2,R3,R4,R5,R6,R7,R8,R9,R11,R12,CPSR])
  check "word, integer, array, list or resolved pointer initialization changed"
    (map (wordValue . (cells Array.!)) [0..5] == [7,0xfffffffe,9,9,11,12])
  check "constant bytes are not little endian and null terminated"
    (map (wordValue . (cells Array.!)) [6,7] == [0x64636261,0x65])
  check "unwritten storage was initialized to a fictitious word" (cells Array.! 8 == Bottom)
  check "entry instruction caches are not cold"
    (mustL1 (instrMem core) == bottomLRU && mustL2 (instrMem core) == bottomLRU)
  forM_ (zip [0..] (instructions program)) $ \(address,instruction) ->
    check "loaded instruction image differs from program"
      (case must (instrMem core) Array.! address of
        OpCode encoded -> decode encoded == Just instruction
        _ -> False)
  case pipeline core of
    [state] -> do
      check "entry resource copies differ"
        (regfile state == file && shared state == memory loaded && mem state == instrMem core)
      check "entry clock, issue state or hazard state is not empty"
        (simtime state == 0 && busytime state == 0 && cpsr state == 0 &&
         nextpc state == 4 && null (targets state) && nextIssue state == 0)
      let Coord slots = coords state
      forM_ (Vec.toList slots) $ \slot -> case task slot of
        Ready pending -> check "empty task has inconsistent resources or occurrence"
          (stage slot == FI && taskInstr pending == Nop && taskOccurrence pending == Nothing &&
           taskRegisters pending == file && taskShared pending == memory loaded &&
           taskMemory pending == instrMem core && taskcycles (property slot) == 0 &&
           arrival (property slot) == Nothing && finish (property slot) == Just 0)
        _ -> fail "entry pipeline has an issued task"
    _ -> fail "entry pipeline has more than one alternative"

testPacking :: IO ()
testPacking = forM_ [0..12] $ \count -> do
  let bytes = take count (map chr [0x80..])
      expected offset = sum [fromIntegral (ord c) `shiftL` (8*i) |
                            (i,c) <- zip [0..] (take 4 (drop offset bytes))] :: Word32
  memory <- loadString bottom 0 bytes
  let DataMem cells = datam memory
  forM_ [0,4..count-1] $ \offset ->
    check "partial byte group was packed at the wrong bit offset"
      (wordValue (cells Array.! fromIntegral (offset `div` 4)) == expected offset)
  check "byte packing wrote past its final word"
    (cells Array.! fromIntegral ((count + 3) `div` 4) == Bottom)

testAdmission :: IO ()
testAdmission = do
  let entry = bottom :: CPU WCET
  forM_ [program {origin = 2}, program {origin = 8},
         program {regInit = [(PC,0)]}, program {regInit = [(SP,4)]},
         program {regInit = [(CPSR,0)]}] $ \unsupported ->
    unknown "unsupported entry bindings silently replaced" (loadProgram unsupported entry)
  unknown "instruction image silently exceeds memory"
    (loadInstructions bottom 4096 [Nop,Nop])
  unknown "non-byte character silently spilled into adjacent byte"
    (loadString bottom 0 [chr 256])
  unknown "unresolved pair was accepted as initialized storage"
    (loadConstant bottom 0 (Pair "missing" (String "x")))
  unknown "nested constant footprint wrapped into modeled memory"
    (loadConstant bottom 0 (Array 0x40000000 (Array 4 (Word 1))))
  unknown "constant list crossed the final modeled word"
    (loadConstant bottom (4 * stackSize) (List [Word 1,Word 2]))
  empty <- loadConstant bottom 0 (Array maxBound (List []))
  check "zero-footprint array changed memory" (empty == (bottom :: SharedMemory))
  unknown "missing entry core was indexed without an initialization diagnostic"
    (loadProgram program (entry {multi = Map.empty} :: CPU WCET))
  -- Binding order is explicit sequential assignment, including aliases.
  case entryRegisters program {regInit = [(SL,1),(R10,2),(SP,stackSize),(PC,4)]} bottom of
    Left message -> fail message
    Right file -> check "last alias binding does not determine the entry word"
      (wordValue (getReg file R10) == 2)
  let warm = entry {multi = Map.adjust (\core -> core {instrMem = (instrMem core)
        {mustL1 = L1Box (Seq.update 0 [(0,OpCode 0)] (Seq.replicate 1024 []))}}) 0 (multi entry)}
  loaded <- loadProgram program warm
  check "loading a new image retained a stale cached instruction"
    (mustL1 (instrMem (multi loaded Map.! 0)) == bottomLRU)

runInitializationTests :: IO ()
runInitializationTests = do
  testEntry
  testPacking
  testAdmission
  putStrLn "Initialization contract tests passed."
