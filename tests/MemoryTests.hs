module MemoryTests (runMemoryTests) where

import Control.Exception (SomeException, displayException, evaluate, try)
import Control.Monad (forM_, unless)
import qualified Data.Array as Array
import Data.Int (Int32)
import Data.Foldable (toList)
import Data.List (elemIndex, isInfixOf, permutations, subsequences)
import qualified Data.Map as Map
import qualified Data.Sequence as Seq
import Data.Word (Word32)

import Analyzer.ARM5StagePipeline (memoryInstr_)
import Analyzer.Lattice (Lattice(..))
import Analyzer.LRU (L1Box(..), OpCode(..))
import Analyzer.PipelineModel (WCET)
import Analyzer.ValueAbstraction (Value(..), Control(..))
import Arm.Instruction
import qualified Arm.CPU as CPU
import Arm.Loader (loadProgram)
import Arm.Memory
import Arm.Operand
import Arm.Pipeline (AbsTaskState(..), Cost(emptyCost), InstructionOccurrence(..), Task(..), TaskState(..))
import Arm.Register (getReg, setReg)
import Arm.RegisterName
import Arm.Program (Program(..))

check :: String -> Bool -> IO ()
check description condition = unless condition (fail description)

expectUnknown :: String -> IO a -> IO ()
expectUnknown description action = do
  result <- try (action >> return ()) :: IO (Either SomeException ())
  case result of
    Left problem -> check (description ++ ": unrelated failure: " ++ displayException problem)
      ("MEMORY UNKNOWN" `isInfixOf` displayException problem)
    Right _ -> fail (description ++ ": silently accepted unsupported memory behavior")

signed :: Word32 -> Integer
signed = toInteger . (fromIntegral :: Word32 -> Int32)

interval :: Integer -> Integer -> (Word32, Word32)
interval lo hi = (fromInteger lo, fromInteger hi)

-- Independent numeric interpretation for the concrete-coverage assertions.
-- It deliberately does not call the production fromValue or join helpers.
bounds :: Value -> (Integer, Integer)
bounds value = case value of
  RegVal (lo,hi) -> (signed lo, signed hi)
  ConVal (lo,hi) -> (signed lo, signed hi)
  MemVal ((lo,hi),_) -> (signed lo, signed hi)
  StdVal word -> (signed word, signed word)
  CharVal word -> (signed word, signed word)
  _ -> error ("test expected initialized numeric memory, got " ++ show value)

contains :: Value -> Integer -> Bool
contains value concrete = let (lo,hi) = bounds value in lo <= concrete && concrete <= hi

seeded :: [(Word32, Value)] -> SharedMemory
seeded cells =
  let memory = bottom :: SharedMemory
      DataMem array = datam memory
  in memory {datam = DataMem (array Array.// cells)}

cell :: SharedMemory -> Word32 -> Value
cell memory index = let DataMem array = datam memory in array Array.! index

forceMemory :: IO SharedMemory -> IO ()
forceMemory action = do
  memory <- action
  let DataMem array = datam memory
  _ <- evaluate (length (show (Array.elems array)))
  return ()

variants :: Integer -> Integer -> [Value]
variants lo hi = [RegVal (interval lo hi), ConVal (interval lo hi)] ++
  [constructor (fromInteger lo) | lo == hi, constructor <- [StdVal, CharVal]]

testConcreteStores :: IO ()
testConcreteStores = do
  let ranges = [(lo,hi) | lo <- [-2..2], hi <- [lo..2]]
  -- Every enumerated concrete store changes exactly one selected word. The
  -- other possible target retains its old value in the corresponding case.
  forM_ [-2,0,2] $ \oldA -> forM_ [-1,1] $ \oldB ->
    forM_ (variants oldA oldA) $ \taggedA ->
    forM_ (variants oldB oldB) $ \taggedB ->
    forM_ ranges $ \(lo,hi) -> forM_ (variants lo hi) $ \new ->
    forM_ [[4], [4,4], [4,8]] $ \targets -> do
      let memory = seeded [(1,taggedA), (2,taggedB), (3,StdVal 77)]
          description = "store coverage " ++ show (taggedA,taggedB,new,targets)
      result <- writeMemWords memory targets new
      forM_ targets $ \target -> forM_ [lo..hi] $ \written -> do
        check (description ++ " excludes first cell")
          (contains (cell result 1) (if target == 4 then written else oldA))
        check (description ++ " excludes second cell")
          (contains (cell result 2) (if target == 8 then written else oldB))
      check (description ++ " changed an unrelated word") (cell result 3 == StdVal 77)
      if all (== 4) targets then do
        check (description ++ " failed to replace a definite target") (bounds (cell result 1) == (lo,hi))
        check (description ++ " changed the unselected target") (cell result 2 == taggedB)
      else do
        check (description ++ " first weak hull")
          (bounds (cell result 1) == (min lo oldA, max hi oldA))
        check (description ++ " second weak hull")
          (bounds (cell result 2) == (min lo oldB, max hi oldB))

testSequentialAndInitialization :: IO ()
testSequentialAndInitialization = do
  memory <- writeMemWord (bottom :: SharedMemory) 4 (ConVal (5,5))
  changed <- writeMemWord memory 4 (RegVal (3,3))
  (reloaded, _) <- readMemWord changed 4
  check "definite store/load must expose the latest value" (bounds reloaded == (3,3))
  cleared <- writeMemWord changed 4 Bottom
  check "definite uninitialized write must not retain an old initialized value" (cell cleared 1 == Bottom)
  uncertain <- writeMemWords (seeded [(2,RegVal (10,10))]) [4,8] (RegVal (3,3))
  check "a may-store cannot falsely initialize its previously untouched candidate"
    (bounds (cell uncertain 1) == (-2147483648,2147483647))
  check "initialized may-target must retain both old and new values"
    (bounds (cell uncertain 2) == (3,10))
  provenance <- writeMemWord memory 4 (MemVal ((2,4),[100]))
  check "stored values must not retain a stale load-address link" (cell provenance 1 == RegVal (2,4))

testAddressValidation :: IO ()
testAddressValidation = do
  let memory = bottom :: SharedMemory
      lastAddress = 4 * stackSize
      outside = lastAddress + 4
  boundary <- writeMemWord memory lastAddress (StdVal 17)
  (lastValue, _) <- readMemWord boundary lastAddress
  check "last in-array word must be usable despite its byte address exceeding stackSize"
    (lastValue == StdVal 17)
  forM_ [1,2,3,outside,maxBound] $ \address -> do
    expectUnknown ("invalid word write " ++ show address)
      (forceMemory (writeMemWord memory address (RegVal (1,1))))
    expectUnknown ("invalid word read " ++ show address)
      (readMemWord memory address >>= evaluate . fst)
    expectUnknown ("invalid alternative cannot disappear " ++ show address)
      (forceMemory (writeMemWords memory [4,address] (RegVal (1,1))))
  expectUnknown "empty target set" (forceMemory (writeMemWords memory [] (RegVal (1,1))))
  let boundedMemory = memory {datam = DataMem (Array.listArray (2,4) (repeat Bottom))}
  valid <- writeMemWord boundedMemory 8 (StdVal 9)
  check "address checks must respect actual nonzero array bounds" (cell valid 2 == StdVal 9)
  expectUnknown "below actual array bound"
    (forceMemory (writeMemWord boundedMemory 4 (StdVal 9)))

testUnsupportedValues :: IO ()
testUnsupportedValues = do
  let memory = seeded [(1,RegVal (1,1)), (2,RegVal (2,2))]
  forM_ [CtrVal bottom, RegVal (2,1), ConVal (2,1)] $ \invalid -> do
    expectUnknown "unsupported singleton stored value" (forceMemory (writeMemWord memory 4 invalid))
    expectUnknown "unsupported may-stored value" (forceMemory (writeMemWords memory [4,8] invalid))
  expectUnknown "unsupported old may-target value cannot be discarded" $
    forceMemory (writeMemWords (seeded [(1,CtrVal bottom), (2,RegVal (2,2))]) [4,8] (RegVal (3,3)))
  -- Strong replacement has no obligation to join with an old incompatible tag.
  replaced <- writeMemWord (seeded [(1,CtrVal bottom)]) 4 (RegVal (3,3))
  check "strong replacement need not inspect the overwritten value" (cell replaced 1 == RegVal (3,3))

testMemoryJoin :: IO ()
testMemoryJoin = do
  let ranges = [(lo,hi) | lo <- [-2..2], hi <- [lo..2]]
      merge left right = left {datam = join (datam left) (datam right)}
  forM_ ranges $ \(loA,hiA) -> forM_ ranges $ \(loB,hiB) ->
    forM_ (variants loA hiA) $ \a -> forM_ (variants loB hiB) $ \b -> do
      let left = seeded [(1,a), (2,StdVal 77)]
          right = seeded [(1,b), (2,StdVal 77)]
          actual = cell (merge left right) 1
          reverseOrder = cell (merge right left) 1
          description = "memory join " ++ show (a,b)
      check (description ++ " omitted a concrete alternative")
        (all (contains actual) ([loA..hiA] ++ [loB..hiB]))
      check (description ++ " must use the signed numeric hull")
        (bounds actual == (min loA loB,max hiA hiB))
      check (description ++ " numeric meaning must be independent of argument order")
        (bounds actual == bounds reverseOrder)
      check (description ++ " changed an equal structural value")
        (cell (merge left right) 2 == StdVal 77)
  let initialized = seeded [(1,RegVal (3,3))]
      uninitialized = bottom :: SharedMemory
  check "joining initialized and possibly uninitialized memory must retain the uncertainty"
    (bounds (cell (merge initialized uninitialized) 1) == (-2147483648,2147483647) &&
     bounds (cell (merge uninitialized initialized) 1) == (-2147483648,2147483647))
  expectUnknown "unsupported memory value cannot vanish during a history join" $
    forceMemory (return (merge initialized (seeded [(1,CtrVal bottom)])))
  let differentBounds = initialized {datam = DataMem (Array.listArray (1,2) (repeat Bottom))}
  expectUnknown "different memory bounds cannot be truncated during join" $
    forceMemory (return (merge initialized differentBounds))

-- The concrete cache here is an independent youngest-first list. A must
-- element constrains promised residents and upper age bounds; absence of a
-- promise says nothing about concrete absence. A modeled miss is therefore
-- a timing choice, not a cache-membership theorem.
testInstructionCacheResidency :: IO ()
testInstructionCacheResidency = do
  let empty = bottom :: Memory
      image = empty {must = must empty Array.//
        [(address,OpCode (fromIntegral address)) | address <- [0..3]]}
      concreteCache order = image {mustL1 = L1Box (Seq.fromList
        (map (\address -> [(address,must image Array.! address)]) order ++
         replicate (1024 - length order) []))}
      residents memory =
        let L1Box cache = mustL1 memory
        in [(address,age) | (age,line) <- zip [0..] (toList cache),
                           (address,_) <- line]
      containsCache memory order =
        all (\(address,age) -> maybe False (<= age) (elemIndex address order))
          (residents memory)
      warm = concreteCache [0]
      uncertain = join image warm
  (coldClass,_,_) <- readMemInstrWord image 0
  (warmClass,_,_) <- readMemInstrWord warm 0
  (joinedClass,_,_) <- readMemInstrWord uncertain 0
  check "absence of a must guarantee uses the modeled miss treatment"
    (fst coldClass == MR2 && fst joinedClass == MR2)
  check "a must promise proves a hit" (fst warmClass == HR1)
  check "an empty must state includes both empty and resident concrete caches"
    (containsCache uncertain [] && containsCache uncertain [0])
  (_,_,accessed) <- readMemInstrWord uncertain 0
  (accessedClass,_,_) <- readMemInstrWord accessed 0
  check "the actual fetch establishes its must-residency guarantee"
    (fst accessedClass == HR1)
  (_,written) <- writeMemInstrWord image 4 (OpCode 1)
  (writtenClass,_,_) <- readMemInstrWord written 4
  check "instruction writes update the must cache" (fst writtenClass == HR1)
  let orders = concatMap permutations (subsequences [0,1,2])
  forM_ orders $ \left -> forM_ orders $ \right -> do
    let merged = join (concreteCache left) (concreteCache right)
        description = "instruction cache join " ++ show (left,right)
    check (description ++ " excludes a concrete input")
      (containsCache merged left && containsCache merged right)
    forM_ [0..3] $ \address -> do
      (classification,_,updated) <- readMemInstrWord merged (4 * address)
      check (description ++ " claims a hit without a concrete guarantee at " ++ show address)
        (fst classification /= HR1 || all (address `elem`) [left,right])
      check (description ++ " excludes a concrete LRU update at " ++ show address)
        (all (containsCache updated . (address :) . filter (/= address)) [left,right])

memoryStep :: Instruction -> Task -> Map.Map RegisterName Value -> IO Task
memoryStep instruction before stub = do
  result <- memoryInstr_ (emptyCost :: WCET) before {taskInstr = instruction} stub
  case task result of
    Done after -> return after
    _ -> fail "memory instruction did not complete"

taskWith :: SharedMemory -> [(RegisterName, Value)] -> Task
taskWith memory values =
  let registers = foldl (\regs (name,value) -> setReg regs name value) bottom
                   ((R15,StdVal 0):values)
  in Task Nop 0 0 registers bottom memory (Just (InstructionOccurrence 0 0))

testAddressedInstructions :: IO ()
testAddressedInstructions = do
  let memory = seeded [(1,RegVal (10,10)), (2,RegVal (20,20)), (3,RegVal (30,30))]
      values = [(R0,RegVal (1,2)), (R1,StdVal 4), (R2,RegVal (0,1))]
      before = taskWith memory values
      shifted = BasShift R1 (ArithShiftL R2 2)
  stored <- memoryStep (Str (Reg R0) shifted) before (Map.fromList values)
  check "scaled-index store must retain the unselected first word"
    (bounds (cell (taskShared stored) 1) == (1,10))
  check "scaled-index store must include the second possible target"
    (bounds (cell (taskShared stored) 2) == (1,20))
  check "scaled-index store must leave other memory alone" (cell (taskShared stored) 3 == RegVal (30,30))
  loaded <- memoryStep (Ldr (Reg R0) shifted) before (Map.fromList values)
  check "scaled-index load must cover every possible target"
    (bounds (getReg (taskRegisters loaded) R0) == (10,20))
  let bytes = Map.fromList [(R0,RegVal (1,1)), (R1,RegVal (4,8))]
  expectUnknown "an ordinary byte interval cannot silently be treated as an aligned stride" $
    memoryStep (Str (Reg R0) (Ind R1)) before bytes
  forM_ [Strb,Strh,Strsh,Ldrb,Ldrh,Ldrsh,Ldrls] $ \instruction ->
    expectUnknown "partial-width access requires byte-lane semantics" $
      memoryStep (instruction (Reg R0) (Ind R1)) before
        (Map.fromList [(R0,RegVal (255,256)), (R1,StdVal 4)])

testMultipleTransfers :: IO ()
testMultipleTransfers = do
  let values = [(R0,StdVal 100), (R1,RegVal (11,11)), (R2,RegVal (22,22))]
      before = taskWith (seeded [(24,RegVal (99,99)), (27,RegVal (77,77))]) values
      stub = Map.fromList values
      -- Register lists denote an architectural set; source spelling order
      -- cannot reverse which register occupies the lowest address.
      registers = Mrg [R2,R1]
  ascending <- memoryStep (Stmia (Aut (Reg R0)) registers) before stub
  check "STMIA first register belongs at the initial base"
    (bounds (cell (taskShared ascending) 25) == (11,11))
  check "STMIA second register belongs one word after the base"
    (bounds (cell (taskShared ascending) 26) == (22,22))
  check "STMIA must update its base by the full transfer size"
    (bounds (getReg (taskRegisters ascending) R0) == (108,108))
  check "STMIA must preserve neighboring words"
    (cell (taskShared ascending) 24 == RegVal (99,99) && cell (taskShared ascending) 27 == RegVal (77,77))
  descending <- memoryStep (Stmfd (Aut (Reg R0)) registers) before stub
  check "STMFD stores the lower-numbered register at the lowest address"
    (bounds (cell (taskShared descending) 23) == (11,11) &&
     bounds (cell (taskShared descending) 24) == (22,22))
  check "STMFD writeback must use the decremented base"
    (bounds (getReg (taskRegisters descending) R0) == (92,92))
  expectUnknown "writeback base in the transfer list is unsupported" $
    memoryStep (Stmia (Aut (Reg R0)) (Mrg [R0,R1])) before stub
  expectUnknown "unsupported load-multiple form must not fall through as a no-op" $
    memoryStep (Ldmia (Reg R0) registers) before stub

  -- The decoded PC source and the instruction's successor address have
  -- different roles. Storing the former must not restore it as the latter.
  let pcInput = before {taskNextPc = 8}
      pcStub = Map.fromList [(R0,StdVal 100), (R15,StdVal 4)]
  savedPC <- memoryStep (Stmia (Reg R0) (Mrg [PC])) pcInput pcStub
  check "STM preserves its PC data operand"
    (bounds (cell (taskShared savedPC) 25) == (4,4))
  check "a PC source operand cannot overwrite the sequential continuation"
    (getReg (taskRegisters savedPC) R15 == StdVal 8 && taskNextPc savedPC == 8)
  loadedPC <- memoryStep (Ldr (Reg PC) (Ind R0)) savedPC pcStub
  check "an explicit PC destination supplies the computed continuation"
    (getReg (taskRegisters loadedPC) R15 == StdVal 4 && taskNextPc loadedPC == 4)

  -- A real instruction sequence establishes the old saved stack value, then
  -- overwrites it. Later block transfers must never resurrect that snapshot.
  let initialValues = [(R0,StdVal 100), (R1,RegVal (11,11)), (R2,RegVal (22,22)),
                       (R3,StdVal 96), (R4,RegVal (33,33)), (R5,StdVal 92)]
      initialTask = taskWith (bottom :: SharedMemory) initialValues
  first <- memoryStep (Stmfd (Aut (Reg R0)) (Mrg [R1])) initialTask
    (Map.fromList [(R0,StdVal 100), (R1,RegVal (11,11))])
  overwritten <- memoryStep (Str (Reg R2) (Ind R3)) first
    (Map.fromList [(R2,RegVal (22,22)), (R3,StdVal 96)])
  later <- memoryStep (Stmfd (Aut (Reg R5)) (Mrg [R4])) overwritten
    (Map.fromList [(R5,StdVal 92), (R4,RegVal (33,33))])
  check "later block store must not replay an older saved value"
    (bounds (cell (taskShared later) 24) == (22,22))
  restored <- memoryStep (Ldmfd (Reg R3) (Mrg [R6])) later
    (Map.fromList [(R3,StdVal 96), (R6,Bottom)])
  check "block load must read current memory after an intervening scalar store"
    (bounds (getReg (taskRegisters restored) R6) == (22,22))

testUninitializedMultipleLoad :: IO ()
testUninitializedMultipleLoad = do
  let before = taskWith (bottom :: SharedMemory) [(R1,StdVal 4)]
      stub = Map.fromList [(R0,Bottom), (R1,StdVal 4), (R15,StdVal 0)]
  loaded <- memoryStep (Ldmfd (Reg R1) (Mrg [R0])) before stub
  check "load-multiple must not turn an uninitialized data word into zero"
    (bounds (getReg (taskRegisters loaded) R0) == (-2147483648,2147483647))
  expectUnknown "uninitialized PC cannot masquerade as the root-return sentinel" $
    memoryStep (Ldmfd (Reg R1) (Mrg [R15])) before stub
  expectUnknown "ordinary word load still rejects uninitialized memory" $
    memoryStep (Ldr (Reg R0) (Ind R1)) before stub

testEntryReturnSentinel :: IO ()
testEntryReturnSentinel = do
  let program initialRegisters = Program
        {memorySize = 0, origin = 0, regInit = initialRegisters, instructions = [], constants = []}
      lr cpu = getReg (CPU.registers (CPU.multi cpu Map.! 0)) LR
  defaultCPU <- loadProgram (program []) (bottom :: CPU.CPU WCET)
  check "loader must explicitly establish the top-level return sentinel"
    (lr defaultCPU == StdVal 0)
  initializedCPU <- loadProgram (program [(LR,124)]) (bottom :: CPU.CPU WCET)
  check "explicit LR initialization must not be replaced by the root sentinel"
    (bounds (lr initializedCPU) == (124,124))
  let prior = bottom :: CPU.CPU WCET
      priorWithLR = prior {CPU.multi = Map.adjust
        (\core -> core {CPU.registers = setReg (CPU.registers core) LR (StdVal 80)})
        0 (CPU.multi prior)}
  preservedCPU <- loadProgram (program []) priorWithLR
  check "loader must preserve an already initialized LR"
    (lr preservedCPU == StdVal 80)

testStoreReloadAliases :: IO ()
testStoreReloadAliases = do
  let loaded = MemVal ((5,5),[4])
      otherAlias = MemVal ((5,9),[4,8])
      unaffected = MemVal ((9,9),[12])
      flags = CtrVal (bottom {back = Map.fromList [(R0,loaded), (R3,otherAlias), (R4,unaffected)]})
      values = [(R0,loaded), (R1,RegVal (3,3)), (R2,StdVal 4), (R3,otherAlias),
                (R4,unaffected), (R15,StdVal 0), (CPSR,flags)]
      registers = foldl (\regs (name,value) -> setReg regs name value) bottom values
      before = Task (Str (Reg R1) (Ind R2)) 0 0 registers bottom
                    (seeded [(1,RegVal (5,5)), (2,RegVal (9,9)), (3,RegVal (9,9))])
                    (Just (InstructionOccurrence 0 0))
  stored <- memoryStep (Str (Reg R1) (Ind R2)) before
    (Map.fromList [(R1,RegVal (3,3)), (R2,StdVal 4)])
  check "a store does not retroactively change an already loaded register"
    (bounds (getReg (taskRegisters stored) R0) == (5,5))
  let links value = case value of MemVal (_,addresses) -> addresses; _ -> []
  case getReg (taskRegisters stored) CPSR of
    CtrVal status -> do
      check "store must invalidate every overlapping backward-memory link"
        (all (notElem 4 . links) (Map.elems (back status)))
      check "store must preserve unrelated backward-memory links"
        (maybe False (elem 12 . links) (Map.lookup R4 (back status)))
    _ -> fail "store lost comparison provenance unexpectedly"
  reloaded <- memoryStep (Ldr (Reg R0) (Ind R2)) stored
    (Map.fromList [(R0,getReg (taskRegisters stored) R0), (R2,StdVal 4)])
  check "reload after an aliased store must use the new memory value"
    (bounds (getReg (taskRegisters reloaded) R0) == (3,3))

runMemoryTests :: IO ()
runMemoryTests = do
  testConcreteStores
  testSequentialAndInitialization
  testAddressValidation
  testUnsupportedValues
  testMemoryJoin
  testInstructionCacheResidency
  testStoreReloadAliases
  testAddressedInstructions
  testMultipleTransfers
  testUninitializedMultipleLoad
  testEntryReturnSentinel
  putStrLn "Memory regressions passed."
