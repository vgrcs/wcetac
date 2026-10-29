module InstructionEffectTests (runInstructionEffectTests) where

import Control.Exception (SomeException, displayException, evaluate, try)
import Control.Monad (forM_, unless)
import Data.Bits hiding (And)
import Data.Int (Int32)
import Data.List (isInfixOf)
import qualified Data.Map as Map
import Data.Word (Word32, Word64)

import Analyzer.ARM5StagePipeline ()
import Analyzer.Lattice (Lattice(..))
import Analyzer.PipelineModel (WCET, FiveStagePipeline(..), decodeOperands)
import Analyzer.ValueAbstraction (Control(..), Interval, Value(..))
import Arm.Instruction
import Arm.Memory (SharedMemory, writeMemWord)
import Arm.Operand
import Arm.Pipeline
import Arm.Register
import Arm.RegisterName

check :: String -> Bool -> IO ()
check description condition = unless condition (fail description)

signed :: Word32 -> Integer
signed = toInteger . (fromIntegral :: Word32 -> Int32)

interval :: (Integer,Integer) -> Interval
interval (lo,hi) = (fromInteger lo,fromInteger hi)

contains :: Value -> Word32 -> Bool
contains Bottom _ = False
contains value word = let (lo,hi) = fromValue value
                      in signed lo <= signed word && signed word <= signed hi

-- Exercise the real operand-import and stage dispatch. No helper result is
-- substituted for execution or retirement; the oracle below is concrete Word32.
runInstruction :: Registers -> Instruction -> IO Registers
runInstruction registers instruction = do
  buffered <- bufferInstruction registers instruction
  taskRegisters <$> retireBuffer registers bottom buffered

bufferInstruction :: Registers -> Instruction -> IO (Task,Stubs)
bufferInstruction registers instruction = do
  let current = Task instruction 4 0 registers bottom bottom
                     (Just (InstructionOccurrence 0 0))
      cycles = emptyCost :: WCET
  operands <- decodeOperands current registers Map.empty
  decoded <- decodeInstr cycles current operands
  executed <- case task decoded of
    Decoded pending imported -> executeInstr cycles False pending imported
    _ -> fail ("instruction-effect fixture did not decode: " ++ show instruction)
  case task executed of
    Executed pending result -> pure (pending,result)
    _ -> fail ("instruction-effect fixture did not execute: " ++ show instruction)

retireBuffer :: Registers -> SharedMemory -> (Task,Stubs) -> IO Task
retireBuffer registers memory (pending,result) = do
  completed <- memoryInstr (emptyCost :: WCET) False
    (pending {taskRegisters = registers,taskShared = memory}) result
  case task completed of
    Done committed -> pure committed
    _ -> fail "instruction-effect fixture did not retire"

fileWith :: Value -> Value -> Registers
fileWith left right = foldl (\file (name,value) -> setReg file name value) bottom
  ([(name,RegVal (9,9)) | name <- [R0 .. R14]] ++
   [(R15,StdVal 4),(R1,left),(R2,right),
    (R10,RegVal (interval (-1,1))),(R11,RegVal (0,2))])

numericTags :: [Interval -> Value]
numericTags = [RegVal,BackVal,PtrVal,PcVal,LrVal,SpVal,ConVal,
               \bounds -> MemVal (bounds,[4,8])]

ranges :: [(Integer,Integer)]
ranges = [(-3,-1),(-1,1),(0,2),(2147483646,2147483647),
          (-2147483648,-2147483647)]

-- Each case independently describes concrete data-register writes. Constants
-- and reversed subtraction expose operand-order errors at the stage boundary.
type WordEffect = (Instruction, Word32 -> Word32 -> [(RegisterName,Word32)])

wordEffects :: [WordEffect]
wordEffects =
  [(Add (Reg SL) (Reg R1) (Reg R2), \a b -> [(R10,a+b)]),
   (Add (Reg SL) (Reg R1) (Con 7), \a _ -> [(R10,a+7)]),
   (Sub (Reg SL) (Reg R1) (Reg R2), \a b -> [(R10,a-b)]),
   (Sub (Reg SL) (Reg R1) (Con 7), \a _ -> [(R10,a-7)]),
   (Rsb (Reg SL) (Reg R1) (Reg R2), \a b -> [(R10,b-a)]),
   (Rsb (Reg SL) (Reg R1) (Con 7), \a _ -> [(R10,7-a)]),
   (Mul (Reg SL) (Reg R1) (Reg R2), \a b -> [(R10,a*b)]),
   (SMul (Reg SL) (Reg FP) (Reg R1) (Reg R2), \a b ->
      let productWord = fromInteger (signed a * signed b) :: Word64
      in [(R10,fromIntegral productWord),(R11,fromIntegral (productWord `shiftR` 32))]),
   (And (Reg SL) (Reg R1) (Reg R2), \a b -> [(R10,a .&. b)]),
   (Orr (Reg SL) (Reg R1) (Reg R2), \a b -> [(R10,a .|. b)]),
   (Eor (Reg SL) (Reg R1) (Reg R2), \a b -> [(R10,a `xor` b)]),
   (Bic (Reg SL) (Reg R1) (Reg R2), \a b -> [(R10,a .&. complement b)]),
   (Mov (Reg SL) (Reg R1), \a _ -> [(R10,a)]),
   (Mov (Reg SL) (Con 7), \_ _ -> [(R10,7)]),
   (Mvn (Reg SL) (Reg R1), \a _ -> [(R10,complement a)]),
   (Mvn (Reg SL) (Con 7), \_ _ -> [(R10,complement 7)]),
   (Mov (Reg SL) (ArithRegShiftL R1 R2), \a b ->
      let count = fromIntegral (b .&. 255)
      in [(R10,if count >= 32 then 0 else a `shiftL` count)]),
   (Mov (Reg SL) (ArithRegShiftR R1 R2), \a b ->
      let count = min 31 (fromIntegral (b .&. 255))
      in [(R10,fromIntegral ((fromIntegral a :: Int32) `shiftR` count))])] ++
  [(Mov (Reg SL) (constructor R1 amount), \a _ -> [(R10,a `shiftL` fromInteger amount)])
   | constructor <- [ArithShiftL,BinShiftL],amount <- [0,1,31]] ++
  [(Mov (Reg SL) (ArithShiftR R1 amount), \a _ ->
      [(R10,fromIntegral ((fromIntegral a :: Int32) `shiftR` fromInteger (min 31 amount)))])
   | amount <- [1,31,32]] ++
  [(Mov (Reg SL) (BinShiftR R1 amount), \a _ ->
      [(R10,if amount == 32 then 0 else a `shiftR` fromInteger amount)])
   | amount <- [1,31,32]]

projections :: [Control -> Stubs]
projections = [lower,lowersame,lessthan,equal,greaterthan,higher,highersame,back]

-- Architectural non-destinations and comparison bits are a frame. Saved
-- constraints on a possible destination are forgotten, including alias names.
checkFrame :: Instruction -> Registers -> Registers -> IO ()
checkFrame instruction before after = do
  let destinations = case aluOperands instruction of
        Just (Right operands) -> aluDestinations operands
        _ -> error "non-ALU instruction in effect fixture"
  forM_ [R0 .. R14] $ \name -> unless (name `elem` destinations) $
    check ("instruction changed an unrelated register: " ++ show (instruction,name))
      (getReg before name == getReg after name)
  case (getReg before CPSR,getReg after CPSR) of
    (CtrVal old,CtrVal new) -> do
      check ("non-flag-setting instruction changed comparison bits: " ++ show instruction)
        (control old == control new)
      forM_ projections $ \projection ->
        check ("instruction changed an unrelated saved constraint: " ++ show instruction)
          (projection new == Map.filterWithKey (\name _ -> name `notElem` destinations) (projection old))
    _ -> fail "instruction-effect fixture lost comparison metadata"
  check ("ordinary instruction changed its sequential PC: " ++ show instruction)
    (getReg after R15 == StdVal 4)

checkWordEffects :: Value -> [Word32] -> Value -> [Word32] -> IO ()
checkWordEffects left leftWords right rightWords = do
  compared <- runInstruction (fileWith left right) (Cmp (Reg SL) (Reg FP))
  forM_ wordEffects $ \(instruction,concrete) -> do
    result <- runInstruction compared instruction
    forM_ leftWords $ \a -> forM_ rightWords $ \b ->
      forM_ (concrete a b) $ \(destination,word) ->
        check ("ALU stage excluded a concrete result: " ++ show (instruction,left,right))
          (contains (getReg result destination) word)
    checkFrame instruction compared result
    forM_ (map fst (concrete 0 0)) $ \destination ->
      check ("computed ALU value retained a source memory link: " ++ show instruction)
        (case getReg result destination of MemVal _ -> False; _ -> True)

testWordEffects :: IO ()
testWordEffects = do
  forM_ numericTags $ \tag -> forM_ ranges $ \left@(loA,hiA) ->
    forM_ ranges $ \right@(loB,hiB) ->
      checkWordEffects (tag (interval left)) (map fromInteger [loA..hiA])
                       (tag (interval right)) (map fromInteger [loB..hiB])
  -- StdVal arithmetic has a separate singleton-preserving result branch.
  -- Cross every numeric tag with exact word tags on each side of an operation.
  let tagged word = [tag (word,word) | tag <- numericTags] ++ [StdVal word,CharVal word]
  forM_ (tagged 0xfffffffe) $ \left -> forM_ (tagged 3) $ \right ->
    checkWordEffects left [0xfffffffe] right [3]

testConditionalEffects :: IO ()
testConditionalEffects = do
  let predicates = [(Moveq,(==)),(Movne,(/=)),
                    (Movlt,\a b -> signed a < signed b),
                    (Movge,\a b -> signed a >= signed b),
                    (Movls,(<=)),(Movhi,(>))]
  forM_ numericTags $ \tag ->
    forM_ [(0,0),(1,1),(-1,-1),(-1,1)] $ \oldRange@(lo,hi) -> do
      let original = setReg (setReg (fileWith (tag (interval (-3,-1))) (RegVal (0,0)))
                      R10 (RegVal (interval oldRange))) R11 (RegVal (0,0))
      compared <- runInstruction original (Cmp (Reg SL) (Reg FP))
      forM_ predicates $ \(constructor,predicate) ->
        forM_ [(Reg R1,map fromInteger [-3..(-1)]),(Con 7,[7])] $ \(operand,assigned) -> do
          let instruction = constructor (Reg SL) operand
          result <- runInstruction compared instruction
          forM_ (map fromInteger [lo..hi]) $ \old -> forM_ assigned $ \new ->
            check ("conditional ALU stage excluded an outcome: " ++ show instruction)
              (contains (getReg result R10) (if predicate old 0 then new else old))
          checkFrame instruction compared result

-- A prior store can retire after a later ALU instruction has decoded its
-- operands. Replaying its buffered provenance at MEM must not undo the store's
-- invalidation, even when the copied value or new comparison metadata is a
-- genuine output. The buffered numeric value itself remains the earlier word.
testBufferedMetadata :: IO ()
testBufferedMetadata = do
  initialMemory <- writeMemWord bottom 4 (RegVal (11,11))
  forM_ [4,8] $ \storeAddress -> do
    let registers = foldl (\file (name,value) -> setReg file name value)
          (fileWith (RegVal (0,0)) (RegVal (0,0)))
          [(R10,MemVal ((11,11),[4])),(R11,RegVal (1,1)),
           (R4,RegVal (99,99)),(R5,StdVal storeAddress)]
        storeBetween original buffer = do
          store <- bufferInstruction original (Str (Reg R4) (Ind R5))
          stored <- retireBuffer original initialMemory store
          retireBuffer (taskRegisters stored) (taskShared stored) buffer
    comparison <- bufferInstruction registers (Cmp (Reg SL) (Con 0))
    compared <- storeBetween registers comparison
    check "CMP restored a buffered memory link after retirement"
      (case getReg (taskRegisters compared) CPSR of
         CtrVal status -> getControlGT (control status) == 1 &&
           Map.lookup R10 (greaterthan status) == Just (RegVal (11,11))
         _ -> False)
    check "CMP overwrote its current source register from the decoded buffer"
      (getReg (taskRegisters compared) R10 ==
        if storeAddress == 4 then RegVal (11,11) else MemVal ((11,11),[4]))
    flags <- runInstruction registers (Cmp (Reg FP) (Con 0))
    skipped <- bufferInstruction flags (Moveq (Reg SL) (Con 77))
    moved <- storeBetween flags skipped
    check "skipped conditional write restored buffered load provenance"
      (getReg (taskRegisters moved) R10 == RegVal (11,11))
    check "skipped conditional write changed the comparison possibilities"
      (case (getReg flags CPSR,getReg (taskRegisters moved) CPSR) of
         (CtrVal before,CtrVal after) -> control before == control after
         _ -> False)

testUninitializedEffects :: IO ()
testUninitializedEffects = do
  let original = fileWith Bottom (RegVal (1,1))
  compared <- runInstruction original (Cmp (Reg SL) (Reg FP))
  copied <- runInstruction compared (Mov (Reg SL) (Reg R1))
  check "copy converted an uninitialized marker into a numeric word"
    (getReg copied R10 == Bottom)
  forM_ [Add (Reg SL) (Reg R1) (Con 1),
         Mvn (Reg SL) (Reg R1),
         Mov (Reg SL) (ArithShiftL R1 1)] $ \instruction -> do
    result <- try (runInstruction compared instruction >>= \file ->
      evaluate (let (lo,hi) = fromValue (getReg file R10) in lo `seq` hi `seq` ()))
      :: IO (Either SomeException ())
    check ("numeric ALU use silently interpreted an uninitialized word: " ++ show instruction ++
           either ((": " ++) . displayException) ((": " ++) . show) result)
      (case result of
         Left problem -> "VALUE UNKNOWN" `isInfixOf` displayException problem
         Right _ -> False)
  forM_ [Bottom,CtrVal bottom] $ \status -> do
    let unknown = setReg (setReg compared CPSR status) R10 Bottom
    moved <- runInstruction unknown (Moveq (Reg SL) (Con 7))
    check "uncertain conditional initialization excluded a skipped word"
      (all (contains (getReg moved R10)) [0x80000000,0,7,0x7fffffff])

runInstructionEffectTests :: IO ()
runInstructionEffectTests = do
  testWordEffects
  testConditionalEffects
  testBufferedMetadata
  testUninitializedEffects
  putStrLn "instruction transformer containment and frame tests passed"
