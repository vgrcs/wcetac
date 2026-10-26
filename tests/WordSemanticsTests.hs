module WordSemanticsTests (runWordSemanticsTests) where

import Control.Exception (SomeException, displayException, evaluate, try)
import Control.Monad (forM_, unless)
import Data.Bits hiding (And)
import Data.Int (Int32)
import Data.List (isInfixOf)
import qualified Data.Map as Map
import Data.Word
import Analyzer.ARM5StagePipeline (executeInstr_)
import Analyzer.Lattice
import Analyzer.PipelineModel (WCET)
import Analyzer.ValueAbstraction (Interval, Value(..))
import Analyzer.WordSemantics
import Arm.Instruction
import Arm.Operand
import Arm.Pipeline
import Arm.Register (getRegStub)
import Arm.RegisterName

check :: String -> Bool -> IO ()
check description condition = unless condition (fail description)

signed :: Word32 -> Integer
signed = toInteger . (fromIntegral :: Word32 -> Int32)

interval :: Integer -> Integer -> Interval
interval lo hi = (fromInteger lo,fromInteger hi)

contains :: Interval -> Word32 -> Bool
contains (lo,hi) concrete = signed lo <= signed concrete && signed concrete <= signed hi

smallRanges :: [(Integer,Integer)]
smallRanges = [(lo,hi) | lo <- [-4..4], hi <- [lo..4]]

boundaryRanges :: [(Integer,Integer)]
boundaryRanges = [(-2147483648,-2147483645), (2147483644,2147483647),
                  (-2,2),(254,258),(65534,65538),(1073741822,1073741825)]

concreteBit :: BitOperation -> Word32 -> Word32 -> Word32
concreteBit WordAnd = (.&.)
concreteBit WordOr = (.|.)
concreteBit WordXor = xor

testBitwise :: IO ()
testBitwise = do
  let ranges = smallRanges ++ boundaryRanges
  forM_ [WordAnd,WordOr,WordXor] $ \operation ->
    forM_ ranges $ \(a,b) -> forM_ ranges $ \(c,d) -> do
      let result = bitwiseWord operation (interval a b) (interval c d)
      forM_ [a..b] $ \x -> forM_ [c..d] $ \y ->
        check ("bitwise containment " ++ show (operation,(a,b),(c,d),x,y,result))
          (contains result (concreteBit operation (fromInteger x) (fromInteger y)))
  check "AND may attain an interior value absent from both masked endpoints"
    (contains (bitwiseWord WordAnd (0,256) (255,255)) 255)
  check "XOR cannot infer a constant from equal endpoint XORs"
    (contains (bitwiseWord WordXor (0,1) (0,1)) 1)
  check "OR singleton result is exact"
    (bitwiseWord WordOr (3,3) (3,3) == (3,3))

testComplementAndClear :: IO ()
testComplementAndClear = do
  let ranges = smallRanges ++ boundaryRanges
  forM_ ranges $ \(lo,hi) -> do
    let result = complementWord (interval lo hi)
        outcomes = map (complement . fromInteger) [lo..hi] :: [Word32]
    check "word complement must contain each concrete bitwise complement"
      (all (contains result) outcomes)
    check "signed complement has the exact reversed interval hull"
      (result == interval (minimum (map signed outcomes)) (maximum (map signed outcomes)))
  check "complement maps the complete signed range to itself"
    (complementWord (interval (-2147483648) 2147483647) == interval (-2147483648) 2147483647)
  forM_ ranges $ \(a,b) -> forM_ ranges $ \(c,d) -> do
    let result = clearBitsWord (interval a b) (interval c d)
    forM_ [a..b] $ \x -> forM_ [c..d] $ \y ->
      check ("BIC excludes a concrete word: " ++ show ((a,b),(c,d),x,y,result))
        (contains result (fromInteger x .&. complement (fromInteger y)))
  check "BIC has an exact singleton result"
    (clearBitsWord (15,15) (3,3) == (12,12))

concreteShift :: ShiftOperation -> Word32 -> Integer -> Word32
concreteShift WordLSL word n
  | n >= 32 = 0
  | otherwise = word `shiftL` fromInteger n
concreteShift WordLSR word n
  | n >= 32 = 0
  | otherwise = word `shiftR` fromInteger n
concreteShift WordASR word n =
  fromIntegral ((fromIntegral word :: Int32) `shiftR` fromInteger (min n 31))

testShifts :: IO ()
testShifts = do
  forM_ [WordLSL,WordLSR,WordASR] $ \operation ->
    forM_ (smallRanges ++ boundaryRanges) $ \(a,b) -> do
      forM_ [0,1,2,7,16,30,31,32,33,255] $ \amount -> do
        let result = shiftWord operation (interval a b) amount
        forM_ [a..b] $ \word ->
          check ("shift containment " ++ show (operation,(a,b),amount,word,result))
            (contains result (concreteShift operation (fromInteger word) amount))
      forM_ [(-2,2),(30,34),(254,258)] $ \(lo,hi) -> do
        let result = registerShiftWord operation (interval a b) (interval lo hi)
        forM_ [a..b] $ \word -> forM_ [lo..hi] $ \amount ->
          check "register shifts use every possible low-byte amount"
            (contains result (concreteShift operation (fromInteger word) (amount `mod` 256)))
  check "register shift count 256 means zero bits"
    (registerShiftWord WordLSL (7,7) (256,256) == (7,7))
  check "logical right shift crossing signed zero includes the unsigned high half"
    (contains (shiftWord WordLSR (interval (-1) 1) 1) 2147483647)

testLongMultiply :: IO ()
testLongMultiply =
  forM_ (smallRanges ++ boundaryRanges) $ \(a,b) ->
    forM_ (smallRanges ++ boundaryRanges) $ \(c,d) -> do
      let (lo,hi) = multiplyLong (interval a b) (interval c d)
      forM_ [a..b] $ \x -> forM_ [c..d] $ \y -> do
        let result = fromInteger (x*y) :: Word64
        check "long multiply low-word containment" (contains lo (fromIntegral result))
        check "long multiply high-word containment" (contains hi (fromIntegral (result `shiftR` 32)))

execute :: Instruction -> [(RegisterName,Value)] -> IO (Map.Map RegisterName Value)
execute instruction values = do
  let task = Task instruction 0 0 bottom bottom bottom (Just (InstructionOccurrence 0 0))
  result <- executeInstr_ (emptyCost :: WCET) task (Map.fromList values)
  case Arm.Pipeline.task result of
    Executed _ stub -> pure stub
    _ -> fail "instruction did not reach its memory stage"

testInstructionWiring :: IO ()
testInstructionWiring = do
  result <- execute (SMul (Reg R0) (Reg R1) (Reg R2) (Reg R3))
    [(R0,RegVal (99,99)),(R1,RegVal (77,77)),
     (R2,RegVal (interval (-2) (-2))),(R3,RegVal (3,3))]
  check "SMULL writes distinct low and high destinations"
    (getRegStub result R0 == RegVal (interval (-6) (-6)) &&
     getRegStub result R1 == RegVal (interval (-1) (-1)))
  forM_ [(And,WordAnd),(Orr,WordOr),(Eor,WordXor)] $ \(constructor,operation) -> do
    stub <- execute (constructor (Reg R0) (Reg R1) (Reg R2))
      [(R1,RegVal (0,1)),(R2,RegVal (0,1))]
    case getRegStub stub R0 of
      RegVal output -> forM_ [0,1] $ \a -> forM_ [0,1] $ \b ->
        check "instruction uses the word transformer" (contains output (concreteBit operation a b))
      _ -> fail "bitwise instruction returned no numeric result"
  shifted <- execute (Mov (Reg R0) (ArithRegShiftL R1 R2))
    [(R1,RegVal (7,7)),(R2,RegVal (256,256))]
  check "register-shift instruction masks the count" (getRegStub shifted R0 == RegVal (7,7))
  invalid <- try (execute (Mov (Reg R0) (ArithShiftL R1 32)) [(R1,RegVal (1,1))])
    :: IO (Either SomeException (Map.Map RegisterName Value))
  check "unsupported immediate must fail explicitly"
    (case invalid of Left err -> "SEMANTICS UNKNOWN" `isInfixOf` displayException err; _ -> False)
  forM_ (smallRanges ++ boundaryRanges) $ \(lo,hi) -> do
    inverted <- execute (Mvn (Reg SL) (Reg R1)) [(R1,RegVal (interval lo hi))]
    check "register MVN must retain every concrete complement through an aliased destination"
      (all (contains (case getRegStub inverted R10 of RegVal output -> output; _ -> error "MVN value"))
           [complement (fromInteger x) | x <- [lo..hi]])
    -- The same register denotes one concrete word. Independent interval
    -- operands may lose this correlation, but must still contain x & ~x = 0.
    cleared <- execute (Bic (Reg R0) (Reg FP) (Reg R11)) [(R11,RegVal (interval lo hi))]
    check "BIC of two aliases of the same source must retain concrete zero"
      (case getRegStub cleared R0 of RegVal output -> contains output 0; _ -> False)
  forM_ [0,1,255,4095] $ \constant -> do
    inverted <- execute (Mvn (Reg R0) (Con constant)) []
    check "immediate MVN uses the word complement"
      (getRegStub inverted R0 == RegVal (complement constant,complement constant))
    forM_ [Con constant,Reg R2] $ \operand -> do
      cleared <- execute (Bic (Reg R0) (Reg R1) operand)
        [(R1,RegVal (interval (-2) 2)),(R2,RegVal (constant,constant))]
      check "BIC register/immediate instruction wiring excludes a result"
        (case getRegStub cleared R0 of
           RegVal output -> all (contains output)
             [fromInteger x .&. complement constant | x <- [-2..2]]
           _ -> False)

runWordSemanticsTests :: IO ()
runWordSemanticsTests = do
  testBitwise
  testComplementAndClear
  testShifts
  testLongMultiply
  testInstructionWiring
  putStrLn "Word semantics containment checks passed (bitwise, complement, BIC, shifts, signed long multiply)."
