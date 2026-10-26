module GuardProjectionTests (runGuardProjectionTests) where

import Control.Monad (forM_, unless)
import Data.Int (Int32)
import qualified Data.Map as Map
import Data.Word (Word32)

import Analyzer.ARM5StagePipeline ()
import Analyzer.Lattice (Lattice(..))
import Analyzer.PipelineModel (WCET, FiveStagePipeline(..), decodeOperands)
import Analyzer.ValueAbstraction (Control(..), Interval, Value(..))
import Arm.Instruction
import Arm.Operand
import Arm.Pipeline (AbsTaskState(..), Cost(emptyCost), InstructionOccurrence(..),
                     Stage(..), Task(..), TaskState(..))
import Arm.Register
import Arm.RegisterName

check :: String -> Bool -> IO ()
check description condition = unless condition (fail description)

signed :: Word32 -> Integer
signed = toInteger . (fromIntegral :: Word32 -> Int32)

unsigned :: Integer -> Integer
unsigned value = toInteger (fromInteger value :: Word32)

interval :: (Integer, Integer) -> Interval
interval (lo,hi) = (fromInteger lo,fromInteger hi)

contains :: Value -> Integer -> Bool
contains Bottom _ = False
contains value number = let (lo,hi) = fromValue value
                        in signed lo <= number && number <= signed hi

-- A saved projection is a sparse set of constraints. An absent key permits
-- every value; it does not denote an impossible register environment.
admits :: Stubs -> [(RegisterName,Integer)] -> Bool
admits projection = all $ \(register,value) ->
  maybe True (`contains` value) (Map.lookup (canonicalRegister register) projection)

statusOf :: Registers -> IO Control
statusOf registers = case getReg registers CPSR of
  CtrVal status -> pure status
  _ -> fail "guard fixture did not produce comparison information"

fileWith :: [(RegisterName,Value)] -> Registers
fileWith = foldl (\file (register,value) -> setReg file register value)
                 (setReg bottom R15 (StdVal 0))

-- Use the production operand import, decode, execute and retirement stages.
-- CPSR starts uninitialized, and only a real CMP constructs its Control value.
runInstruction :: Word32 -> Registers -> Instruction -> IO Registers
runInstruction address registers instruction = do
  let cycles = emptyCost :: WCET
      current = Task instruction (address + 4) 0 registers bottom bottom
                     (Just (InstructionOccurrence address (toInteger address)))
  operands <- decodeOperands current registers Map.empty
  decoded <- decodeInstr cycles current operands
  check ("guard fixture failed to decode " ++ show instruction) (stage decoded == EX)
  executed <- case task decoded of
    Decoded pending imported -> executeInstr cycles False pending imported
    _ -> fail ("guard fixture did not produce decoded operands for " ++ show instruction)
  case task executed of
    Executed pending result -> do
      retired <- memoryInstr cycles False pending result
      case task retired of
        Done completed -> pure (taskRegisters completed)
        _ -> fail ("guard fixture failed to retire " ++ show instruction)
    _ -> fail ("guard fixture failed to execute " ++ show instruction)

type ConcreteCase = (Integer,Integer,[(RegisterName,Integer)])

elementary :: [(String, Word32 -> Word32, Control -> Stubs, Integer -> Integer -> Bool)]
elementary =
  [("LT",getControlLT,lessthan,(<)), ("EQ",getControlEQ,equal,(==)),
   ("GT",getControlGT,greaterthan,(>)),
   ("LO",getControlLO,lower,\a b -> unsigned a < unsigned b),
   ("HI",getControlHI,higher,\a b -> unsigned a > unsigned b)]

branches :: [(Operand -> Instruction,Integer -> Integer -> Bool)]
branches = [(Beq,(==)),(Bne,(/=)),(Blt,(<)),(Ble,(<=)),(Bgt,(>)),(Bge,(>=)),
            (Bls,\a b -> unsigned a <= unsigned b),
            -- BHI is the internal complementary transformer used by BLS;
            -- this stage test does not add it to the source frontend.
            (Bhi,\a b -> unsigned a > unsigned b)]

selectRoute :: Bool -> Registers -> IO Registers
selectRoute complement registers = do
  status <- statusOf registers
  let routing = if complement then setControlC else clearControlC
  pure (setReg registers CPSR (CtrVal status {control = routing (control status)}))

checkComparison :: String -> Instruction -> Registers -> [ConcreteCase] -> IO ()
checkComparison description instruction original concrete = do
  compared <- runInstruction 0 original instruction
  status <- statusOf compared
  forM_ elementary $ \(name,possible,projection,predicate) -> do
    let represented = [environment | (left,right,environment) <- concrete, predicate left right]
    check (description ++ ": incorrect fresh " ++ name ++ " possibility")
      ((possible (control status) == 1) == not (null represented))
    check (description ++ ": fresh " ++ name ++ " projection excluded an operand value")
      (all (admits (projection status)) represented)
    -- Before invalidation, feasible projections must still contain every
    -- compared register. This is deliberately not required after a write.
    check (description ++ ": fresh " ++ name ++ " projection lost its operand keys")
      (all (all (\(register,_) -> Map.member (canonicalRegister register) (projection status)))
           represented)
  check (description ++ ": successful CMP has no signed possibility")
    (any (\get -> get (control status) == 1) [getControlLT,getControlEQ,getControlGT])
  check (description ++ ": successful CMP has no unsigned possibility")
    (any (\get -> get (control status) == 1) [getControlLO,getControlEQ,getControlHI])
  forM_ branches $ \(constructor,predicate) -> forM_ [False,True] $ \complement -> do
    input <- selectRoute complement compared
    output <- runInstruction 4 input (constructor (Rel 8))
    selected <- statusOf output
    let represented = [environment | (left,right,environment) <- concrete,
                       predicate left right /= complement]
        feasible = getControlI (control selected) == 0
        label = description ++ ": " ++ show (constructor (Rel 8),complement)
    check (label ++ " route feasibility disagrees with concrete guard")
      (feasible == not (null represented))
    check (label ++ " selected projection excluded a concrete operand value")
      (all (admits (back selected)) represented)
    whenFeasible feasible $ do
      check (label ++ " continuation uses the wrong instruction PC")
        (getReg output R15 == StdVal (if complement then 8 else 12))
      check (label ++ " retained complement routing metadata")
        (getControlC (control selected) == 0)
  where
    whenFeasible True action = action
    whenFeasible False _ = pure ()

testFreshComparisons :: IO ()
testFreshComparisons = do
  let small = [(lo,hi) | lo <- [-1..1], hi <- [lo..1]]
      edges = [(-2147483648,-2147483646),(2147483645,2147483647),
               (-2,1),(0,2),(65535,65537)]
      ranges = small ++ edges
  forM_ ([(a,b) | a <- small,b <- small] ++ [(a,b) | a <- edges,b <- edges]) $
    \(left@(loA,hiA),right@(loB,hiB)) -> do
      let registers = fileWith [(R0,RegVal (interval left)),(R1,RegVal (interval right))]
          concrete = [(a,b,[(R0,a),(R1,b)]) | a <- [loA..hiA],b <- [loB..hiB]]
      checkComparison ("register CMP " ++ show (left,right))
        (Cmp (Reg R0) (Reg R1)) registers concrete
  forM_ ranges $ \range@(lo,hi) -> do
    forM_ [-2147483648,-1,0,1,2147483647] $ \constant -> do
      let registers = fileWith [(R10,RegVal (interval range))]
          concrete = [(a,constant,[(R10,a)]) | a <- [lo..hi]]
      checkComparison ("aliased immediate CMP " ++ show (range,constant))
        (Cmp (Reg SL) (Con (fromInteger constant))) registers concrete
    let registers = fileWith [(R11,RegVal (interval range))]
        concrete = [(a,a,[(R11,a)]) | a <- [lo..hi]]
    checkComparison ("aliased self CMP " ++ show range)
      (Cmp (Reg FP) (Reg R11)) registers concrete

testInvalidatedProjection :: IO ()
testInvalidatedProjection = do
  compared <- runInstruction 0 (fileWith [(R10,RegVal (0,0))]) (Cmp (Reg SL) (Con 0))
  initial <- statusOf compared
  overwritten <- runInstruction 4 compared (Mov (Reg SL) (Con 7))
  current <- statusOf overwritten
  check "overwriting a compared register changed its saved comparison possibilities"
    (control current == control initial)
  check "overwriting the only compared register did not leave an enabled empty projection"
    (getControlEQ (control current) == 1 && Map.null (equal current))
  forM_ [(Beq,False),(Bge,False),(Ble,False),(Bne,True)] $ \(constructor,complement) -> do
    input <- selectRoute complement overwritten
    output <- runInstruction 8 input (constructor (Rel 8))
    selected <- statusOf output
    check "an enabled empty projection made its branch infeasible"
      (getControlI (control selected) == 0)
    check "a branch restored a stale overwritten operand constraint"
      (Map.notMember R10 (back selected) && getReg output R10 == RegVal (7,7))

-- These are valid CMP-produced controls combined by the existing register
-- join. Active frontier alternatives remain separate; the witness checks the
-- projection operation itself and its future use with aggregate states.
testJoinedSparseProjections :: IO ()
testJoinedSparseProjections = do
  let cases =
        [("BGE",Bge,False,0,2,1), ("BLT complement",Blt,True,0,2,1),
         ("BNE",Bne,False,-1,2,1), ("BEQ complement",Beq,True,-1,2,1),
         ("BLE",Ble,False,0,-2,-1), ("BGT complement",Bgt,True,0,-2,-1),
         ("BLS",Bls,False,0,1,2), ("BHI complement",Bhi,True,0,1,2)]
  forM_ cases $ \(name,constructor,complement,a,b,c) -> do
    left <- runInstruction 0 (fileWith [(R0,RegVal (interval (a,a)))])
              (Cmp (Reg R0) (Con 0))
    right <- runInstruction 0
               (fileWith [(R0,RegVal (interval (b,b))),(R1,RegVal (interval (c,c)))])
               (Cmp (Reg R0) (Reg R1))
    forM_ [join left right,join right left] $ \aggregate -> do
      input <- selectRoute complement aggregate
      output <- runInstruction 4 input (constructor (Rel 8))
      selected <- statusOf output
      check (name ++ ": joining real comparison controls lost a feasible route")
        (getControlI (control selected) == 0)
      check (name ++ ": sparse projection union excluded one joined alternative")
        (admits (back selected) [(R0,a)] && admits (back selected) [(R0,b),(R1,c)])

runGuardProjectionTests :: IO ()
runGuardProjectionTests = do
  testFreshComparisons
  testInvalidatedProjection
  testJoinedSparseProjections
