module RegisterDomainTests (runRegisterDomainTests) where

import Control.Exception (SomeException, evaluate, try)
import Control.Monad (forM_, unless)
import Data.Int (Int32)
import Data.List (isInfixOf)
import qualified Data.Map as Map
import Data.Number.PartialOrd (cmp)
import Data.Word (Word32)

import Analyzer.Lattice (Lattice(..))
import Analyzer.ARM5StagePipeline ()
import Analyzer.PipelineModel (WCET, FiveStagePipeline(..))
import Analyzer.ValueAbstraction (Value(..), Control(..), Interval)
import Arm.Instruction
import Arm.Operand
import Arm.Pipeline (AbsTaskState(..), Cost(emptyCost), InstructionOccurrence(..), Task(..), TaskState(..))
import Arm.Register
import Arm.RegisterName

check :: String -> Bool -> IO ()
check name result = unless result (error name)

signed :: Word32 -> Integer
signed = toInteger . (fromIntegral :: Word32 -> Int32)

interval :: Integer -> Integer -> Interval
interval lo hi = (fromInteger lo, fromInteger hi)

contains :: Value -> Integer -> Bool
contains Bottom _ = False
contains value x = let (lo,hi) = fromValue value in signed lo <= x && x <= signed hi

expectUnknown :: String -> IO a -> IO ()
expectUnknown name action = do
  result <- try (action >> pure ()) :: IO (Either SomeException ())
  case result of
    Left problem -> check (name ++ ": wrong diagnostic: " ++ show problem)
      ("VALUE UNKNOWN" `isInfixOf` show problem)
    Right () -> error (name ++ ": accepted")

-- Each constructor here denotes the same independently enumerated word set.
-- Singleton storage tags also participate in the pairwise checks.
tagged :: (Integer,Integer) -> [Value]
tagged (lo,hi) = map ($ bounds) [RegVal,BackVal,PtrVal,PcVal,LrVal,SpVal,ConVal]
  ++ [MemVal (bounds,[16])]
  ++ [constructor (fromInteger lo) | lo == hi, constructor <- [StdVal,CharVal]]
  where bounds = interval lo hi

testNumericSets :: IO ()
testNumericSets = do
  let ranges = [(lo,hi) | lo <- [-2..2], hi <- [lo..2]]
  forM_ ranges $ \a@(loA,hiA) -> forM_ ranges $ \b@(loB,hiB) ->
    forM_ (tagged a) $ \x -> forM_ (tagged b) $ \y -> do
      let union = join x y
          registerUnion = joinRegisterValue x y
          intersection = meet x y
          expectedIntersection = [n | n <- [loA..hiA], loB <= n, n <= hiB]
          included = loA >= loB && hiA <= hiB
          includes = loA <= loB && hiA >= hiB
          expectedOrder = if a == b then Just EQ else if included then Just LT
                          else if includes then Just GT else Nothing
      check "numeric join lost a concrete word"
        (all (contains union) ([loA..hiA] ++ [loB..hiB]))
      check "register alternative join lost a concrete word"
        (all (contains registerUnion) ([loA..hiA] ++ [loB..hiB]))
      check "numeric meet differs from concrete intersection"
        (if null expectedIntersection then intersection == Bottom
         else all (\n -> contains intersection n == (n `elem` expectedIntersection)) [-3..3])
      check "numeric subset comparison disagrees with concrete sets" (cmp x y == expectedOrder)
      let fileA = setReg bottom R0 x
          fileB = setReg bottom R0 y
      check "register-file join discarded an incompatible numeric tag"
        (all (contains (getReg (join fileA fileB) R0)) ([loA..hiA] ++ [loB..hiB]))
  check "same register file must compare equal" (compare (bottom :: Registers) bottom == EQ)
  let extremes = [minBound, maxBound] :: [Int32]
  forM_ extremes $ \n -> do
    let numeric = StdVal (fromIntegral n)
    check "signed word extraction changed the machine value"
      (fromValueToInt32 numeric == (toInteger n,toInteger n))
  check "alias SL must name r10" (getReg (setReg bottom SL (StdVal 9)) R10 == StdVal 9)
  check "pair register writes must resolve aliases"
    (getReg (setReg' bottom (FP,StdVal 7)) R11 == StdVal 7)

testUninitialized :: IO ()
testUninitialized = do
  expectUnknown "uninitialized extraction" (evaluate (fromValue Bottom))
  expectUnknown "uninitialized signed extraction" (evaluate (fst (fromValueToInt32 Bottom)))
  expectUnknown "invalid interval extraction" (evaluate (fromValue (RegVal (interval 2 1))))
  expectUnknown "control numeric extraction" (evaluate (fromValue (CtrVal bottom)))
  forM_ (tagged (7,7)) $ \value -> do
    -- Guard Bottom remains the empty set; register Bottom means unknown input.
    check "guard-bottom identity was changed" (join Bottom value == value)
    check "guard-bottom intersection was changed" (meet Bottom value == Bottom)
    forM_ [joinRegisterValue Bottom value, joinRegisterValue value Bottom] $ \result ->
      check "possibly uninitialized register was narrowed to initialized alternative"
        (all (contains result) [-2147483648,-1,0,7,2147483647])
  forM_ [(+),(-),(*)] $ \operation ->
    expectUnknown "arithmetic manufactured an uninitialized word"
      (evaluate (fromValue (operation Bottom (StdVal 1))))

testTypedArithmetic :: IO ()
testTypedArithmetic = do
  let ranges = [(-2,1),(0,2),(1,1),(2147483647,2147483647)]
      operators :: [(Integer -> Integer -> Integer, Value -> Value -> Value)]
      operators = [((+),(+)),((-),(-)),((*),(*))]
      wrap n = toInteger (fromInteger n :: Int32)
  forM_ operators $ \(concrete,abstract) ->
    forM_ ranges $ \a@(loA,hiA) -> forM_ ranges $ \b@(loB,hiB) ->
      forM_ (tagged a) $ \x -> forM_ (tagged b) $ \y -> do
        let actual = abstract x y
        check "typed arithmetic excluded a concrete machine-word result"
          (all (contains actual) [wrap (concrete n m) | n <- [loA..hiA], m <- [loB..hiB]])
        check "arithmetic retained a stale direct-load memory origin"
          (case actual of MemVal _ -> False; _ -> True)

testControlAlternatives :: IO ()
testControlAlternatives = do
  let saved n = (bottom :: Control)
        { control = setControlGT 0, greaterthan = Map.singleton R0 (RegVal (interval n n)) }
      one = saved 1
      two = saved 2
  check "control equality ignored saved comparison projections" (one /= two)
  check "control partial order claimed unequal projections equal" (cmp one two == Nothing)
  let combined = join one two
  check "common comparison projection lost an alternative"
    (case Map.lookup R0 (greaterthan combined) of
       Just value -> contains value 1 && contains value 2
       Nothing -> False)
  let unrestricted = (bottom :: Control) { control = setControlGT 0 }
  check "control union imported a restriction absent from one alternative"
    (Map.null (greaterthan (join one unrestricted)))
  let routed = one { control = setControlI (setControlB (setControlC (control one))) }
  forM_ [joinRegisterValue Bottom (CtrVal routed), joinRegisterValue (CtrVal routed) Bottom] $ \value ->
    case value of
      CtrVal c -> do
        check "unknown CPSR must permit every supported comparison relation"
          (all (\flag -> flag (control c) == 1)
            [getControlLT,getControlEQ,getControlGT,getControlLO,getControlHI])
        check "unknown live comparison was marked infeasible" (getControlI (control c) == 0)
        check "unknown comparison lost traversal routing metadata"
          (getControlB (control c) == 1 && getControlC (control c) == 1)
        check "unknown comparison retained stale projections"
          (all Map.null [lower c,lowersame c,lessthan c,equal c,greaterthan c,higher c,highersame c,back c])
      _ -> error "control alternative lost its type"

execute :: Instruction -> Stubs -> IO Stubs
execute instruction stub = do
  let taskInput = Task { taskInstr = instruction, taskNextPc = 0, taskCpsr = 0
                       , taskRegisters = bottom, taskMemory = bottom, taskShared = bottom
                       , taskOccurrence = Just (InstructionOccurrence 0 0) }
  result <- executeInstr (emptyCost :: WCET) False taskInput stub
  case task result of
    Executed _ output -> pure output
    _ -> error "register test instruction did not execute"

testPredicatedAlternative :: IO ()
testPredicatedAlternative = do
  compared <- execute (Cmp (Reg R1) (Con 0))
    (Map.fromList [(R1,RegVal (interval 0 1)),(CPSR,CtrVal bottom)])
  let status = getRegStub compared CPSR
  -- Concrete comparison inputs 0 and 1 respectively write 7 and preserve 3.
  output <- execute (Moveq (Reg R0) (Con 7))
    (Map.fromList [(R0,StdVal 3),(CPSR,status)])
  check "uncertain predication lost initialized destination alternative"
    (all (contains (getRegStub output R0)) [3,7])
  unknownOutput <- execute (Moveq (Reg R0) (Con 7))
    (Map.fromList [(R0,Bottom),(CPSR,status)])
  check "uncertain predication replaced an uninitialized skipped destination by 7"
    (all (contains (getRegStub unknownOutput R0)) [-2147483648,0,7,2147483647])
  let unknownStatus = joinRegisterValue Bottom status
  forM_ [Moveq (Reg R0) (Con 7), Movne (Reg R0) (Con 7)] $ \instruction -> do
    actual <- execute instruction (Map.fromList [(R0,StdVal 3),(CPSR,unknownStatus)])
    check "unknown control history excluded a concrete predicate outcome"
      (all (contains (getRegStub actual R0)) [3,7])

testOverwrittenComparison :: IO ()
testOverwrittenComparison = do
  compared <- execute (Cmp (Reg R0) (Con 0))
    (Map.fromList [(R0,RegVal (interval 1 2)), (CPSR,CtrVal bottom)])
  let oldStatus = getRegStub compared CPSR
      instruction = Mov (Reg R0) (Con 7)
      originalFile = setReg (setReg (setReg bottom R0 (RegVal (interval 1 2)))
                              CPSR oldStatus) R15 (StdVal 4)
      taskInput = Task instruction 4 0 originalFile bottom bottom (Just (InstructionOccurrence 0 0))
  -- Cover both cases: the old CPSR is resident in the register file, and a
  -- pending instruction also carries the old status in its execution stubs.
  forM_ [False,True] $ \includeStatus -> do
    moved <- execute instruction (Map.fromList
      ([(R0,RegVal (interval 1 2))] ++ [(CPSR,oldStatus) | includeStatus]))
    completed <- memoryInstr (emptyCost :: WCET) False taskInput moved
    case task completed of
      Done done -> do
        let registers = taskRegisters done
        check "completed move retained its sequential PC" (taskNextPc done == 4)
        check "completed move lost its assigned value" (contains (getReg registers R0) 7)
        case (oldStatus, getReg registers CPSR) of
          (CtrVal old, CtrVal current) -> do
            check "writing a data register must preserve comparison flags"
              (control current == control old)
            check "writing a data register left a stale backward projection"
              (all (Map.notMember R0)
                [lower current,lowersame current,lessthan current,equal current,
                 greaterthan current,higher current,highersame current,back current])
          _ -> error "completed move lost control state"
        branched <- execute (Bgt (Rel 8)) (Map.fromList
          [(R0,getReg registers R0),(R15,StdVal 4),(CPSR,getReg registers CPSR)])
        case getRegStub branched CPSR of
          CtrVal current -> check "taken branch resurrected the overwritten comparison operand"
            (Map.notMember R0 (back current) && contains (getRegStub branched R0) 7)
          _ -> error "branch lost comparison state"
      _ -> error "comparison overwrite test did not retire"

runRegisterDomainTests :: IO ()
runRegisterDomainTests = do
  testNumericSets
  testUninitialized
  testTypedArithmetic
  testControlAlternatives
  testPredicatedAlternative
  testOverwrittenComparison
  putStrLn "register domain tests passed"
