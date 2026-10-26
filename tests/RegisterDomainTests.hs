module RegisterDomainTests (runRegisterDomainTests) where

import Control.Exception (SomeException, evaluate, try)
import Control.Monad (forM_, unless)
import qualified Data.Array as Array
import Data.Int (Int32)
import Data.List (isInfixOf)
import qualified Data.Map as Map
import Data.Number.PartialOrd (cmp)
import Data.Word (Word32)

import Analyzer.Lattice (Lattice(..))
import Analyzer.ARM5StagePipeline (memoryInstr_)
import Analyzer.PipelineModel (WCET, FiveStagePipeline(..))
import Analyzer.ValueAbstraction (Value(..), Control(..), Interval)
import Arm.Instruction
import qualified Arm.Encoder as Encoder
import Arm.Memory (SharedMemory(..), DataMem(..))
import Arm.Operand
import Arm.ParseLib (papply)
import Arm.Parser (pMrg)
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

aliasPairs :: [(RegisterName, RegisterName)]
aliasPairs = [(SL,R10),(FP,R11),(IP,R12),(SP,R13),(LR,R14),(PC,R15)]

testRegisterIdentity :: IO ()
testRegisterIdentity = do
  let names = [R0,R1,R2,R3,R4,R5,R6,R7,R8,R9,R10,R11,R12,R13,R14,R15,
               CPSR,FP,IP,SP,LR,PC,SL]
      identity = [0..16] ++ [11,12,13,14,15,10]
  check "register constructor enumeration changed" (map fromEnum names == [0..22])
  forM_ (zip names identity) $ \(r,n) -> do
    check "canonical register has the wrong architectural identity"
      (fromEnum (canonicalRegister r) == n)
    check "register equality is not reflexive" (r == r)
    check "register normalization is not idempotent"
      (fromEnum (canonicalRegister (canonicalRegister r)) == n)
  forM_ names $ \a -> forM_ names $ \b -> do
    check "register equality is not symmetric" ((a == b) == (b == a))
    check "register equality and ordering disagree" ((a == b) == (compare a b == EQ))
    check "register ordering is not antisymmetric"
      (compare a b == case compare b a of LT -> GT; EQ -> EQ; GT -> LT)
    check "hazard identity differs from register identity"
      (cpsrGetByName b (cpsrSetByName a 0) == if a == b then 1 else 0)
    forM_ names $ \c -> do
      check "register equality is not transitive" (not (a == b && b == c) || a == c)
      check "register ordering is not transitive" (not (a <= b && b <= c) || a <= c)
  let allNames = Map.fromList [(r,StdVal 9) | r <- names]
  check "a register map contains separate alias identities" (Map.size allNames == 17)
  forM_ aliasPairs $ \(alias,reg) -> do
    forM_ [(alias,reg),(reg,alias)] $ \(writer,reader) -> do
      let values = Map.singleton writer (StdVal 9)
      check "register map lookup missed an alias" (Map.lookup reader values == Just (StdVal 9))
      check "register map deletion missed an alias" (Map.null (Map.delete reader values))
      check "register map insertion duplicated an alias"
        (Map.size (Map.insert reader (StdVal 7) values) == 1)
      check "register array access missed an alias"
        (getReg (setReg bottom writer (StdVal 9)) reader == StdVal 9)
      check "register stub access missed an alias"
        (getRegStub (setRegStub Map.empty writer (StdVal 9)) reader == StdVal 9 &&
         getRegStub values reader == StdVal 9)
      check "register hazard clear missed an alias"
        (cpsrClearByName reader (cpsrSetByName writer 0) == 0)
      check "source-register encoding differs by alias"
        (Encoder.encode (Mov (Reg R0) (Reg writer)) == Encoder.encode (Mov (Reg R0) (Reg reader)))
      check "destination-register encoding differs by alias"
        (Encoder.encode (Mov (Reg writer) (Con 7)) == Encoder.encode (Mov (Reg reader) (Con 7)))
    let Registers array = setReg bottom alias (StdVal 9)
    check "register arrays must retain canonical indices"
      (Array.indices array == [R0 .. CPSR] && array Array.! reg == StdVal 9)
  -- These expected ranges are architectural register numbers, independent of
  -- the source constructors' preserved enumeration after CPSR.
  forM_ [("{sl-fp}",[10,11]),("{r9-fp}",[9,10,11]),("{fp-ip}",[11,12]),
         ("{sp-pc}",[13,14,15]),("{sl-r12}",[10,11,12]),("{sl,fp,ip,sp,lr,pc}",[10..15])] $
    \(input,expected) -> case papply pMrg input of
      [(Mrg actual,"")] -> check ("incorrect alias register range: " ++ input)
        (map fromEnum actual == expected)
      _ -> error ("register range did not parse: " ++ input)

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

testAliasComparisons :: IO ()
testAliasComparisons =
  forM_ aliasPairs $ \(alias,reg) ->
    -- PC comparisons deliberately remain outside the projection transformer.
    unless (reg == R15) $ forM_ [(alias,reg),(reg,alias),(alias,alias)] $ \(left,right) -> do
      compared <- execute (Cmp (Reg left) (Reg right))
        (Map.fromList [(alias,RegVal (interval (-2) 2)),(CPSR,CtrVal bottom)])
      case getRegStub compared CPSR of
        CtrVal status -> check "self-comparison through an alias admitted strict inequality"
          (getControlEQ (control status) == 1 &&
           all (\flag -> flag (control status) == 0) [getControlLT,getControlGT,getControlLO,getControlHI])
        _ -> error "alias comparison lost control state"

testAliasMultipleTransfers :: IO ()
testAliasMultipleTransfers = do
  let values = (R0,StdVal 100) : [(r,StdVal (fromIntegral (10 + n))) | (r,n) <- zip [R10 .. R15] [0..5]]
      registers = foldl setReg' bottom values
      before = Task Nop 4 0 registers bottom bottom (Just (InstructionOccurrence 0 0))
      stub = Map.fromList values
      memoryStep instruction = do
        result <- memoryInstr_ (emptyCost :: WCET) before { taskInstr = instruction } stub
        case task result of
          Done completed -> pure completed
          _ -> error "alias multiple-register operation did not retire"
      reject description instruction = do
        result <- try (memoryStep instruction >> pure ()) :: IO (Either SomeException ())
        case result of
          Left problem -> check (description ++ ": wrong diagnostic: " ++ show problem)
            ("MEMORY UNKNOWN" `isInfixOf` show problem)
          Right () -> error (description ++ ": accepted")
  stored <- memoryStep (Stmia (Reg R0) (Mrg [PC,LR,SP,IP,FP,SL]))
  let DataMem memory = datam (taskShared stored)
  check "alias multiple-register list did not store in architectural order"
    ([memory Array.! n | n <- [25..30]] == [StdVal n | n <- [10..15]])
  forM_ aliasPairs $ \(alias,reg) -> do
    reject "duplicate alias in register list" (Stmia (Reg R0) (Mrg [alias,reg]))
    reject "aliased writeback base in register list" (Stmia (Aut (Reg alias)) (Mrg [reg]))
    reject "canonical writeback base in aliased register list" (Stmia (Aut (Reg reg)) (Mrg [alias]))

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
testOverwrittenComparison =
  forM_ ((R0,R0) : [(a,b) | (alias,reg) <- aliasPairs, reg /= R15,
                           (a,b) <- [(alias,reg),(reg,alias)]]) $ \(comparedName,writtenName) -> do
    let reg = canonicalRegister comparedName
    compared <- execute (Cmp (Reg comparedName) (Con 0))
      (Map.fromList [(reg,RegVal (interval 1 2)), (CPSR,CtrVal bottom)])
    let oldStatus = getRegStub compared CPSR
        instruction = Mov (Reg writtenName) (Con 7)
        originalFile = setReg (setReg (setReg bottom reg (RegVal (interval 1 2)))
                                CPSR oldStatus) R15 (StdVal 4)
        taskInput = Task instruction 4 0 originalFile bottom bottom (Just (InstructionOccurrence 0 0))
    -- Cover both cases: the old CPSR is resident in the register file, and a
    -- pending instruction also carries the old status in its execution stubs.
    forM_ [False,True] $ \includeStatus -> do
      moved <- execute instruction (Map.fromList
        ([(reg,RegVal (interval 1 2))] ++ [(CPSR,oldStatus) | includeStatus]))
      completed <- memoryInstr (emptyCost :: WCET) False taskInput moved
      case task completed of
        Done done -> do
          let registers = taskRegisters done
          check "completed move retained its sequential PC" (taskNextPc done == 4)
          check "completed move lost its assigned value" (contains (getReg registers reg) 7)
          case (oldStatus, getReg registers CPSR) of
            (CtrVal old, CtrVal current) -> do
              check "writing a data register must preserve comparison flags"
                (control current == control old)
              check "writing a data register left a stale backward projection"
                (all (Map.notMember reg)
                  [lower current,lowersame current,lessthan current,equal current,
                   greaterthan current,higher current,highersame current,back current])
            _ -> error "completed move lost control state"
          branched <- execute (Bgt (Rel 8)) (Map.fromList
            [(reg,getReg registers reg),(R15,StdVal 4),(CPSR,getReg registers CPSR)])
          case getRegStub branched CPSR of
            CtrVal current -> check "taken branch resurrected the overwritten comparison operand"
              (Map.notMember reg (back current) && contains (getRegStub branched reg) 7)
            _ -> error "branch lost comparison state"
        _ -> error "comparison overwrite test did not retire"

runRegisterDomainTests :: IO ()
runRegisterDomainTests = do
  testRegisterIdentity
  testAliasComparisons
  testAliasMultipleTransfers
  testNumericSets
  testUninitialized
  testTypedArithmetic
  testControlAlternatives
  testPredicatedAlternative
  testOverwrittenComparison
  putStrLn "register domain tests passed"
