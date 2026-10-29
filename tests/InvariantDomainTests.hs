module InvariantDomainTests (runInvariantDomainTests) where

import Control.Monad (forM_, unless)
import qualified Data.Array as Array
import Data.Bits (bit)
import Data.Either (isLeft)
import qualified Data.Map as Map
import Data.Number.PartialOrd (cmp)

import Analyzer.InvariantDomain
import Analyzer.Lattice (Lattice(..))
import Analyzer.Stack (listToStack)
import Analyzer.ValueAbstraction (Control(..), Value(..))
import Arm.Memory
import Arm.Register
import Arm.RegisterName

check :: String -> Bool -> IO ()
check name result = unless result (error name)

testCollectingLaws :: IO ()
testCollectingLaws = do
  let inputs = map (collecting id) [[],[0],[1],[0,1],[1,0,1],[0,1,2]]
        :: [Collecting Int]
      union = unionCollecting id
      included = includedCollecting (==)
  forM_ inputs $ \a -> do
    check "empty reachability is not the left union identity" (union unreachable a == a)
    check "empty reachability is not the right union identity" (union a unreachable == a)
    check "collecting union is not idempotent" (union a a == a)
    check "collecting inclusion is not reflexive" (included a a)
    forM_ inputs $ \b -> do
      check "collecting union is not commutative" (union a b == union b a)
      check "collecting union is not an upper bound" (included a (union a b) && included b (union a b))
      forM_ inputs $ \c -> do
        check "collecting union is not associative" (union a (union b c) == union (union a b) c)
        check "collecting union is not the least upper bound"
          (not (included a c && included b c) || included (union a b) c)
        check "collecting inclusion is not transitive"
          (not (included a b && included b c) || included a c)
  let uninitialized = collecting show [Bottom]
      initialized = collecting show [RegVal (0,0)]
      mixed = unionCollecting show uninitialized initialized
  check "uninitialized value was confused with unreachable"
    (not (includedCollecting valueIncluded uninitialized unreachable))
  check "finite collecting join dropped the uninitialized alternative"
    (length (alternatives mixed) == 2 && Bottom `elem` alternatives mixed)
  let initialControl = collecting (const ()) [bottom :: Control]
  check "initial comparison metadata was confused with unreachable"
    (not (includedCollecting controlIncluded initialControl unreachable))

testValueCoverage :: IO ()
testValueCoverage = do
  let intervals = [(0,0),(1,1),(0,1),(0,2)]
      values = Bottom : [f i | f <- [RegVal,ConVal,BackVal,PtrVal,PcVal,LrVal,SpVal], i <- intervals]
        ++ [MemVal (i,origins) | i <- intervals, origins <- [[4],[8],[4,8],[8,4]]]
        ++ [StdVal 0,StdVal 1,CharVal 0]
  forM_ values $ \a -> do
    check "valid architectural value does not cover itself" (valueIncluded a a)
    check "value canonicalization changes a stable value" (canonicalValue a == Right a)
    forM_ values $ \b -> forM_ values $ \c ->
      check "architectural value inclusion is not transitive"
        (not (valueIncluded a b && valueIncluded b c) || valueIncluded a c)
  check "same-tag interval widening is not recognized"
    (valueIncluded (RegVal (1,1)) (RegVal (0,2)))
  check "coverage discarded an uninitialized possibility"
    (not (valueIncluded Bottom (RegVal (0x80000000,0x7fffffff))))
  check "coverage equated word tags without transfer correspondence"
    (not (valueIncluded (StdVal 0) (RegVal (0,1))))
  check "coverage changed load provenance"
    (not (valueIncluded (MemVal ((0,0),[4])) (MemVal ((0,1),[8]))))
  check "coverage discarded a provenance alternative"
    (not (valueIncluded (MemVal ((0,0),[4,8])) (MemVal ((0,1),[4]))))
  check "invalid signed interval was accepted as an invariant"
    (case canonicalValue (RegVal (2,1)) of Left _ -> True; _ -> False)
  check "invalid signed interval covered itself"
    (not (valueIncluded (RegVal (2,1)) (RegVal (2,1))))
  forM_ [[],[0],[4,8],[8,4,8],[0xfffffffc]] $ \origins -> do
    let value = MemVal ((0,1),origins)
    check "aligned byte provenance was rejected or rewritten"
      (canonicalValue value == Right value && valueIncluded value value)
  forM_ [[1],[2],[3],[4,5],[0xffffffff]] $ \origins -> do
    let value = MemVal ((0,1),origins)
    check "unaligned byte provenance was accepted" (isLeft (canonicalValue value))
    check "unaligned provenance covered itself" (not (valueIncluded value value))

testControlCoverage :: IO ()
testControlCoverage = do
  let narrow = (bottom :: Control)
        { control = setControlGT 0, greaterthan = Map.singleton SL (RegVal (1,1)) }
      upper = narrow { greaterthan = Map.singleton R10 (RegVal (0,2)) }
      missing = upper { greaterthan = Map.empty }
      modeChanged = upper { control = setControlC (control upper) }
  check "saved comparison interval inclusion is not recognized" (controlIncluded narrow upper)
  check "comparison order ignores strict saved-projection inclusion" (cmp narrow upper == Just LT)
  check "comparison order reverses saved-projection inclusion" (cmp upper narrow == Just GT)
  check "comparison coverage ignored traversal routing" (not (controlIncluded narrow modeChanged))
  check "comparison coverage silently changed sparse projection shape" (not (controlIncluded narrow missing))
  check "initial comparison metadata was treated as unreachable"
    (not (controlIncluded bottom narrow))
  case canonicalControl narrow of
    Left problem -> error problem
    Right normalized -> do
      check "saved projection register alias was not canonicalized"
        (map fromEnum (Map.keys (greaterthan normalized)) == [fromEnum R10])
      check "comparison canonicalization is not idempotent"
        (canonicalControl normalized == Right normalized)
  let malformed = narrow { greaterthan = Map.singleton R0 (CtrVal bottom) }
  check "nested comparison projection was accepted"
    (case canonicalControl malformed of Left _ -> True; _ -> False)
  check "malformed projection claimed to cover itself" (not (controlIncluded malformed malformed))
  let registersA = setReg bottom R10 (RegVal (1,1))
      registersB = setReg bottom SL (RegVal (0,2))
  check "register coverage does not respect alias identity" (registersIncluded registersA registersB)
  check "register coverage changed an uninitialized slot"
    (not (registersIncluded registersA (setReg registersB R1 (RegVal (0,2)))))

testControlAdmission :: IO ()
testControlAdmission = do
  let fields =
        [("lower",\entries status -> status {lower = entries}),
         ("lowersame",\entries status -> status {lowersame = entries}),
         ("lessthan",\entries status -> status {lessthan = entries}),
         ("equal",\entries status -> status {equal = entries}),
         ("greaterthan",\entries status -> status {greaterthan = entries}),
         ("higher",\entries status -> status {higher = entries}),
         ("highersame",\entries status -> status {highersame = entries}),
         ("back",\entries status -> status {back = entries})]
      invalid description status = do
        check (description ++ " was admitted") (isLeft (canonicalControl status))
        check (description ++ " covered itself") (not (controlIncluded status status))
        check (description ++ " was admitted through CtrVal")
          (isLeft (canonicalValue (CtrVal status)))
        check (description ++ " covered itself through CtrVal")
          (not (valueIncluded (CtrVal status) (CtrVal status)))
  forM_ [0..23] $ \position ->
    invalid ("unsupported comparison bit " ++ show position)
      ((bottom :: Control) {control = bit position})
  forM_ [bottom, (bottom :: Control) {control = 0xff000000}] $ \status ->
    check "empty comparison maps or supported control bits were rejected"
      (canonicalControl status == Right status && controlIncluded status status)
  forM_ fields $ \(field,withProjection) -> do
    forM_ [R15,PC,CPSR] $ \register ->
      invalid (field ++ " projection on " ++ show register)
        (withProjection (Map.singleton register (RegVal (0,1))) bottom)
    forM_ [CtrVal bottom,RegVal (2,1),MemVal ((0,1),[3])] $ \value ->
      invalid (field ++ " malformed projection value")
        (withProjection (Map.singleton R0 value) bottom)
    -- Disabled maps may retain calculated restrictions, and writes may leave
    -- enabled relations with no restriction. Neither shape changes feasibility.
    forM_ [0,0xff000000] $ \mask ->
      forM_ [Map.empty,Map.singleton R0 Bottom,Map.singleton R0 (RegVal (0,1))] $ \entries -> do
        let status = withProjection entries ((bottom :: Control) {control = mask})
        check (field ++ " valid sparse projection was rejected")
          (canonicalControl status == Right status && controlIncluded status status)
    forM_ [R0 .. SL] $ \register ->
      if canonicalRegister register < R15 then do
        let status = withProjection (Map.singleton register (RegVal (0,1))) bottom
            expected = withProjection (Map.singleton (canonicalRegister register) (RegVal (0,1))) bottom
        check (field ++ " data-register alias was rejected")
          (canonicalControl status == Right expected && controlIncluded status expected)
      else pure ()

testRegisterAdmission :: IO ()
testRegisterAdmission = do
  let numeric = [RegVal (0,1),BackVal (0,1),PtrVal (0,1),PcVal (0,1),
                 LrVal (0,1),SpVal (0,1),ConVal (0,1),MemVal ((0,1),[4]),
                 StdVal 1,CharVal 1]
      values = Bottom : CtrVal bottom : numeric
  check "empty operand buffer was rejected" (canonicalStubs Map.empty == Right Map.empty)
  forM_ [R0 .. SL] $ \register -> forM_ values $ \value -> do
    let file = setReg bottom register value
        buffer = Map.singleton register value
        normalized = Map.singleton (canonicalRegister register) value
        admitted = case (canonicalRegister register,value) of
          (_,Bottom) -> True
          (CPSR,CtrVal _) -> True
          (CPSR,_) -> False
          (_,CtrVal _) -> False
          _ -> True
        description = "architectural slot " ++ show (register,value)
    check (description ++ " has incorrect register-file admission")
      (if admitted then canonicalRegisters file == Right file else isLeft (canonicalRegisters file))
    check (description ++ " has incorrect operand-buffer admission")
      (if admitted then canonicalStubs buffer == Right normalized else isLeft (canonicalStubs buffer))
    check (description ++ " has incorrect self coverage")
      (registersIncluded file file == admitted)
    case canonicalStubs buffer of
      Right result -> check (description ++ " retained an alias constructor")
        (map fromEnum (Map.keys result) == [fromEnum (canonicalRegister register)])
      Left _ -> pure ()
  forM_ [RegVal (2,1),MemVal ((0,1),[3]),
         CtrVal ((bottom :: Control) {control = 1})] $ \value ->
    forM_ [R0,CPSR] $ \register -> do
      let file = setReg bottom register value
      check "malformed architectural value was admitted in a register file"
        (isLeft (canonicalRegisters file) && not (registersIncluded file file))
      check "malformed architectural value was admitted in an operand buffer"
        (isLeft (canonicalStubs (Map.singleton register value)))
  let shortFile = Registers (Array.listArray (R0,R15) (repeat Bottom))
  check "register-file admission ignored missing CPSR"
    (isLeft (canonicalRegisters shortFile) && not (registersIncluded shortFile shortFile))

testMemoryCoverage :: IO ()
testMemoryCoverage = do
  let values = Array.listArray (1,2) [RegVal (1,1),Bottom]
      narrow = DataMem values
      upper = DataMem (values Array.// [(1,RegVal (0,2))])
      initialized = DataMem (values Array.// [(2,RegVal (0x80000000,0x7fffffff))])
      shifted = DataMem (Array.listArray (2,3) [RegVal (0,2),Bottom])
  check "identical data memories must compare equal" (compare narrow narrow == EQ)
  check "data-memory interval inclusion not recognized" (dataMemIncluded narrow upper)
  check "data-memory inclusion ignored address bounds" (not (dataMemIncluded narrow shifted))
  check "data-memory inclusion discarded uninitialized cell" (not (dataMemIncluded narrow initialized))
  let sharedA = (bottom :: SharedMemory) { datam = narrow, stack = listToStack [(4,StdVal 1)] }
      sharedB = sharedA { datam = upper }
      otherStack = sharedB { stack = listToStack [(8,StdVal 1)] }
  check "shared-memory inclusion does not lift data-memory inclusion" (sharedMemoryIncluded sharedA sharedB)
  check "shared-memory inclusion ignored stack layout" (not (sharedMemoryIncluded sharedA otherStack))
  check "memory canonicalization changes valid state" (canonicalSharedMemory sharedA == Right sharedA)
  let invalid = DataMem (Array.listArray (1,1) [CtrVal bottom])
  check "word-memory invariant accepted comparison metadata"
    (case canonicalDataMem invalid of Left _ -> True; _ -> False)
  check "invalid word-memory invariant covered itself" (not (dataMemIncluded invalid invalid))

runInvariantDomainTests :: IO ()
runInvariantDomainTests = do
  testCollectingLaws
  testValueCoverage
  testControlCoverage
  testControlAdmission
  testRegisterAdmission
  testMemoryCoverage
  putStrLn "invariant domain tests passed"
