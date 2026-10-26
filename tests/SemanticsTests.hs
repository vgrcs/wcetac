module SemanticsTests (runSemanticsTests) where

import Control.Exception (SomeException, displayException, evaluate, try)
import Control.Monad (forM_, unless)
import Data.Bits (shiftL, (.|.), (.&.))
import Data.Int (Int32)
import Data.List (elemIndex, intersect, isInfixOf, permutations, subsequences)
import qualified Data.Map as Map
import qualified Data.Sequence as Seq
import Data.Word (Word32, Word64)
import System.Timeout (timeout)

import Analyzer.ARM5StagePipeline (backwardAnalysis2, compareRegs2)
import Analyzer.Lattice (Lattice(..))
import Analyzer.LRU
import Analyzer.PipelineModel (WCET, FiveStagePipeline(..))
import Analyzer.ValueAbstraction (Control(..), Interval, Value(..))
import Arm.Decoder (decode)
import Arm.Encoder (encode)
import Arm.Instruction
import Arm.Operand
import Arm.Pipeline (AbsTaskState(..), Cost(emptyCost), InstructionOccurrence(..), Reason(..), Stage(..), Task(..), TaskState(..))
import Arm.Register (cpsrSetByName, getRegStub, getReg, setReg)
import Arm.RegisterName

check :: String -> Bool -> IO ()
check description condition = unless condition (error description)

expectRejected :: String -> IO a -> IO ()
expectRejected description action = do
  result <- try (action >> return ()) :: IO (Either SomeException ())
  case result of
    Left _ -> return ()
    Right _ -> error (description ++ ": accepted unsupported input")

-- The oracle uses concrete signed Int32 conversion, independently of the
-- abstract domain's bounds and signed conversion helper.
signed :: Word32 -> Integer
signed = toInteger . (fromIntegral :: Word32 -> Int32)

wrap :: Integer -> Integer
wrap = toInteger . (fromInteger :: Integer -> Int32)

interval :: (Integer, Integer) -> Interval
interval (lo, hi) = (fromInteger lo, fromInteger hi)

contains :: Interval -> Integer -> Bool
contains (lo, hi) value = signed lo <= value && value <= signed hi

testArithmetic :: IO ()
testArithmetic = do
  let small = [(lo, hi) | lo <- [-4..4], hi <- [lo..4]]
      edges = [(-2147483648, -2147483645), (2147483644, 2147483647)
              ,(-514, -510), (-1, 1), (65534, 65537), (0, 3)]
      cases = [(a, b) | a <- small, b <- small]
           ++ [(a, b) | a <- edges, b <- edges]
      operators :: [(String, Integer -> Integer -> Integer, Interval -> Interval -> Interval)]
      operators = [("addition", (+), (+)), ("subtraction", (-), (-)), ("multiplication", (*), (*))]
  forM_ operators $ \(name, concrete, abstract) ->
    forM_ cases $ \(a@(loA, hiA), b@(loB, hiB)) -> do
      let result@(lo, hi) = abstract (interval a) (interval b)
          outcomes = [wrap (concrete x y) | x <- [loA..hiA], y <- [loB..hiB]]
      check (name ++ " produced invalid bounds for " ++ show (a, b)) (signed lo <= signed hi)
      check (name ++ " excluded a concrete outcome for " ++ show (a, b))
        (all (contains result) outcomes)
  let unary :: [(String, Integer -> Integer, Interval -> Interval)]
      unary = [("abs", abs, abs), ("negate", negate, negate), ("signum", signum, signum)]
  forM_ unary $ \(name, concrete, abstract) ->
    forM_ (small ++ edges) $ \bounds@(lo, hi) ->
      check (name ++ " excluded a concrete outcome for " ++ show bounds)
        (all (contains (abstract (interval bounds)) . wrap . concrete) [lo..hi])
  check "subtraction [1,2]-[1,2] must contain both extrema"
    (interval (1,2) - interval (1,2) == interval (-1,1))
  check "values below -512 must remain representable"
    (interval (-600,-550) + interval (0,0) == interval (-600,-550))
  check "singleton signed overflow must wrap exactly"
    (interval (2147483647,2147483647) + interval (1,1) == interval (-2147483648,-2147483648))
  check "multiplication must include intermediate wrapped values"
    (contains (interval (0,65536) * interval (65536,65536)) 65536)

testBackwardMembership :: IO ()
testBackwardMembership = do
  let stub = Map.singleton R1 (RegVal (interval (-7,9)))
      bounds = [(lo,hi) | lo <- [-4..4], hi <- [lo..4]] ++ [(1,0), (4,-4)]
  forM_ bounds $ \range@(lo,hi) -> forM_ [-6..6] $ \constant -> do
    actual <- backwardAnalysis2 stub (Con (fromInteger constant)) (RegVal (interval range))
    let expected = if constant `elem` [lo..hi] then stub else Map.empty
    check ("backward constant membership disagrees with enumeration: " ++ show (range,constant))
      (actual == expected)
  absent <- backwardAnalysis2 stub (Con 0) Bottom
  check "Bottom cannot contain a constant" (Map.null absent)
  let wholeRange = RegVal (interval (-2147483648,2147483647))
  result <- timeout 1000000 (backwardAnalysis2 stub (Con 0) wholeRange >>= evaluate . (== stub))
  check "full signed range membership must terminate without enumerating it" (result == Just True)

testSignedGuards :: IO ()
testSignedGuards = do
  let small = [(lo,hi) | lo <- [-2..2], hi <- [lo..2]]
      edges = [(-2147483648,-2147483646), (2147483645,2147483647)
              ,(-513,-511), (-1,1), (0,2), (65535,65537)]
      relations :: [(Int, Integer -> Integer -> Bool)]
      relations = [(0,(<)), (1,(==)), (2,(>))]
      hull xs = RegVal (interval (minimum xs, maximum xs))
      impossible result = all (== Bottom) (Map.elems result)
  -- Distinct registers range independently, even when their intervals coincide.
  forM_ relations $ \(mode, relation) ->
    forM_ ([(a,b) | a <- small, b <- small] ++ [(a,b) | a <- edges, b <- edges]) $ \(a@(loA,hiA),b@(loB,hiB)) -> do
      let stub = Map.fromList [(R0,RegVal (interval a)), (R1,RegVal (interval b))]
          feasible = [(x,y) | x <- [loA..hiA], y <- [loB..hiB], relation x y]
      actual <- compareRegs2 stub (Reg R0) (Reg R1) mode
      check ("signed register guard differs from concrete projection: " ++ show (mode,a,b))
        (if null feasible then impossible actual
         else Map.lookup R0 actual == Just (hull (map fst feasible))
           && Map.lookup R1 actual == Just (hull (map snd feasible)))
  forM_ relations $ \(mode,relation) ->
    forM_ (small ++ edges) $ \range@(lo,hi) -> do
      let stub = Map.singleton R0 (RegVal (interval range))
      forM_ ([-3..3] ++ [-2147483648,-2147483647,2147483646,2147483647]) $ \constant -> do
        let feasible = filter (\x -> relation x constant) [lo..hi]
        actual <- compareRegs2 stub (Reg R0) (Con (fromInteger constant)) mode
        check ("signed constant guard differs from concrete projection: " ++ show (mode,range,constant))
          (if null feasible then impossible actual else Map.lookup R0 actual == Just (hull feasible))
      -- Comparing a register with itself has a stronger relation than two
      -- independent registers with identical intervals. Include an ARM alias.
      same <- compareRegs2 stub (Reg R0) (Reg R0) mode
      aliased <- compareRegs2 (Map.singleton R11 (RegVal (interval range))) (Reg FP) (Reg R11) mode
      check "signed self-comparison must respect register identity"
        (if mode == 1 then same == stub && Map.lookup R11 aliased == Just (RegVal (interval range))
         else impossible same && impossible aliased)

testUnsignedGuards :: IO ()
testUnsignedGuards = do
  let small = [(lo,hi) | lo <- [-3..3], hi <- [lo..3]]
      edges = [(-2147483648,-2147483646), (2147483645,2147483647)
              ,(-2,0), (-1,1), (-3,-1), (0,2)]
      unsigned value = toInteger (fromInteger value :: Word32)
      relations :: [(Int, Integer -> Integer -> Bool)]
      relations = [(3,(<)), (4,(>))]
      hull xs = RegVal (interval (minimum xs, maximum xs))
      impossible result = all (== Bottom) (Map.elems result)
  -- This oracle enumerates concrete signed words and compares their unsigned
  -- Word32 interpretations; it does not reuse the implementation's segments.
  forM_ relations $ \(mode,relation) ->
    forM_ ([(a,b) | a <- small, b <- small] ++ [(a,b) | a <- edges, b <- edges]) $ \(a@(loA,hiA),b@(loB,hiB)) -> do
      let stub = Map.fromList [(R0,RegVal (interval a)), (R1,RegVal (interval b))]
          feasible = [(x,y) | x <- [loA..hiA], y <- [loB..hiB], relation (unsigned x) (unsigned y)]
      actual <- compareRegs2 stub (Reg R0) (Reg R1) mode
      check ("unsigned register guard differs from concrete projection: " ++ show (mode,a,b))
        (if null feasible then impossible actual
         else Map.lookup R0 actual == Just (hull (map fst feasible))
           && Map.lookup R1 actual == Just (hull (map snd feasible)))
  forM_ relations $ \(mode,relation) ->
    forM_ (small ++ edges) $ \range@(lo,hi) -> do
      let stub = Map.singleton R0 (RegVal (interval range))
      forM_ ([-4..4] ++ [-2147483648,-2147483647,2147483646,2147483647]) $ \constant -> do
        let feasible = filter (\x -> relation (unsigned x) (unsigned constant)) [lo..hi]
        actual <- compareRegs2 stub (Reg R0) (Con (fromInteger constant)) mode
        check ("unsigned constant guard differs from concrete projection: " ++ show (mode,range,constant))
          (if null feasible then impossible actual else Map.lookup R0 actual == Just (hull feasible))
      same <- compareRegs2 stub (Reg R0) (Reg R0) mode
      aliased <- compareRegs2 (Map.singleton R11 (RegVal (interval range))) (Reg FP) (Reg R11) mode
      check "strict unsigned self/alias comparison must be infeasible" (impossible same && impossible aliased)
  -- Large ranges are checked algebraically, without enumerating 2^32 words.
  let top = Map.singleton R0 (RegVal (interval (-2147483648,2147483647)))
      fullRangeCases = [(3,0,Nothing), (4,4294967295,Nothing)
                       ,(3,2147483648,Just (0,2147483647))
                       ,(4,2147483647,Just (-2147483648,-1))
                       ,(4,2147483648,Just (-2147483647,-1))
                       ,(3,2147483647,Just (0,2147483646))
                       ,(3,1,Just (0,0)), (4,4294967294,Just (-1,-1))]
  forM_ fullRangeCases $ \(mode,constant,expected) -> do
    actual <- compareRegs2 top (Reg R0) (Con constant) mode
    check ("unsigned full-range boundary projection failed: " ++ show (mode,constant))
      (case expected of Nothing -> impossible actual; Just bounds -> Map.lookup R0 actual == Just (RegVal (interval bounds)))

testUnsupportedPcProjection :: IO ()
testUnsupportedPcProjection = do
  let stub = Map.fromList [(R0,RegVal (4,4)), (R15,StdVal 4), (CPSR,CtrVal bottom)]
      operands = [(Reg pc,Con 4) | pc <- [PC,R15]] ++
                 [(Reg pc,Reg R0) | pc <- [PC,R15]] ++
                 [(Reg R0,Reg pc) | pc <- [PC,R15]] ++
                 [(Reg left,Reg right) | left <- [PC,R15], right <- [PC,R15]]
  forM_ operands $ \(left,right) -> forM_ [0..4] $ \mode -> do
    result <- try (compareRegs2 stub left right mode >> pure ()) :: IO (Either SomeException ())
    check ("PC projection needs an explicit unsupported-semantics result: " ++ show (left,right,mode)) $
      case result of
        Left err -> "SEMANTICS UNKNOWN: PC comparison projection is unsupported"
                    `isInfixOf` displayException err
        Right () -> False

-- Run the real compare and predicated-move stage transfers. The expected
-- destination comes from enumerating independent concrete comparison operands,
-- old destination values, and source-register values. Flags encode
-- possible relations, so a predicate can permit both writing and preserving r0.
testPredicatedMoves :: IO ()
testPredicatedMoves = do
  let ranges = [(lo,hi) | lo <- [-2..2], hi <- [lo..2]]
      unsigned value = toInteger (fromInteger value :: Word32)
      cases :: [(Instruction, Integer -> Integer -> Bool, [Integer])]
      cases = [(constructor (Reg R0) operand,predicate,newValues)
              | (constructor,predicate) <-
                  [(Moveq,(==)),(Movne,(/=)),(Movlt,(<)),(Movge,(>=)),
                   (Movls,\x y -> unsigned x <= unsigned y),
                   (Movhi,\x y -> unsigned x > unsigned y)]
              , (operand,newValues) <- [(Con 7,[7]),(Reg R2,[7,8])]]
      mkTask instruction = Task
        { taskInstr = instruction, taskNextPc = 0, taskCpsr = 0
        , taskRegisters = bottom, taskMemory = bottom, taskShared = bottom
        , taskOccurrence = Just (InstructionOccurrence 0 0) }
      cycles = emptyCost :: WCET
      execute instruction stub = do
        result <- executeInstr cycles False (mkTask instruction) stub
        case task result of
          Executed _ updated -> pure updated
          _ -> fail ("instruction did not execute: " ++ show instruction)
      baseStub left right = Map.fromList
        [(R0, RegVal (interval (-7,-6))), (R1, RegVal (interval left))
        ,(R2, RegVal (interval (7,8))), (R3, RegVal (interval right))
        ,(CPSR, CtrVal bottom)]
      compareStub left right = do
        let stub = baseStub left right
            -- Decode supplies only this instruction's dependencies to Cmp;
            -- its resulting CPSR is then forwarded to the next instruction.
            operands = Map.filterWithKey (\register _ -> register `elem` [R1,R3,CPSR]) stub
        compared <- execute (Cmp (Reg R1) (Reg R3)) operands
        pure (Map.union compared stub)
  forM_ ranges $ \left@(loA,hiA) -> forM_ ranges $ \right@(loB,hiB) -> do
    compared <- compareStub left right
    forM_ cases $ \(instruction, predicate, newValues) -> do
      actual <- execute instruction compared
      let outcomes = [if predicate x y then new else old
                     | x <- [loA..hiA], y <- [loB..hiB]
                     , old <- [-7,-6], new <- newValues]
          expected = RegVal (interval (minimum outcomes, maximum outcomes))
      check ("predicated move differs from concrete outcomes: " ++ show (instruction,left,right))
        (getRegStub actual R0 == expected)

  -- No comparison history also permits executing or skipping. Check both an
  -- absent control value and an explicitly empty Control value.
  forM_ [Bottom,CtrVal bottom] $ \status ->
    forM_ cases $ \(instruction,_,newValues) -> do
      let stub = Map.insert CPSR status (baseStub (0,0) (0,0))
          outcomes = [-7,-6] ++ newValues
      actual <- execute instruction stub
      check ("missing flags dropped a conditional-move outcome: " ++ show instruction)
        (getRegStub actual R0 == RegVal (interval (minimum outcomes,maximum outcomes)))

  -- A compare in flight owns CPSR. Decode must wait rather than consume stale
  -- condition flags; after release, the move can execute with the new compare.
  compared <- compareStub (1,1) (0,0)
  forM_ cases $ \(instruction, predicate, newValues) -> do
    let waiting = (mkTask instruction) { taskCpsr = cpsrSetByName CPSR 0 }
    blocked <- decodeInstr cycles waiting compared
    check ("conditional move did not wait for pending CPSR: " ++ show instruction)
      (stage blocked == DI && case task blocked of Stalled Data _ _ -> True; _ -> False)
    decoded <- decodeInstr cycles (mkTask instruction) compared
    check ("conditional move did not resume after CPSR release: " ++ show instruction)
      (stage decoded == EX && case task decoded of Decoded _ _ -> True; _ -> False)
    actual <- execute instruction compared
    let outcomes = [if predicate 1 0 then new else old | old <- [-7,-6], new <- newValues]
    check ("resumed conditional move used the wrong comparison: " ++ show instruction)
      (getRegStub actual R0 == RegVal (interval (minimum outcomes, maximum outcomes)))

-- Newly supported writers must invalidate saved comparison operands at the
-- common memory stage, including alias spellings and skipped predication.
testNewWriterProjectionInvalidation :: IO ()
testNewWriterProjectionInvalidation = forM_ [-2,2] $ \comparedValue -> do
  let cycles = emptyCost :: WCET
      mkTask instruction file = Task instruction 4 0 file bottom bottom
                                 (Just (InstructionOccurrence 0 0))
      execute instruction stub = do
        result <- executeInstr cycles False (mkTask instruction bottom) stub
        case task result of
          Executed _ updated -> pure updated
          _ -> fail "projection fixture did not execute"
      old = (comparedValue,comparedValue)
      selected = if comparedValue < 0 then (7,7) else old
      inverted = -comparedValue-1
      cases = [(Bic (Reg SL) (Reg R10) (Con 1),old),
               (Movlt (Reg SL) (Con 7),selected),
               (Movlt (Reg SL) (Reg R2),selected),
               (Mvn (Reg SL) (Reg R10),(inverted,inverted))]
  compared <- execute (Cmp (Reg R10) (Con 0))
    (Map.fromList [(R10,RegVal (interval old)), (CPSR,CtrVal bottom)])
  let oldStatus = getRegStub compared CPSR
      originalFile = setReg (setReg (setReg bottom R10 (RegVal (interval old)))
                       CPSR oldStatus) R15 (StdVal 4)
  forM_ cases $ \(instruction,expected) -> forM_ [False,True] $ \carryStatus -> do
    output <- execute instruction (Map.fromList
      ([(R10,RegVal (interval old)),(R2,RegVal (7,7)),(CPSR,oldStatus)]))
    let forwarded = if carryStatus then output else Map.delete CPSR output
    finished <- memoryInstr cycles False (mkTask instruction originalFile) forwarded
    case task finished of
      Done completed -> do
        check ("new writer lost its result: " ++ show instruction)
          (getReg (taskRegisters completed) R10 == RegVal (interval expected))
        case (oldStatus,getReg (taskRegisters completed) CPSR) of
          (CtrVal previous,CtrVal current) -> do
            check "new writer changed comparison flags" (control previous == control current)
            check ("new writer retained a stale aliased projection: " ++ show instruction)
              (all (Map.notMember R10)
                [lower current,lowersame current,lessthan current,equal current,
                 greaterthan current,higher current,highersame current,back current])
          _ -> fail "new writer lost CPSR"
      _ -> fail "new writer failed to complete"

concreteCache :: Int -> [Address] -> Cache
concreteCache capacity addresses = Seq.fromList
  (map (\addr -> [(addr, OpCode (fromIntegral addr))]) addresses
   ++ replicate (capacity - length addresses) [])

cacheAge :: Cache -> Address -> Maybe Int
cacheAge cache addr = case access cache addr of
  Hit age -> Just age
  Miss -> Nothing

testCaches :: IO ()
testCaches = do
  -- All concrete LRU states of a three-line cache over four distinct blocks.
  let states = concatMap permutations (filter ((<= 3) . length) (subsequences [0..3]))
  forM_ states $ \a -> forM_ states $ \b -> do
    let ca = concreteCache 3 a
        cb = concreteCache 3 b
    merged <- mergeLRU ca cb (>) intersect
    reversed <- mergeLRU cb ca (>) intersect
    check "must-cache join must be commutative" (merged == reversed)
    check "L1/L2 boxes must use the checked must-cache join"
      (mergeBoxLRU (L1Box ca) (L1Box cb) (>) intersect == L1Box merged
       && mergeBoxLRU (L2Box ca) (L2Box cb) (>) intersect == L2Box merged)
    forM_ [0..3] $ \addr -> do
      let expected = case (elemIndex addr a, elemIndex addr b) of
            (Just ageA, Just ageB) -> Just (max ageA ageB)
            _ -> Nothing
      check ("must-cache residency/age differs from concrete paths: " ++ show (a,b,addr))
        (cacheAge merged addr == expected)
    same <- mergeLRU ca ca (>) intersect
    check "must-cache join must be idempotent on concrete caches" (same == ca)
  -- Repeated joins exercise empty age slots and multiple blocks with one bound.
  let smallStates = concatMap permutations (filter ((<= 2) . length) (subsequences [0..2]))
  forM_ smallStates $ \a -> forM_ smallStates $ \b -> forM_ smallStates $ \c -> do
    let ca = concreteCache 2 a
        cb = concreteCache 2 b
        cc = concreteCache 2 c
    ab <- mergeLRU ca cb (>) intersect
    bc <- mergeLRU cb cc (>) intersect
    left <- mergeLRU ab cc (>) intersect
    right <- mergeLRU ca bc (>) intersect
    check "must-cache join must be associative" (left == right)
    abAgain <- mergeLRU ab ab (>) intersect
    check "must-cache join must be idempotent on abstract caches" (abAgain == ab)
  hole <- mergeLRU (concreteCache 3 [0,1,2]) (concreteCache 3 [3,0,1]) (>) intersect
  check "joining must not compact empty age slots"
    (cacheAge hole 0 == Just 1 && cacheAge hole 1 == Just 2 && null (Seq.index hole 0))
  absent <- mergeLRU (concreteCache 3 []) (concreteCache 3 [0]) (>) intersect
  check "one-path-only blocks cannot be guaranteed hits" (cacheAge absent 0 == Nothing)
  conflict <- mergeLRU (Seq.singleton [(0, OpCode 1)]) (Seq.singleton [(0, OpCode 2)]) (>) intersect
  check "conflicting cached values cannot justify a known hit" (cacheAge conflict 0 == Nothing)
  empty <- mergeLRU Seq.empty Seq.empty (>) intersect
  check "disabled cache remains empty" (Seq.null empty)
  expectRejected "different cache capacities" (evaluate (mergeMustLRU Seq.empty (concreteCache 1 [])))

testEncoding :: IO ()
testEncoding = do
  let binary = [Add, And, Bic, Eor, Orr, Sub, Rsb]
      values = map Con [0,1,16,127,128,255,4095] ++ map Reg [R2,IP]
      arithmetic = [constructor (Reg rd) (Reg rn) value
                   | constructor <- binary, rd <- [R0,R11,SP,PC], rn <- [R1,FP], value <- values]
      shifts = [constructor R3 amount
               | constructor <- [ArithShiftL,ArithShiftR,BinShiftL,BinShiftR], amount <- [0,1,31,63]]
               ++ [ArithRegShiftL R3 R4, ArithRegShiftR R3 R4]
      moves = [constructor (Reg rd) value
              | constructor <- [Mov,Movlt,Movne,Moveq,Movls,Movhi,Movge,Mvn,Cmp]
              , rd <- [R0,FP], value <- values ++ shifts]
      branches = [constructor (Rel offset)
                 | constructor <- [B,Beq,Bgt,Bl,Blt,Bne,Bge,Ble,Bls], offset <- [-32768,-4,0,4,32767]]
      addresses = [Ind SP, Bas FP 0, Bas FP (-4095), Bas FP 4095, Con 4095
                  ,Aut (Bas SP (-4)), Pos (Ind SP) 4, BasShift R0 (Reg R1)]
                  ++ [BasShift R0 (constructor R1 31)
                     | constructor <- [ArithShiftL,ArithShiftR,BinShiftL,BinShiftR]]
      memory = [constructor (Reg R2) address
               | constructor <- [Ldr,Ldrb,Ldrh,Ldrsh,Str,Strb,Strh], address <- addresses]
      multiple = [constructor base (Mrg [R0,FP,IP,LR,PC])
                 | constructor <- [Ldmfd,Stmfd,Stmia], base <- [Reg SP,Aut (Reg SP)]]
      library = [constructor (Con duration)
                | constructor <- [Printf,PThreadCreate,PThreadExit,Exit,PthreadMutexLock,PthreadCondWait
                                  ,PthreadMutexUnlock,PthreadMutexDestroy,PthreadCondSignal
                                  ,PthreadMutexattrInit,PthreadMutexattrSetpshared,PthreadMutexInit
                                  ,PthreadMutexattrDestroy,ShmOpen,ShmUnlink,Ftruncate,Mmap,Munmap,Fork,Waitpid,Generic]
                , duration <- [0,10,511]]
      other = [Mul (Reg R0) (Reg R1) (Reg R2), SMul (Reg R0) (Reg R1) (Reg R2) (Reg R3), Swi (Con 65536)]
  forM_ (arithmetic ++ moves ++ branches ++ memory ++ multiple ++ library ++ other) $ \instruction ->
    check ("instruction did not survive encoding: " ++ show instruction)
      (decode (encode instruction) == Just instruction)
  let unsupported = [Mov (Reg R0) (Con 4096), Mov (Reg R0) (Con 65536)
                    ,Mov (Reg R0) (Con maxBound), B (Rel 40000), B (Rel (-32769))
                    ,Mov (Reg R0) (ArithShiftL R1 (-1)), Mov (Reg R0) (ArithShiftL R1 64)
                    ,Ldr (Reg R0) (Bas R1 4096), Printf (Con 512), Swi (Con 16777216)
                    ,Add (Reg CPSR) (Reg R1) (Con 1), Bx (Reg LR), Adr (Reg R0) (Rel 4)
                    ,Add (Reg R0) (Reg R1) (ArithShiftL R2 1)
                    ,Ldmia (Reg SP) (Mrg [R0]), Stmfd (Reg SP) (Mrg [R1,R0])]
  forM_ unsupported $ \instruction ->
    expectRejected ("encoding " ++ show instruction) (evaluate (encode instruction))
  let malformed :: [Word64]
      malformed = [0x0c000000, 0x2 `shiftL` 28 .|. 0xd `shiftL` 21
                  ,1 `shiftL` 39 .|. 4 `shiftL` 25
                  ,1 `shiftL` 26 .|. 1 `shiftL` 23 .|. 1 `shiftL` 21
                  ,1 `shiftL` 35 .|. 0xd `shiftL` 21]
  forM_ malformed $ \word -> check ("unsupported opcode accepted: " ++ show word) (decode word == Nothing)
  -- Exercise decoder totality across malformed field combinations, forcing all
  -- decoded operands rather than only the outer Maybe constructor.
  let wordsToDecode = take 4096 (iterate (\w -> (1664525*w + 1013904223) .&. 0xffffffffff) 0)
  forM_ wordsToDecode $ \word ->
    evaluate (case decode word of Nothing -> True; Just instruction -> instruction == instruction) >> return ()

runSemanticsTests :: IO ()
runSemanticsTests = do
  testArithmetic
  testBackwardMembership
  testSignedGuards
  testUnsignedGuards
  testUnsupportedPcProjection
  testPredicatedMoves
  testNewWriterProjectionInvalidation
  testCaches
  testEncoding
  putStrLn "Semantic regression tests passed (arithmetic, guards, predicated moves, must-cache joins, encoding)."
