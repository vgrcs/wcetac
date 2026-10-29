module SourceCFGTests (runSourceCFGTests) where

import Control.Exception (SomeException, displayException, try)
import Control.Monad (forM_, unless)
import Control.Monad.State (evalStateT)
import Data.List (isInfixOf, sort)
import qualified Data.Map.Strict as Map
import Data.Word (Word32)

import Analyzer.Analysis (prepareAnalysis, defaultCFGBounded, Relations)
import Analyzer.ARM5StagePipeline ()
import Analyzer.Frontier (explore)
import Analyzer.Interpreter (simulateAlternatives)
import qualified Analyzer.IR as IR
import Analyzer.Label
import Analyzer.Lattice (Initialize(initial))
import Analyzer.MOP (validateCFGRelations)
import Analyzer.PipelineModel (WCET)
import Analyzer.RelationalAbs
import Analyzer.Semantics
import Arm.CPU (CPU)
import Arm.Instruction
import qualified Arm.Operand as Op
import qualified Arm.Program as Program
import Arm.RegisterName

type Relation = Rel (St ())

check :: String -> Bool -> IO ()
check name condition = unless condition (fail ("source CFG regression: " ++ name))

label :: Integer -> Label
label point = NodeL (Identifier point (Proc 1 "main" "main") Nothing)

edge :: Integer -> Integer -> Instruction -> Relation
edge from to instruction = Rel (state (label to),Exec instruction,state (label from))
  where state location = St location Map.empty Map.empty (0,0)

guardEdge :: Integer -> Integer -> Instruction -> Relation
guardEdge from to instruction = case edge from to instruction of
  Rel (out,instr,input) -> Rel (out,instr,input {labelSt = Head (identifier (label from))})

callEdge :: Integer -> Integer -> Relation
callEdge from to = case edge from to (Bl (Op.Rel ((to-from)*4))) of
  Rel (out,instr,input) -> Rel (out {labelSt = CallL (identifier (label to))},instr,input)

returnInstruction :: Instruction
returnInstruction = Ldmfd (Op.Reg SP) (Op.Mrg [FP,SP,PC])

returnEdge :: Integer -> Relation
returnEdge from = case edge from (-1) returnInstruction of
  Rel (out,instr,input) -> Rel (out {labelSt = ExitL (identifier (label (-1)))},instr,input)

move :: Instruction
move = Mov (Op.Reg R0) (Op.Con 1)

program :: [Instruction] -> Program.Program
program image = Program.Program (fromIntegral (4*length image)) 0 [] image []

abstract :: [Instruction] -> [(String,Word32)] -> IO [Relation]
abstract image symbols = do
  TransSys relations <- evalStateT
    (abstractProgram image (toInteger (length image))
      (TransSys [edge (-1) (-1) Nop]))
    (initial {table = symbols})
  either fail pure (validateProgramRelations (program image) relations)
  pure relations

expectFailure :: String -> Either String a -> IO ()
expectFailure name result = check name (case result of Left _ -> True; Right _ -> False)

testOccurrences :: IO ()
testOccurrences = do
  let constructors = [Beq,Bne,Bgt,Blt,Bge,Ble,Bls,Bhi,Blo,Bhs,Bcc]
  forM_ constructors $ \branch -> do
    let image = [move,branch (Op.Rel 8),move,returnInstruction]
    relations <- abstract image [("main",0)]
    check ("missing complementary source edge for " ++ show (branch (Op.Rel 8)))
      (sort [(ppoint (sink r),heads (source r)) | r <- relations, ppoint (source r) == 1]
       == [(2,False),(3,True)])
    expectFailure "missing branch edge was admitted"
      (validateProgramRelations (program image)
        [r | r <- relations, not (ppoint (source r) == 1 && heads (source r))])
  let consecutive = [B (Op.Rel 8),B (Op.Rel 8),move,returnInstruction]
  relations <- abstract consecutive [("main",0)]
  check "previous branch target renumbered the next branch"
    ([(ppoint (source r),ppoint (sink r)) | r <- relations] == [(0,2),(1,3),(2,3),(3,-1)])
  let returns = [Beq (Op.Rel 8),returnInstruction,returnInstruction]
  early <- abstract returns [("main",0)]
  check "separate source returns were deduplicated"
    (sort [ppoint (source r) | r <- early, exit (sink r)] == [1,2])
  expectFailure "instruction identity was ignored"
    (validateProgramRelations (program consecutive)
      [if ppoint (source r) == 2 then edge 2 3 (Mov (Op.Reg R1) (Op.Con 1)) else r |
       r <- relations])
  expectFailure "unaligned branch target was admitted"
    (validateProgramRelations (program [B (Op.Rel 1),returnInstruction])
      [edge 0 0 (B (Op.Rel 1)),returnEdge 1])
  expectFailure "branch outside instruction image was admitted"
    (validateProgramRelations (program [B (Op.Rel 8),returnInstruction])
      [edge 0 2 (B (Op.Rel 8)),returnEdge 1])
  selfCall <- abstract [Bl (Op.Rel 0),returnInstruction] [("main",0)]
  check "zero-offset call was converted into fall-through"
    (any (\r -> ppoint (source r) == 0 && ppoint (sink r) == 0 && bl (sink r)) selfCall)
  aliasCall <- abstract [Bl (Op.Rel 8),returnInstruction,move,returnInstruction]
    [(".Lalias",8),("helper",8),("main",0)]
  check "symbol ordering or a local alias changed the called procedure"
    (any (\r -> ppoint (source r) == 0 && bl (sink r) &&
                section (parent (sink r)) == "helper") aliasCall)

testStructuredCoverage :: IO ()
testStructuredCoverage = do
  let branch = Beq (Op.Rel 8)
      taken = guardEdge 0 2 branch
      skipped = edge 0 1 branch
      right = edge 1 2 move
      done = returnEdge 2
      relations = [taken,skipped,right,done]
      graph = IR.Seq (IR.Choice taken IR.EmptyGraph
        (IR.Seq (IR.Leaf skipped) (IR.Leaf right))) (IR.Leaf done)
  check "complete branch graph was not admitted"
    (validateCFGRelations relations (label 0) graph == Right ())
  expectFailure "omitted branch alternative was admitted"
    (validateCFGRelations relations (label 0) (IR.Seq (IR.Leaf taken) (IR.Leaf done)))
  expectFailure "disconnected source continuation was admitted"
    (validateCFGRelations relations (label 0)
      (IR.Seq (IR.Choice taken IR.EmptyGraph (IR.Leaf skipped)) (IR.Leaf done)))

  let firstCall = callEdge 0 4
      secondCall = callEdge 1 4
      mainReturn = returnEdge 2
      bodyReturn = returnEdge 4
      calls = [firstCall,secondCall,mainReturn,bodyReturn]
      sequenceOf = foldr (IR.Seq . IR.Leaf) IR.EmptyGraph
      callsGraph = sequenceOf [firstCall,bodyReturn,secondCall,bodyReturn,mainReturn]
  check "repeated calls lost their distinct continuations"
    (validateCFGRelations calls (label 0) callsGraph == Right ())
  expectFailure "unreturned caller continuation was admitted"
    (validateCFGRelations calls (label 0) (sequenceOf [firstCall,bodyReturn,mainReturn]))

  let body = edge 0 1 move
      loopInstruction = Bne (Op.Rel (-4))
      again = guardEdge 1 0 loopInstruction
      finish = edge 1 2 loopInstruction
      loop = IR.Seq (IR.Leaf body)
        (IR.Seq (IR.Rec (IR.Leaf again) (IR.Leaf body))
          (IR.Seq (IR.Leaf finish) (IR.Leaf done)))
  check "finite local coverage check did not admit a source loop"
    (validateCFGRelations [body,again,finish,done] (label 0) loop == Right ())

  let secondMove = Mov (Op.Reg R1) (Op.Con 2)
      first = edge 0 1 move
      second = edge 1 2 secondMove
      group instructions endpoint = case edge 0 endpoint move of
        Rel (out,_,input) -> Rel (out,instructions,input)
      grouped = group (Cons move (Exec secondMove)) 2
      originals = [first,second,done]
      appendReturn block = IR.Seq (IR.Leaf block) (IR.Leaf done)
  check "grouped ordinary instruction occurrences were not admitted"
    (validateCFGRelations originals (label 0) (appendReturn grouped) == Right ())
  expectFailure "grouped instruction substitution was admitted"
    (validateCFGRelations originals (label 0)
      (appendReturn (group (Cons move (Exec move)) 2)))
  expectFailure "grouped endpoint substitution was admitted"
    (validateCFGRelations originals (label 0)
      (appendReturn (group (Cons move (Exec secondMove)) 3)))
  let jumpNext = B (Op.Rel 4)
      jumpOriginals = [edge 0 1 jumpNext,second,done]
  expectFailure "grouping crossed a control boundary with the same numerical target"
    (validateCFGRelations jumpOriginals (label 0)
      (appendReturn (group (Cons jumpNext (Exec secondMove)) 2)))
  reduced <- evalStateT (IR.transform graph) (IR.TransformState Map.empty False)
  check "reference graph reduction changed source coverage"
    (validateCFGRelations relations (label 0) reduced == Right ())

testSourceEntryAndEnd :: IO ()
testSourceEntryAndEnd = do
  let source = unlines ["\t.text","helper:","\tmov r0, #1",
        "\tldmfd sp, {fp, sp, pc}","main:","\tmov r0, #2",
        "\tldmfd sp, {fp, sp, pc}"]
  (cpu,relations) <- prepareAnalysis source :: IO (CPU WCET,Relations WCET)
  (entry,_,_,_,_,_,_) <- defaultCFGBounded 100 Nothing cpu relations
  check "CFG entry guessed a prologue instead of using the loaded main address"
    (ppoint entry == 2)
  let fallsThrough = unlines ["\t.text","main:","\tmov r0, #1"]
  result <- try (do
    (initialCPU,original) <- prepareAnalysis fallsThrough :: IO (CPU WCET,Relations WCET)
    defaultCFGBounded 100 Nothing initialCPU original >> pure ()) :: IO (Either SomeException ())
  check "end-of-image fall-through became termination"
    (case result of Left err -> "SOURCE CFG UNKNOWN" `isInfixOf` displayException err
                    Right _ -> False)

testComputedPCBoundaries :: IO ()
testComputedPCBoundaries = do
  let writers =
        [ Mov (Op.Reg PC) (Op.Reg LR)
        , Mov (Op.Reg R15) (Op.Reg R0)
        , Add (Op.Reg PC) (Op.Reg R0) (Op.Con 4)
        , Movne (Op.Reg PC) (Op.Reg LR)
        , SMul (Op.Reg PC) (Op.Reg R1) (Op.Reg R2) (Op.Reg R3)
        , SMul (Op.Reg R1) (Op.Reg PC) (Op.Reg R2) (Op.Reg R3)
        , Ldr (Op.Reg PC) (Op.Ind R0)
        , Stmia (Op.Aut (Op.Reg PC)) (Op.Mrg [R0])
        , Stmfd (Op.Aut (Op.Reg R15)) (Op.Mrg [R0])
        , Ldmfd (Op.Aut (Op.Reg PC)) (Op.Mrg [R0])
        ]
      sequenceOf = foldr (IR.Seq . IR.Leaf) IR.EmptyGraph
      reducer graph = evalStateT (IR.transform graph) (IR.TransformState Map.empty False)
  forM_ writers $ \writer -> do
    check ("write-effect classification missed " ++ show writer)
      (mayWriteProgramCounter writer &&
       either (const False) (elem R15) (instructionWrites writer))
    let original = [edge 0 1 move,edge 1 2 writer,edge 2 3 move,returnEdge 3]
    reduced <- reducer (sequenceOf original)
    check ("reduction hid a computed-PC check for " ++ show writer)
      (all (\r -> writer `notElem` toListExpr (expr r) || length (toListExpr (expr r)) == 1)
           (IR.toList reduced))
    check ("standalone computed-PC obligation was excluded for " ++ show writer)
      (validateCFGRelations original (label 0) reduced == Right ())
    let grouped = case edge 0 3 move of
          Rel (out,_,input) -> Rel (out,Cons move (Cons writer (Exec move)),input)
    expectFailure ("group admission hid a computed-PC check for " ++ show writer)
      (validateCFGRelations original (label 0)
        (IR.Seq (IR.Leaf grouped) (IR.Leaf (returnEdge 3))))
    let groupedCPU = Rel (initial {labelSt = label 3},expr grouped,
                           initial {labelSt = label 0}) :: Rel (St (CPU WCET))
    direct <- try (simulateAlternatives groupedCPU [] >> pure ()) :: IO (Either SomeException ())
    check ("direct grouped transfer hid a computed-PC check for " ++ show writer)
      (case direct of Left err -> "a control transfer requires its own instruction boundary"
                                    `isInfixOf` displayException err
                      Right _ -> False)

  forM_ [Mov (Op.Reg R0) (Op.Reg PC), Ldr (Op.Reg R0) (Op.Ind PC),
         Stmia (Op.Reg R0) (Op.Mrg [PC])] $ \reader -> do
    check ("PC read was confused with a write for " ++ show reader)
      (not (mayWriteProgramCounter reader))
    reduced <- reducer (sequenceOf [edge 0 1 reader,edge 1 2 move])
    check ("ordinary PC read unnecessarily prevented composition for " ++ show reader)
      (length (IR.toList reduced) == 1)

  -- The reduction boundary does not exclude numeric PC destinations. Their
  -- existing local premise is checked against the computed value at runtime.
  let source instruction = unlines
        ["\t.text","main:","\tmov ip, sp","\tstmfd sp!, {fp, ip, lr, pc}",
         "\tsub fp, ip, #4","\tsub sp, sp, #4","\t" ++ instruction,
         "\tmov r0, #7","\tsub sp, fp, #12","\tldmfd sp, {fp, sp, pc}"]
      execute instruction = do
        (cpu,relations) <- prepareAnalysis (source instruction) :: IO (CPU WCET,Relations WCET)
        (entry,_,_,graph,start,_,_) <- defaultCFGBounded 100 Nothing cpu relations
        reduced <- reducer graph
        either fail pure (validateCFGRelations relations entry reduced)
        explore 200 reduced start >> pure ()
  execute "mov pc, pc"
  execute "add r15, pc, #0"
  divergent <- try (execute "mov pc, #0") :: IO (Either SomeException ())
  check "a divergent numeric PC writer silently followed the fall-through CFG"
    (case divergent of Left err -> "CONTROL FLOW UNKNOWN: computed program counter" `isInfixOf`
                                     displayException err
                       Right _ -> False)

runSourceCFGTests :: IO ()
runSourceCFGTests = do
  testOccurrences
  testStructuredCoverage
  testSourceEntryAndEnd
  testComputedPCBoundaries
  putStrLn "source occurrence and CFG correspondence tests passed"
