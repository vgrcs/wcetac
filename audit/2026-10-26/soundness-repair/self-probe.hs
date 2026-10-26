{-# LANGUAGE TemplateHaskell #-}
module Main where

import Control.Exception (SomeException, bracket, displayException, evaluate, try)
import Control.Monad (forM_, unless, foldM)
import Analyzer.Interpreter (transfFrontier)
import Analyzer.ProgramFlow (Forkable(compl))
import Arm.Pipeline
import qualified Data.Vec as Vec
import Arm.Register (getReg)
import Analyzer.ScreenPrinter (extractInstr, extractCpsr, extractStub)
import Control.Monad.State (runStateT)
import Data.List (isInfixOf)
import qualified Data.Map as Map
import qualified Data.Set as Set
import qualified Language.Haskell.TH.Syntax as TH
import System.Directory (createDirectory, getTemporaryDirectory, removeFile,
                         removePathForcibly, withCurrentDirectory)
import System.IO (hClose, openBinaryTempFile)
import System.Timeout (timeout)

import Analyzer.Analysis (Relations, ReductionMode(..), analysisWithLimit, defaultCFG)
import Analyzer.ARM5StagePipeline ()
import Analyzer.Certificate
import Analyzer.Frontier (explore)
import qualified Analyzer.IR as IR
import Analyzer.Label
import Analyzer.Lattice (Initialize(..), Lattice(..))
import Analyzer.PipelineModel (WCET)
import Analyzer.RelationalAbs (abstractProgram, table)
import Analyzer.Semantics
import Analyzer.ValueAbstraction (Value(..))
import Arm.Assembler (asmString)
import Arm.CPU
import Arm.Instruction
import Arm.Loader (loadProgram)
import Arm.Program (SectionType(Code), instructions)
import Arm.Register (setReg)
import Arm.RegisterName (RegisterName(R2, R15, CPSR))

-- These are the actual checked-in audit fixtures, embedded so the installed
-- regression executable can run from an unrelated working directory.
sources :: [(String, String)]
sources = $(do
  let names = ["direct5", "indirect5", "memory5", "branching5", "nested3x2", "constantloop", "mainwhile"]
      path "mainwhile" = "/home/victorr/Workspace/WcetAI/wcetac/data/mainwhile.s"
      path name = "/home/victorr/Workspace/WcetAI/wcetac/benchmarks/proof-audit/loop-bound/" ++ name ++ ".s"
  mapM_ (TH.qAddDependentFile . path) names
  contents <- TH.runIO (mapM (readFile . path) names)
  TH.lift (zip names contents))

sourceText :: String -> String
sourceText "zero0" = unlines (map zeroCounter (lines (sourceText "direct5")))
  where zeroCounter line | words line == ["mov", "r0,", "#5"] = "\tmov r0, #0"
                         | otherwise = line
sourceText name = maybe (error ("missing embedded fixture " ++ name)) id (lookup name sources)

type Counts = Map.Map (Integer, Integer) Integer

-- Hand-derived complete traces. The standalone loop fixtures are also
-- cross-checked by concrete_counts.py; mainwhile includes a single call and
-- return, counted directly from its three-iteration source loop. No analyzer
-- output supplies these numbers.
expectedCounts :: [(String, Counts)]
expectedCounts = map (\(name, counts) -> (name, Map.fromList counts))
  [ ("zero0", straight 0 4 1 ++ [((5,7),1), ((7,8),1), ((8,9),1)] ++
      straight 9 10 1 ++ [((11,-1),1)])
  , ("direct5", straight 0 4 1 ++
      [((5,7),1), ((6,7),5), ((7,8),6), ((8,6),5), ((8,9),1)] ++
      straight 9 10 1 ++ [((11,-1),1)])
  , ("indirect5", straight 0 5 1 ++ [((6,10),1)] ++
      straight 7 9 5 ++ [((10,11),6), ((11,7),5), ((11,12),1)] ++
      straight 12 13 1 ++ [((14,-1),1)])
  , ("memory5", straight 0 7 1 ++ [((8,15),1)] ++
      straight 9 14 5 ++ [((15,16),6), ((16,9),5), ((16,17),1)] ++
      straight 17 18 1 ++ [((19,-1),1)])
  , ("mainwhile", straight 0 4 1 ++ [((5,11),1)] ++ straight 6 9 1 ++
      [((10,-1),1)] ++ straight 11 15 1 ++ [((16,20),1)] ++ straight 17 19 3 ++
      straight 20 21 4 ++ [((22,17),3), ((22,23),1)] ++ straight 23 24 1 ++ [((25,6),1)])
  , ("branching5", straight 0 6 1 ++
      [((7,16),1), ((8,9),5), ((9,12),3), ((9,10),2), ((10,11),2),
       ((11,13),2), ((12,13),3)] ++ straight 13 15 5 ++
      [((16,17),6), ((17,8),5), ((17,18),1)] ++ straight 18 19 1 ++ [((20,-1),1)])
  , ("nested3x2", straight 0 5 1 ++
      [((6,13),1), ((7,8),3), ((8,10),3), ((9,10),6), ((10,11),9),
       ((11,9),6), ((11,12),3), ((12,13),3), ((13,14),4),
       ((14,7),3), ((14,15),1)] ++ straight 15 16 1 ++ [((17,-1),1)])
  ]
  where straight lo hi n = [((i,i+1),n) | i <- [lo..hi]]

check :: String -> Bool -> IO ()
check description condition = unless condition (fail description)

bounded :: String -> IO a -> IO a
bounded description action = do
  result <- timeout 60000000 action
  maybe (fail (description ++ ": test timed out; this is not an Unknown result")) return result

expectUnknown :: String -> String -> IO a -> IO ()
expectUnknown description detail action = do
  result <- bounded description (try (action >> return ()) :: IO (Either SomeException ()))
  case result of
    Left problem -> do
      let message = displayException problem
      check (description ++ ": failed for an unrelated reason: " ++ message)
        ("LOOP BOUND UNKNOWN" `isInfixOf` message && detail `isInfixOf` message)
    Right _ -> fail (description ++ ": exposed a finite bound for unfinished/invalid evidence")

amount :: Loop -> Integer
amount BottomL = 0
amount (TopL n) = toInteger n

dominates :: String -> Counts -> EdgeCount -> IO ()
dominates description concrete reported = do
  check (description ++ ": negative reported capacity") (all ((>= 0) . amount) (Map.elems reported))
  forM_ (Map.toList concrete) $ \(edge, count) ->
    check (description ++ ": undercounted " ++ show edge ++ ", concrete=" ++ show count ++
           ", reported=" ++ show (Map.lookup edge reported))
      (maybe False ((>= count) . amount) (Map.lookup edge reported))

type AnalysisResult = (Relations WCET, Relations WCET, Relations WCET,
                       Invs (CPU WCET), EdgeCount, EdgeCount)

-- For these fixtures a Cons block consists of consecutive instructions and
-- may end in the return instruction. Expand that block independently into
-- original edges, check equal execution multiplicities, and require coverage
-- of EVERY concrete edge. Missing reduced blocks cannot silently pass.
checkReduced :: String -> Counts -> Relations WCET -> EdgeCount -> IO ()
checkReduced description concrete relations reported = do
  let expansion r =
        let start = ppoint (source r)
            end = ppoint (sink r)
            count = toInteger (length (toListExpr (expr r)))
            lastSource = start + count - 1
            beforeReturn = [(i,i+1) | i <- [start .. lastSource - 1]]
            finalEdges = if exit (sink r)
              then [edge | edge@(from,_) <- Map.keys concrete, from == lastSource]
              else [(lastSource,end)]
        in (beforeReturn, finalEdges)
      represented = Set.fromList (concatMap (\r -> let (a,b) = expansion r in a ++ b) relations)
  check (description ++ ": reduction omitted an executed instruction edge")
    (Map.keysSet concrete `Set.isSubsetOf` represented)
  forM_ relations $ \r -> do
    let (beforeReturn, finalEdges) = expansion r
        originals = beforeReturn ++ finalEdges
        occurrences = map (\edge -> Map.findWithDefault 0 edge concrete) beforeReturn
        expected = sum [Map.findWithDefault 0 edge concrete | edge <- finalEdges]
        reducedEdge = (ppoint (source r), ppoint (sink r))
    check (description ++ ": block is not a valid straight-line contraction: " ++ show originals)
      (all (== expected) occurrences)
    if exit (sink r) then do
      let actual = sum [amount n | ((from,_),n) <- Map.toList reported, from == fst reducedEdge]
      check (description ++ ": reduced return contexts undercounted " ++ show reducedEdge)
        (actual >= expected)
    else dominates description (Map.singleton reducedEdge expected) reported

testCompletedCounts :: IO ()
testCompletedCounts = forM_ [NotReduced, Reduced] $ \mode ->
  forM_ expectedCounts $ \(name, concrete) -> bounded (name ++ " " ++ show mode) $ do
    (original, _, final, _, firstCounts, finalCounts) <-
      analysisWithLimit 2000 (sourceText name) Nothing mode :: IO AnalysisResult
    let description = name ++ " " ++ show mode
    check (description ++ ": empty original relation list") (not (null original))
    dominates (description ++ " original") concrete firstCounts
    let preciseEdges = case name of
          "memory5" -> [(9,10),(15,16),(16,17),(19,-1)]
          "mainwhile" -> [(17,18),(20,21),(22,23),(25,6)]
          _ -> []
    forM_ preciseEdges $ \edge ->
      check (description ++ ": memory repair lost the exact finite trace count at " ++ show edge)
        (fmap amount (Map.lookup edge firstCounts) == Map.lookup edge concrete)
    checkReduced (description ++ " final") concrete final finalCounts
    -- Force the same static mapping that supplies the LP capacities.
    _ <- evaluate (sum (map amount (Map.elems (pairsToEdges finalCounts final))))
    return ()

testUnfinished :: IO ()
testUnfinished = forM_ [NotReduced, Reduced] $ \mode -> do
  expectUnknown ("constant loop " ++ show mode) "budget exhausted"
    (analysisWithLimit 30 (sourceText "constantloop") Nothing mode :: IO AnalysisResult)
  expectUnknown ("insufficient budget " ++ show mode) "budget exhausted"
    (analysisWithLimit 1 (sourceText "direct5") Nothing mode :: IO AnalysisResult)

nodeLabel :: Integer -> Label
nodeLabel point = NodeL (Identifier point (Proc 1 "main" "main") Nothing)

exitLabel :: Integer -> Label
exitLabel point = ExitL (Identifier point (Proc 1 "main" "main") Nothing)

bare :: Label -> St ()
bare label = St label Map.empty Map.empty (0,0)

testReturnAggregation :: IO ()
testReturnAggregation = do
  let ordinary = Rel (bare (nodeLabel 1), Exec Nop, bare (nodeLabel 0))
      returning = Rel (bare (exitLabel (-1)), Exec Nop, bare (nodeLabel 20))
      relations = [ordinary, returning]
      evidence = Map.fromList [((0,1), TopL 7), ((20,100), TopL 2), ((20,200), TopL 3)]
      force counts rels = evaluate (sum (map amount (Map.elems (pairsToEdges counts rels))))
  check "dynamic return contexts must add into their one static relation"
    (pairsToEdges evidence relations == Map.fromList [(0,TopL 7), (1,TopL 5)])
  check "legacy BottomL denotes zero occurrences"
    (pairsToEdges (Map.singleton (0,1) BottomL) relations == Map.singleton 0 (TopL 0))
  expectUnknown "return aggregation overflow" "overflow" $
    force (Map.fromList [((20,100),TopL maxBound), ((20,200),TopL 1)]) relations
  expectUnknown "negative count" "negative" $
    force (Map.singleton (0,1) (TopL (-1))) relations
  expectUnknown "unmapped count" "no static relation" $
    force (Map.singleton (99,100) (TopL 1)) relations
  expectUnknown "ambiguous static return" "ambiguous" $
    force (Map.singleton (20,100) (TopL 1)) [returning, returning]

-- Frontend setup only: the assertion below exercises production explore,
-- without reusing its traversal or counting algorithm as an oracle.
frontierInput :: String -> (CPU WCET -> CPU WCET) -> IO (IR.CFG (St (CPU WCET)), St (CPU WCET))
frontierInput text alter = do
  (graph, state, _) <- frontierSetup text alter
  return (graph, state)

frontierSetup :: String -> (CPU WCET -> CPU WCET)
              -> IO (IR.CFG (St (CPU WCET)), St (CPU WCET), Relations WCET)
frontierSetup text alter = do
  parsed <- asmString text
  (labels, program) <- either return (fail . show) parsed
  loaded <- loadProgram program bottom
  let real (Ann1 _) = False
      real (Ann2 _ _) = False
      real (Ann3 _ _ _) = False
      real _ = True
      instrs = filter real (instructions program)
      dummy = Rel (initial, Exec Nop, initial) :: Rel (St (CPU WCET))
      codeLabels = [(name, position) | (name, (position, Code)) <- labels]
  (TransSys relations, _) <- runStateT
    (abstractProgram instrs (toInteger (length instrs)) (TransSys [dummy]))
    initial {table = codeLabels}
  (_, _, _, graph, state, _, _) <- defaultCFG Nothing (alter loaded) relations
  return (graph, state, relations)

alternativesSource :: String
alternativesSource = unlines
  ["\t.text", "\t.align 2", "\t.global main", "\t.type main, %function", "main:"
  ,"\tmov ip, sp", "\tstmfd sp!, {fp, ip, lr, pc}", "\tsub fp, ip, #4", "\tsub sp, sp, #8"
  ,"\tcmp r2, #0", "\tbgt .Lpositive", "\tmov r0, #3", "\tb .Ljoin"
  ,".Lpositive:", "\tmov r0, #5", ".Ljoin:", "\tmov r3, #0", "\tb .Lcheck"
  ,".Lbody:", "\tsub r0, r0, #1", ".Lcheck:", "\tcmp r0, #0", "\tbgt .Lbody"
  ,"\tmov r0, #0", "\tsub sp, fp, #12", "\tldmfd sp, {fp, sp, pc}", "\t.size main, .-main"]

testAlternatives :: IO ()
testAlternatives = bounded "two feasible alternatives" $ do
  let setInput cpu = cpu {multi = Map.adjust
        (\core -> core {registers = setReg (registers core) R2 (RegVal (0,1))})
        (snd (active cpu)) (multi cpu)}
      -- Componentwise maxima of the two concrete traces, r2=0 and r2=1.
      concrete = Map.fromList
        ([((i,i+1),1) | i <- [0..4]] ++
         [((5,6),1), ((5,8),1), ((6,7),1), ((7,9),1), ((8,9),1),
          ((9,10),1), ((10,12),1), ((11,12),5), ((12,13),6),
          ((13,11),5), ((13,14),1), ((14,15),1), ((15,16),1), ((16,-1),1)])
  (graph, state) <- frontierInput alternativesSource setInput
  result <- explore 2000 graph state
  dominates "two feasible alternatives" concrete (edges result)
  -- This also distinguishes alternatives (max) from sequential execution
  -- (sum): the shared loop body executes at most five times, not eight.
  check "alternative loop counts must use the componentwise maximum"
    (Map.map amount (edges result) == concrete)

testFrontierGuards :: IO ()
testFrontierGuards = bounded "frontier acceptance guards" $ do
  -- The synthetic Rec below starts before a real Cmp, so install a valid
  -- control value explicitly (the loader initially leaves CPSR undefined).
  let definedControl cpu = cpu {multi = Map.adjust
        (\core -> core {registers = setReg (registers core) CPSR (CtrVal bottom)})
        (snd (active cpu)) (multi cpu)}
  (_, state) <- frontierInput (sourceText "direct5") definedControl
  let at = labelSt state
      moved = state {labelSt = nodeLabel (ipoint at + 1)}
      mismatch = Rel (state, Exec Nop, moved)
      self = Rel (state, Exec Nop, state)
      repeated = Rel (state {labelSt = nodeLabel (ipoint at + 2)}, Cons Nop (Exec Nop), state)
  expectUnknown "source mismatch" "source mismatch" (explore 30 (IR.Leaf mismatch) state)
  expectUnknown "unsupported structured iteration" "unsupported" $
    explore 30 (IR.Iter (IR.Leaf self) IR.EmptyGraph) state
  expectUnknown "repeated instruction in a reduced block" "repeated instruction" $
    explore 30 (IR.Leaf repeated) state
  -- r2=0 terminates, while r2=1 keeps taking the very same branch edge.
  -- Use a real prologue/comparison/epilogue so both contexts and flags are
  -- valid; completion of the first alternative cannot discharge the second.
  let selfSource = unlines
        ["\t.text", "\t.align 2", "\t.global main", "\t.type main, %function", "main:"
        ,"\tmov ip, sp", "\tstmfd sp!, {fp, ip, lr, pc}", "\tsub fp, ip, #4", "\tsub sp, sp, #8"
        ,"\tcmp r2, #0", ".Lself:", "\tbgt .Lself", "\tmov r0, #0"
        ,"\tsub sp, fp, #12", "\tldmfd sp, {fp, sp, pc}", "\t.size main, .-main"]
      uncertainInput cpu = cpu {multi = Map.adjust
        (\core -> core {registers = setReg (registers core) R2 (RegVal (0,1))})
        (snd (active cpu)) (multi cpu)}
  (_, selfState, selfRelations) <- frontierSetup selfSource uncertainInput
  let relation edge = case [r | r <- selfRelations, (ipoint (source r), ipoint (sink r)) == edge] of
        [r] -> r
        _ -> error ("self-edge fixture has missing/ambiguous edge " ++ show edge)
      sequenceOf = foldr (IR.Seq . IR.Leaf . relation) IR.EmptyGraph
      -- Assemble the structured graph explicitly from parsed ARM relations:
      -- the legacy MOP builder does not reconstruct a self-targeting branch.
      selfGraph = IR.Seq (sequenceOf [(i,i+1) | i <- [0..4]])
        (IR.Seq (IR.Rec (IR.Leaf (relation (5,5))) IR.EmptyGraph)
                (sequenceOf [(5,6), (6,7), (7,8), (8,-1)]))
  -- The legacy pipeline can confuse overlapping occurrences of this same
  -- branch. The actual-PC gate must reject its stale taken continuation
  -- instead of treating it as the complementary exit.
  selfResult <- try (explore 30 selfGraph selfState >> pure ())
    :: IO (Either SomeException ())
  check "unsupported self-edge must not publish an inconsistent continuation"
    (case selfResult of
       Left problem -> "CONTROL FLOW UNKNOWN" `isInfixOf` displayException problem
       Right () -> False)

  -- Preserve the separate coverage obligation: a terminating alternative
  -- cannot discharge another live infinite path. Distinct body/comparison/
  -- branch instructions avoid the unsupported same-occurrence case above.
  let liveSource = unlines
        ["\t.text", "\t.align 2", "\t.global main", "\t.type main, %function", "main:"
        ,"\tmov ip, sp", "\tstmfd sp!, {fp, ip, lr, pc}", "\tsub fp, ip, #4", "\tsub sp, sp, #8"
        ,"\tb .Lcheck", ".Lbody:", "\tmov r3, #1", ".Lcheck:"
        ,"\tcmp r2, #0", "\tbgt .Lbody", "\tmov r0, #0"
        ,"\tsub sp, fp, #12", "\tldmfd sp, {fp, sp, pc}", "\t.size main, .-main"]
  (liveGraph, liveState) <- frontierInput liveSource uncertainInput
  expectUnknown "live loop after terminal alternatives" "budget exhausted" $
    explore 30 liveGraph liveState

temporaryWorkspace :: IO FilePath
temporaryWorkspace = do
  temporary <- getTemporaryDirectory
  (path, handle) <- openBinaryTempFile temporary "wcetac-loop-tests"
  hClose handle
  removeFile path
  createDirectory path
  return path

runLoopBoundTests :: IO ()
runLoopBoundTests = bracket temporaryWorkspace removePathForcibly $ \directory ->
  withCurrentDirectory directory $ do
    testReturnAggregation
    testCompletedCounts
    testUnfinished
    testAlternatives
    testFrontierGuards
    putStrLn "Loop-bound regressions passed."

main = do
 let text = unlines
       ["\t.text", "\t.align 2", "\t.global main", "\t.type main, %function", "main:"
       ,"\tmov ip, sp", "\tstmfd sp!, {fp, ip, lr, pc}", "\tsub fp, ip, #4", "\tsub sp, sp, #8"
       ,"\tcmp r2, #0", ".Lself:", "\tbgt .Lself", "\tmov r0, #0"
       ,"\tsub sp, fp, #12", "\tldmfd sp, {fp, sp, pc}", "\t.size main, .-main"]
     uncertain cpu = cpu {multi = Map.adjust (\core -> core {registers = setReg (registers core) R2 (RegVal (0,1))}) (snd (active cpu)) (multi cpu)}
 (_, initialState, relations) <- frontierSetup text uncertain
 let relation edge = head [r | r <- relations, (ipoint (source r),ipoint(sink r)) == edge]
     advance s edge = do
       (actual,nodes) <- transfFrontier (relation edge) s
       let destination = ipoint(sink actual)
       pure s {labelSt = sink actual, invs = Map.singleton destination (nodes Map.! destination)}
     display s = do
       let cpu = value (invs s Map.! ipoint(labelSt s))
           core = multi cpu Map.! snd(active cpu)
       print ("file",getReg(registers core) R15,getReg(registers core) CPSR)
       mapM_ (\p -> let Coord slots=coords p in mapM_ (\a -> print (stage a,extractInstr(task a),extractCpsr(task a),extractStub(task a))) (Vec.toList slots)) (pipeline core)
 before <- foldM advance initialState [(i,i+1) | i <- [0..4]]
 putStrLn "Before taken self edge"
 display before
 taken <- advance before (5,5)
 putStrLn "After taken self edge"
 display taken
 alternative <- compl taken
 putStrLn "After complement global routing"
 display alternative
 attempted <- try (advance alternative (5,6)) :: IO (Either SomeException (St (CPU WCET)))
 case attempted of Left e -> print e; Right s -> display s
