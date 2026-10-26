module LibraryCallTests (runLibraryCallTests) where

import Control.Exception (SomeException, bracket, displayException, try)
import Control.Monad (forM_, unless)
import Data.IORef (readIORef, writeIORef)
import Data.List (isInfixOf)
import qualified Data.Map as Map
import System.Directory (createDirectory, getTemporaryDirectory, removeFile,
                         removePathForcibly, withCurrentDirectory)
import System.IO (hClose, openTempFile)
import System.Timeout (timeout)

import Analyzer.Analysis (ReductionMode (..), Relations, analysisWithTimingLimit)
import Analyzer.ARM5StagePipeline ()
import Analyzer.Certificate
import Analyzer.PipelineModel (WCET, lrServerOff)
import Arm.Assembler (asmString)
import Arm.CPU
import Arm.Instruction
import Arm.Operand (Operand (Con, Reg, Rel))
import Arm.Program (Program, instructions)
import Arm.Register (fromValue, getReg)
import Arm.RegisterName

type Result = (Relations WCET, Relations WCET, Relations WCET, Invs (CPU WCET),
               EdgeCount, EdgeCount, TimingEvidence)

check :: String -> Bool -> IO ()
check label condition = unless condition (fail ("library call regression: " ++ label))

function :: String -> [String] -> [String]
function name body =
  ["\t.global " ++ name, "\t.type " ++ name ++ ", %function", name ++ ":"] ++
  body ++ ["\t.size " ++ name ++ ", .-" ++ name]

assembly :: [String] -> String
assembly body = unlines (["\t.text", "\t.align 2"] ++ function "main" (map ('\t':) body))

assemble :: String -> IO Program
assemble input = do
  parsed <- asmString input
  either (pure . snd) (fail . ("assembly fixture: " ++)) parsed

expectUnknown :: String -> String -> IO a -> IO ()
expectUnknown label target action = do
  result <- try (action >> pure ()) :: IO (Either SomeException ())
  check label $ case result of
    Left problem -> "CONTROL FLOW UNKNOWN" `isInfixOf` displayException problem &&
                    target `isInfixOf` displayException problem
    Right () -> False

testAssemblyBoundary :: IO ()
testAssemblyBoundary = do
  -- The former substitution happened in the common one-operand parser, so
  -- it could even turn a conditional branch into an unconditional summary.
  forM_ [("b",B),("beq",Beq),("bl",Bl)] $ \(mnemonic,constructor) -> do
    let input = unlines $ ["\t.text", "\t.align 2"] ++
          function "main" ["\t" ++ mnemonic ++ " printf"] ++
          function "printf" ["\tmov r0, #4"]
    program <- assemble input
    check (mnemonic ++ " to a supplied printf body must retain its branch constructor")
      (instructions program == [constructor (Rel 4),Mov (Reg R0) (Con 4)])
  -- Both ordinary unresolved calls and names formerly given built-in costs
  -- must stop before analysis can manufacture a finite bound.
  forM_ [("bl","missing_body"),("bl","__divsi3"),("bl","printf"),
         ("b","printf"),("beq","printf")] $ \(mnemonic,target) ->
    expectUnknown ("unavailable target accepted: " ++ mnemonic ++ " " ++ target) target
      (assemble (assembly [mnemonic ++ " " ++ target]))
  let dataTarget = assembly ["bl printf"] ++ "\t.data\nprintf:\n\t.word 4\n"
  expectUnknown "a data symbol was treated as a supplied function body" "printf"
    (assemble dataTarget)
  let exchangeReturn = unlines $ ["\t.text", "\t.align 2"] ++
        function "main" ["\tbl printf"] ++
        function "printf" ["\tmov r0, #4", "\tbx lr"]
  expectUnknown "an unsupported branch-exchange return was silently removed" "branch exchange"
    (assemble exchangeReturn)

-- The supplied helper divides positive integers by repeated subtraction.
-- For this execution its actual body changes r0 from 8 to 4. The old Generic
-- summary preserved 8, causing the caller to take .Lwrong instead.
divisionSource :: String -> String
divisionSource helper = unlines $ ["\t.text", "\t.align 2"] ++
  function "main"
    [ "\tmov ip, sp", "\tstmfd sp!, {fp, ip, lr, pc}"
    , "\tsub fp, ip, #4", "\tsub sp, sp, #4"
    , "\tmov r0, #8", "\tmov r1, #2", "\tbl " ++ helper
    , "\tcmp r0, #4", "\tbne .Lwrong"
    , "\tmov r4, #1", "\tb .Ldone"
    , ".Lwrong:", "\tmov r4, #99"
    , ".Ldone:", "\tsub sp, fp, #12", "\tldmfd sp, {fp, sp, pc}"
    ] ++
  function helper
    [ "\tmov ip, sp", "\tstmfd sp!, {fp, ip, lr, pc}"
    , "\tsub fp, ip, #4", "\tsub sp, sp, #4"
    , "\tmov r2, #0"
    , "\tcmp r0, r1", "\tblt .Lquotient"
    , ".Ldivide:", "\tsub r0, r0, r1", "\tadd r2, r2, #1"
    , "\tcmp r0, r1", "\tbge .Ldivide"
    , ".Lquotient:", "\tmov r0, r2"
    , "\tsub sp, fp, #12", "\tldmfd sp, {fp, sp, pc}"
    ]

analyze :: ReductionMode -> String -> IO Result
analyze mode input = do
  result <- timeout (20 * 1000000) (analysisWithTimingLimit 2000 input Nothing mode)
  maybe (fail "library call analysis timed out") pure result

exitCore :: Invs (CPU WCET) -> IO (Core WCET)
exitCore nodes = case Map.lookup (-1) nodes of
  Just node -> case value node of
    BottomCPU -> fail "library call regression: no completed execution"
    cpu -> case Map.lookup (snd (active cpu)) (multi cpu) of
      Just current -> pure current
      Nothing -> fail "library call regression: no terminal core"
  Nothing -> fail "library call regression: no root exit"

testAvailableBody :: ReductionMode -> IO ()
testAvailableBody mode = do
  (_,_,_,namedNodes,namedOriginal,namedCounts,namedTiming) <-
    analyze mode (divisionSource "__divsi3")
  (_,_,_,ordinaryNodes,ordinaryOriginal,ordinaryCounts,ordinaryTiming) <-
    analyze mode (divisionSource "divide_positive")
  forM_ [("compiler helper",namedNodes),("ordinary helper",ordinaryNodes)] $ \(label,nodes) -> do
    current <- exitCore nodes
    check (label ++ ": supplied division body must return 4")
      (fromValue (getReg (registers current) R0) == (4,4))
    check (label ++ ": caller must take the branch selected by that return value")
      (fromValue (getReg (registers current) R4) == (1,1))
  check "renaming an available compiler helper changes execution counts or timing"
    (namedOriginal == ordinaryOriginal && namedCounts == ordinaryCounts && namedTiming == ordinaryTiming)
  check "call, return, or post-call branch did not execute the supplied body"
    (all (\edge -> Map.lookup edge namedOriginal == Just (TopL 1))
      [(6,14),(27,7),(8,9)] &&
     Map.findWithDefault (TopL 0) (8,11) namedOriginal == TopL 0)
  putStrLn ("Library call witness: supplied __divsi3 returns 4 for 8/2, " ++ show mode ++ ".")

runLibraryCallTests :: IO ()
runLibraryCallTests = bracket temporary removePathForcibly $ \directory ->
  withCurrentDirectory directory $
    bracket (readIORef lrServerOff) (writeIORef lrServerOff) $ \_ -> do
      writeIORef lrServerOff True
      testAssemblyBoundary
      forM_ [NotReduced,Reduced] testAvailableBody
      putStrLn "Library call checks passed (no automatic summaries, unavailable targets, supplied bodies and return-dependent branches)."
  where
    temporary = do
      base <- getTemporaryDirectory
      (path,handle) <- openTempFile base "wcetac-library-calls"
      hClose handle
      removeFile path
      createDirectory path
      pure path
