{-# LANGUAGE TemplateHaskell #-}
module LPMappingTests (runLPMappingTests) where

import Control.Exception (SomeException, bracket, displayException, try)
import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified Data.Map as Map
import Data.Word (Word32)
import qualified Language.Haskell.TH.Syntax as TH
import System.Directory (createDirectory, getTemporaryDirectory, removeFile,
                         removePathForcibly, withCurrentDirectory)
import System.IO (hClose, openTempFile)

import Analyzer.Analysis (ReductionMode(..), Relations, analysisWithLimit)
import Analyzer.Certificate
import Analyzer.ILP (calculation, maxCountAt)
import Analyzer.Label
import Analyzer.Lattice (Initialize(initial))
import Analyzer.PipelineModel (WCET(..))
import Analyzer.Semantics
import Arm.Instruction
import Arm.CPU (CPU)
import Arm.Operand (Operand(Reg, Con))
import Arm.Pipeline (Cost(emptyCost))
import Arm.RegisterName

check :: String -> Bool -> IO ()
check name condition = unless condition (fail name)

expectUnknown :: String -> String -> IO a -> IO ()
expectUnknown name reason action = do
  result <- try (action >> pure ()) :: IO (Either SomeException ())
  case result of
    Left problem -> check (name ++ ": unexpected diagnostic " ++ displayException problem)
      (reason `isInfixOf` displayException problem)
    Right () -> fail (name ++ ": accepted")

inScratch action = bracket create removePathForcibly (\path -> withCurrentDirectory path action)
  where create = do
          temporary <- getTemporaryDirectory
          (path,handle) <- openTempFile temporary "wcetac-lp-entry-test"
          hClose handle
          removeFile path
          createDirectory path
          pure path

relation :: Integer -> Integer -> Expr -> Rel (St ())
relation from to instructions = Rel (state to, instructions, state from)
  where state n = initial { labelSt = NodeL (Identifier n (Proc 1 "main" "main") Nothing) }

timing :: Word32 -> Int -> Prop WCET
timing counter cycles = Prop Nop counter Nothing ((emptyCost :: WCET) {taskcycles = cycles})

mainwhileSource :: String
mainwhileSource = $(do
  TH.qAddDependentFile "data/mainwhile.s"
  TH.runIO (readFile "data/mainwhile.s") >>= TH.lift)

runLPMappingTests :: IO ()
runLPMappingTests = do
  -- At node 1, the incoming instruction retires at PC 4 and the first
  -- instruction of the reduced outgoing pair retires at PC 8. Distinct
  -- contexts at the same PC contribute a maximum, then the PCs are summed.
  let reduced = [relation 0 1 (Exec Nop),
                 relation 1 3 (Cons (Mov (Reg R0) (Con 0)) (Exec Nop))]
      aggregate graph costs = snd <$> maxCountAt graph (Map.singleton 1 costs) Map.empty [] 1
  actual <- aggregate reduced [timing 4 7,timing 4 9,timing 8 3]
  check "LP objective must maximize by PC before summing distinct PCs" (actual == 12)
  boundary <- aggregate reduced [timing 4 (maxBound - 1),timing 8 1]
  check "largest representable LP cost was unnecessarily rejected" (boundary == maxBound)
  expectUnknown "LP reduced-block cost overflow" "TIMING UNKNOWN" $
    aggregate reduced [timing 4 maxBound,timing 8 1]
  expectUnknown "negative maximum candidate hidden by a larger valid cost" "TIMING UNKNOWN" $
    aggregate reduced [timing 4 (-1),timing 4 9,timing 8 3]
  expectUnknown "negative reduced-block instruction cost" "TIMING UNKNOWN" $
    aggregate reduced [timing 4 7,timing 8 (-1)]

  -- A return hook charges its own PC and the internal PCs of the returning
  -- reduced block. It shares the same checked sum, including its boundary.
  let returning = [relation 10 (-1) (Cons (Mov (Reg R0) (Con 0))
                                                (Cons (Mov (Reg R1) (Con 1)) (Exec Nop))),
                   relation 6 7 (Exec Nop)]
      returnCost values = snd <$> maxCountAt returning (Map.singleton 6 values)
                                           Map.empty [(6,10)] 6
  returned <- returnCost [timing 24 2,timing 44 3,timing 48 4]
  check "return-hook cost failed to sum its distinct retired PCs" (returned == 9)
  expectUnknown "return-hook aggregate overflow" "TIMING UNKNOWN" $
    returnCost [timing 24 maxBound,timing 44 1,timing 48 0]

  -- Validation happens before the consumer constructs/checks its matrix.
  -- No optimizer is invoked by these malformed-input checks.
  let one = [relation 0 1 (Exec Nop)]
      times = Map.empty :: Times WCET
      consume graph capacities = calculation graph times capacities NotReduced Consumer
                                  (Just (0,Map.empty,Map.empty))
  expectUnknown "missing capacity" "edge-capacity keys" (consume one Map.empty)
  expectUnknown "extraneous capacity" "edge-capacity keys"
    (consume one (Map.fromList [(0,TopL 1),(1,TopL 1)]))
  expectUnknown "negative capacity" "negative edge capacity"
    (consume one (Map.singleton 0 (TopL (-1))))
  expectUnknown "empty graph" "empty relation graph" (consume ([] :: [Rel (St ())]) Map.empty)
  expectUnknown "node integer conversion overflow" "program point is outside"
    (consume [relation 0 (toInteger (maxBound :: Int) + 1) (Exec Nop)]
             (Map.singleton 0 (TopL 1)))
  let rootEdge = case head one of
        Rel (end,instruction,start) -> Rel (end,instruction,
          start {labelSt = RootL (identifier (labelSt start))})
  supported <- consume [rootEdge] (Map.singleton 0 (TopL 1))
  check "supported main-entry shape failed before certificate checking" (length supported == 1)
  expectUnknown "unmarked first edge" "first relation must be the main entry"
    (consume one (Map.singleton 0 (TopL 1)))
  expectUnknown "entry capacity zero" "entry capacity must be exactly one"
    (consume [rootEdge] (Map.singleton 0 (TopL 0)))
  expectUnknown "entry capacity greater than one" "entry capacity must be exactly one"
    (consume [rootEdge] (Map.singleton 0 (TopL 2)))
  expectUnknown "entry has incoming flow" "one outgoing relation and no incoming"
    (consume [rootEdge,relation 1 0 (Exec Nop)] (Map.fromList [(0,TopL 1),(1,TopL 1)]))
  expectUnknown "entry splits before its normalized edge" "one outgoing relation and no incoming"
    (consume [rootEdge,relation 0 2 (Exec Nop)] (Map.fromList [(0,TopL 1),(1,TopL 1)]))
  -- Exercise the actual assembler, CFG ordering, and completed Frontier. The
  -- original mainwhile helper is placed first and main calls it twice. The
  -- first sorted relation consequently has concrete count 2, while main's
  -- actual entry has count 1: imposing d0=1 would exclude this execution.
  let sourceLines = lines mainwhileSource
      functions = dropWhile (/= "\t.global\tmain") sourceLines
      (mainLines,rest) = break (== "\t.global\tloop") functions
      helperLines = takeWhile (not . isInfixOf "\t.ident") rest
      callTwice line | line == "\tbl\tloop" = [line,line]
                     | otherwise = [line]
      helperFirst = unlines (["\t.text","\t.align\t2"] ++ helperLines
                            ++ concatMap callTwice mainLines)
  (_,_,actualRelations,_,_,actualCounts) <- inScratch $
    analysisWithLimit 2000 helperFirst Nothing NotReduced
    :: IO (Relations WCET,Relations WCET,Relations WCET,Invs (CPU WCET),EdgeCount,EdgeCount)
  let first = head actualRelations
      firstPair = (ppoint (source first),ppoint (sink first))
  check "helper-first witness no longer exercises repeated d0"
    (procName (parent (source first)) == "loop" && Map.lookup firstPair actualCounts == Just (TopL 2))
  check "helper-first witness lost the single real main entry"
    ([(ppoint (source r), Map.lookup (ppoint (source r),ppoint (sink r)) actualCounts)
      | r <- actualRelations, root (source r), procName (parent (source r)) == "main"]
      == [(15,Just (TopL 1))])
  expectUnknown "helper-before-main flow normalization" "first relation must be the main entry" $
    consume actualRelations (pairsToEdges actualCounts actualRelations)
  putStrLn "LP mapping boundary tests passed."
