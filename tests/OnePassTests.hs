{-# LANGUAGE TemplateHaskell #-}
module OnePassTests (runOnePassTests) where

import Control.Exception (bracket)
import Control.Monad (forM_, unless)
import Data.Array (Array, (!), (//), assocs, bounds, elems, listArray)
import Data.Binary (decode, encode)
import Data.IORef (readIORef, writeIORef)
import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map
import qualified Language.Haskell.TH.Syntax as TH
import System.Directory (createDirectory, getTemporaryDirectory, removeFile,
                         removePathForcibly, withCurrentDirectory)
import System.IO (hClose, openTempFile)
import System.Timeout (timeout)

import Analyzer.Certificate
import Analyzer.CountCertificate (CountGraph(..), CountWitness(..))
import Analyzer.LocalCertificate
import Analyzer.OnePass
import Analyzer.PipelineModel (WCET, lrServerOff)
import Analyzer.ValueAbstraction (Value(..))
import Arm.CPU
import Arm.Register (getReg, setReg)
import Arm.RegisterName

type Certificate = LocalCertificate (CPU WCET)

check :: String -> Bool -> IO ()
check label condition = unless condition (fail ("one-pass certificate regression: " ++ label))

sources :: [(String,String)]
sources = $(do
  let paths = [("direct5","benchmarks/proof-audit/loop-bound/direct5.s"),
               ("memory5","benchmarks/proof-audit/loop-bound/memory5.s"),
               ("nested3x2","benchmarks/proof-audit/loop-bound/nested3x2.s"),
               ("consecutive","tests/fixtures/control-flow/consecutive-branches.s")]
  mapM_ (TH.qAddDependentFile . snd) paths
  contents <- TH.runIO (mapM (readFile . snd) paths)
  TH.lift (zip (map fst paths) contents))

nestedCalls :: String
nestedCalls = unlines $ ["\t.text"] ++
  function "main" ["mov r0, #1","bl outer","bl outer"] ++
  function "outer" ["add r0, r0, #2","bl inner"] ++
  function "inner" ["add r0, r0, #3"]
  where
    function name body =
      ["\t.align 2","\t.global " ++ name,"\t.type " ++ name ++ ", %function",name ++ ":",
       "\tmov ip, sp","\tstmfd sp!, {fp, ip, lr, pc}","\tsub fp, ip, #4","\tsub sp, sp, #4"] ++
      map ('\t':) body ++ ["\tsub sp, fp, #12","\tldmfd sp, {fp, sp, pc}",
                           "\t.size " ++ name ++ ", .-" ++ name]

sourceText :: String -> String
sourceText "nested-calls" = nestedCalls
sourceText name = maybe (error ("unknown one-pass fixture: " ++ name)) id (lookup name sources)

expectedCounts :: String -> Maybe EdgeCount
expectedCounts name = fmap (Map.fromList . map (\(edge,n) -> (edge,TopL n))) $ case name of
  "direct5" -> Just $ straight 0 4 1 ++
    [((5,7),1),((6,7),5),((7,8),6),((8,6),5),((8,9),1)] ++
    straight 9 10 1 ++ [((11,-1),1)]
  "memory5" -> Just $ straight 0 7 1 ++ [((8,15),1)] ++
    straight 9 14 5 ++ [((15,16),6),((16,9),5),((16,17),1)] ++
    straight 17 18 1 ++ [((19,-1),1)]
  "nested3x2" -> Just $ straight 0 5 1 ++
    [((6,13),1),((7,8),3),((8,10),3),((9,10),6),((10,11),9),
     ((11,9),6),((11,12),3),((12,13),3),((13,14),4),
     ((14,7),3),((14,15),1)] ++ straight 15 16 1 ++ [((17,-1),1)]
  _ -> Nothing
  where straight lo hi n = [((i,i+1),n) | i <- [lo..hi]]

accept :: String -> Certificate -> IO (EdgeCount,TimingEvidence,LocalCheckStats)
accept source certificate = do
  result <- checkLocalCertificate source certificate
  either (fail . ("one-pass certificate rejected: " ++)) pure result

reject :: String -> String -> String -> Certificate -> IO ()
reject label diagnostic source certificate = do
  result <- checkLocalCertificate source certificate
  case result of
    Left problem -> check (label ++ ": wrong diagnostic: " ++ problem) (diagnostic `isInfixOf` problem)
    Right _ -> fail ("one-pass certificate accepted tampering: " ++ label)

terminalAnnotations :: Certificate -> [(Int,LocalAnnotation (CPU WCET))]
terminalAnnotations certificate =
  [(i,a) | (i,a) <- assocs (localAnnotations certificate), null (localCoverage certificate ! i)]

terminalValue :: RegisterName -> LocalAnnotation (CPU WCET) -> Value
terminalValue name annotation = getReg (registers core) name
  where cpuState = value (annotationState annotation)
        core = multi cpuState Map.! snd (active cpuState)

testStats :: Certificate -> LocalCheckStats -> IO ()
testStats certificate stats = do
  let rows = elems (localCoverage certificate)
      nodes = length rows
      obligations = sum (map length rows)
      -- Fork rows contain feasible zero-counter control arcs; a row of
      -- infeasible obligations still belongs to one checked transformer.
      controlOnly (Just arc) = arcCounter arc == Nothing
      controlOnly Nothing = False
      transfers = length [() | row <- rows, not (null row), not (all controlOnly row)]
      edges = length [() | row <- rows, Just _ <- row]
      dimensions = length (elems (localCountEdges certificate))
      scalarChecks = toInteger dimensions * (1 + 2 * toInteger nodes + 1 + toInteger edges)
  check "checker did not report one visit per supplied annotation" (checkedAnnotations stats == nodes)
  check "checker obligation count does not cover both complementary routes"
    (checkedObligations stats == obligations)
  check "checker repeated or skipped a local machine transformer"
    (checkedTransfers stats == transfers)
  check "coordinated must-cache transfer introduced internal timing alternatives"
    (all (\row -> null row || all controlOnly row || length row == 1) rows)
  check "counter checker scalar accounting changed" (checkedCounterInequalities stats == scalarChecks)
  check "local closure claimed to check an LP witness" (checkedLPEntries stats == 0)

testSource :: String -> IO Certificate
testSource name = do
  let source = sourceText name
  certificate <- produceLocalCertificate 3000 source
  (counts,timing,stats) <- accept source certificate
  testStats certificate stats
  check (name ++ ": local summary differs from checked summary")
    (localSummary certificate == Right (counts,timing))
  case expectedCounts name of
    Just expected -> check (name ++ ": counts disagree with hand-derived source trace") (counts == expected)
    Nothing -> pure ()
  let terminals = terminalAnnotations certificate
  check (name ++ ": no complete root-exit annotation") (not (null terminals))
  case name of
    "consecutive" -> forM_ terminals $ \(_,a) -> do
      check "consecutive diamonds changed the selected instruction trace"
        (terminalValue R6 a == RegVal (121,121))
      check "consecutive diamonds lost an aliased write"
        (terminalValue R8 a == RegVal (231,231))
    "nested-calls" -> forM_ terminals $ \(_,a) ->
      check "nested repeated calls lost a body or calling continuation"
        (terminalValue R0 a == RegVal (11,11))
    _ -> pure ()
  let transported = decode (encode certificate) :: Certificate
  check (name ++ ": local evidence did not round-trip canonically")
    (encode transported == encode certificate)
  (transportedCounts,transportedTiming,transportedStats) <- accept source transported
  check (name ++ ": transport changed independently checked evidence")
    (transportedCounts == counts && transportedTiming == timing && transportedStats == stats)
  pure certificate

replaceAt :: Int -> a -> [a] -> [a]
replaceAt position replacement values =
  [if index == position then replacement else value | (index,value) <- zip [0..] values]

setArc :: Int -> Int -> Maybe LocalArc -> Certificate -> Certificate
setArc node slot arc certificate = certificate { localCoverage = coverage //
  [(node,replaceAt slot arc (coverage ! node))] }
  where coverage = localCoverage certificate

machineArcs :: Certificate -> [(Int,Int,LocalArc)]
machineArcs certificate =
  [(node,slot,arc) | (node,row) <- assocs (localCoverage certificate),
                    (slot,Just arc) <- zip [0..] row, arcCounter arc /= Nothing]

changeRegister :: Int -> RegisterName -> Value -> Certificate -> Certificate
changeRegister index name numeric certificate = certificate {localAnnotations = annotations // [(index,changed)]}
  where
    annotations = localAnnotations certificate
    annotation = annotations ! index
    node = annotationState annotation
    cpuState = value node
    cores = Map.adjust (\core -> core {registers = setReg (registers core) name numeric})
      (snd (active cpuState)) (multi cpuState)
    changed = annotation {annotationState = node {value = cpuState {multi = cores}}}

testTampering :: Certificate -> IO ()
testTampering certificate = do
  let source = sourceText "direct5"
  (node,slot,arc) <- case [x | x@(_,_,a) <- machineArcs certificate, arcCharge a > 0] of
    x:_ -> pure x
    [] -> fail "one-pass fixture has no charged machine arc"
  reject "omitted feasible outcome" "feasible successor was omitted" source
    (setArc node slot Nothing certificate)
  reject "omitted outgoing obligation" "missing or extra outgoing obligation" source
    certificate {localCoverage = localCoverage certificate // [(node,[])]}
  reject "invalid target reference" "invalid coverage reference" source
    (setArc node slot (Just arc {arcTarget = snd (bounds (localAnnotations certificate)) + 1}) certificate)
  reject "wrong target location" "coverage reference changes control location" source
    (setArc node slot (Just arc {arcTarget = localEntry certificate}) certificate)
  reject "understated machine charge" "understated timing charge" source
    (setArc node slot (Just arc {arcCharge = arcCharge arc - 1}) certificate)
  reject "missing counter increment" "missing or invented traversal increment" source
    (setArc node slot (Just arc {arcCounter = Nothing}) certificate)
  let annotations = localAnnotations certificate
      wrongValues = [(arcTarget a,word) | (_,_,a) <- machineArcs certificate,
                     RegVal (word,upper) <- [terminalValue R0 (annotations ! arcTarget a)], word == upper]
  case wrongValues of
    (target,word):_ -> reject "register underapproximation" "successor is not included" source
      (changeRegister target R0 (RegVal (word + 1,word + 1)) certificate)
    [] -> fail "one-pass fixture has no initialized numeric annotation"
  let witness = localCounts certificate
      upper = countUpperBounds witness
      positive = [(dimension,n) | (dimension,n) <- assocs upper, n > 0]
  case positive of
    (dimension,n):_ -> reject "understated traversal bound" "node bound exceeds" source
      certificate {localCounts = witness {countUpperBounds = upper // [(dimension,n-1)]}}
    [] -> fail "one-pass fixture has no positive traversal capacity"
  let missing = listArray (0,snd (bounds upper)-1) (init (elems upper))
  reject "missing traversal dimension" "global bounds do not cover every counter" source
    certificate {localCounts = witness {countUpperBounds = missing}}

testNonleast :: Certificate -> IO ()
testNonleast certificate = do
  let source = sourceText "direct5"
  terminal <- case terminalAnnotations certificate of
    (index,a):_ | terminalValue R0 a == RegVal (0,0) -> pure index
    _ -> fail "one-pass terminal fixture lacks its known zero result"
  -- R0 is dead at the root exit. Its wider invariant is sound and changes
  -- the certificate bytes, so equality with producer replay cannot accept it.
  let wider = changeRegister terminal R0 (RegVal (0,1)) certificate
  check "nonleast numeric fixture did not change the supplied evidence"
    (encode wider /= encode certificate)
  _ <- accept source wider
  let witness = localCounts certificate
      increase values = listArray (bounds values) (map (+1) (elems values))
      raised = witness {countAtNodes = listArray (bounds (countAtNodes witness))
                          (map increase (elems (countAtNodes witness))),
                        countUpperBounds = increase (countUpperBounds witness)}
  _ <- accept source certificate {localCounts = raised}
  pure ()

-- An invariant may contain a valid extra alternative with no incoming arc.
-- It must still be a domain element. Previously an invalid interval at such
-- a terminal annotation escaped both successor execution and inclusion.
testTerminalAdmission :: Certificate -> IO ()
testTerminalAdmission certificate = do
  (terminal,annotation) <- case terminalAnnotations certificate of
    first:_ -> pure first
    [] -> fail "terminal admission fixture has no completed execution"
  let source = sourceText "direct5"
      annotations = localAnnotations certificate
      fresh = length (elems annotations)
      witness = localCounts certificate
      extended = certificate
        {localAnnotations = listArray (0,fresh) (elems annotations ++ [annotation]),
         localCoverage = listArray (0,fresh) (elems (localCoverage certificate) ++ [[]]),
         localCounts = witness {countAtNodes = listArray (0,fresh)
           (elems (countAtNodes witness) ++ [countAtNodes witness ! terminal])}}
      -- The added alternative is deliberately nonleast, so acceptance cannot
      -- rely on a duplicate-node ban or equality with producer discovery.
      wider = changeRegister fresh R0 (RegVal (0,1)) extended
      malformed = changeRegister fresh R0 (RegVal (3,2)) extended
      transported = decode (encode malformed) :: Certificate
  (counts,timing,stats) <- accept source wider
  (originalCounts,originalTiming,_) <- accept source certificate
  check "valid extra terminal changed the proved count or timing summaries"
    (counts == originalCounts && timing == originalTiming)
  check "valid extra terminal was not checked"
    (checkedAnnotations stats == fresh + 1)
  check "malformed terminal was changed by transport"
    (encode transported == encode malformed)
  full <- checkLocalCertificate source transported
  check "full checker admitted an invalid interval in a disconnected terminal"
    (case full of Left _ -> True; _ -> False)
  closure <- checkInvariantEvidence source (invariantEvidence transported)
  check "invariant-only checker admitted a malformed terminal domain element"
    (case closure of Left _ -> True; _ -> False)

-- Architectural/timing closure is a useful result before any finite count
-- proof or LP witness exists. Its standalone API must remain independent of
-- the successful complete-certificate path exercised above.
testIndependentInvariant :: Certificate -> IO ()
testIndependentInvariant certificate = do
  let source = sourceText "direct5"
      acceptInvariant evidence = do
        result <- checkInvariantEvidence source evidence
        either (fail . ("independent invariant rejected: " ++)) pure result
      checkOnlyClosure evidence graph stats = do
        check "independent checker skipped an annotation"
          (checkedAnnotations stats == length (elems (invariantAnnotations evidence)))
        check "independent checker skipped a complementary obligation"
          (checkedObligations stats == sum (map length (elems (invariantCoverage evidence))))
        check "independent invariant result inferred or checked traversal bounds"
          (checkedCounterInequalities stats == 0)
        check "independent invariant result claimed an LP proof" (checkedLPEntries stats == 0)
        check "independent graph does not describe the checked annotations"
          (countNodes graph == checkedAnnotations stats &&
           countDimensions graph == length (elems (invariantCountEdges evidence)))
  standalone <- produceInvariantEvidence 3000 source
  (graph,stats) <- acceptInvariant standalone
  checkOnlyClosure standalone graph stats

  let witness = localCounts certificate
      upper = countUpperBounds witness
  (dimension,bound) <- case [(i,n) | (i,n) <- assocs upper, n > 0] of
    first:_ -> pure first
    [] -> fail "independent fixture has no positive traversal bound"
  let invalidCounts = certificate
        {localCounts = witness {countUpperBounds = upper // [(dimension,bound - 1)]}}
      architecture = invariantEvidence invalidCounts
  reject "invalid full count proof" "node bound exceeds" source invalidCounts
  (independentGraph,independentStats) <- acceptInvariant architecture
  checkOnlyClosure architecture independentGraph independentStats

  -- Component independence must not weaken its own transition obligations.
  let standaloneArcs = [(node,slot,arc) |
        (node,row) <- assocs (invariantCoverage standalone),
        (slot,Just arc) <- zip [0..] row, arcCounter arc /= Nothing]
  (node,slot,_) <- case standaloneArcs of
    first:_ -> pure first
    [] -> fail "independent invariant has no machine transition"
  let rows = invariantCoverage standalone
      omitted = standalone {invariantCoverage = rows //
        [(node,replaceAt slot Nothing (rows ! node))]}
  rejected <- checkInvariantEvidence source omitted
  case rejected of
    Left reason -> check "independent checker rejected omission for an unrelated reason"
      ("feasible successor was omitted" `isInfixOf` reason)
    Right _ -> fail "independent invariant checker omitted a feasible transition"

withScratch :: IO a -> IO a
withScratch action = bracket acquire removePathForcibly (\directory -> withCurrentDirectory directory action)
  where
    acquire = do
      parent <- getTemporaryDirectory
      (directory,handle) <- openTempFile parent "wcetac-one-pass"
      hClose handle
      removeFile directory
      createDirectory directory
      pure directory

runOnePassTests :: IO ()
runOnePassTests = withScratch $
  bracket (readIORef lrServerOff) (writeIORef lrServerOff) $ \_ -> do
    writeIORef lrServerOff False
    result <- timeout (60 * 1000000) $ do
      direct <- testSource "direct5"
      forM_ ["memory5","nested3x2","nested-calls","consecutive"] $ \name -> testSource name >> pure ()
      testTampering direct
      testNonleast direct
      testTerminalAdmission direct
      testIndependentInvariant direct
    check "local certificate tests timed out" (case result of Just () -> True; _ -> False)
    putStrLn "one-pass local certificate tests passed"
