{-# LANGUAGE TemplateHaskell #-}
module CLIIntegrationTests (runCLIIntegrationTests) where

import Control.Exception (bracket)
import Control.Monad (forM_, unless)
import qualified Data.ByteString as StrictBS
import qualified Data.ByteString.Lazy as BS
import qualified Data.Map as Map
import Data.List (isInfixOf)
import qualified Language.Haskell.TH.Syntax as TH
import System.Directory (copyFile, createDirectory, doesFileExist, getTemporaryDirectory, removeFile, removePathForcibly)
import System.Exit (ExitCode(..))
import System.FilePath ((</>))
import System.IO (hClose, openBinaryTempFile)
import System.Process (CreateProcess(..), proc, readCreateProcessWithExitCode)
import System.Timeout (timeout)

import Arm.CPU
import Arm.Register (fromValue, getReg)
import Arm.RegisterName (RegisterName(R0, R6, R8, R10))
import Analyzer.Certificate
import Analyzer.Serializer
import Analyzer.TimingModel
import Paths_wcetac (getDataFileName)

-- Exercise the actual installed CLI in separate processes. One generation and
-- one independent successful consumer run establish the baseline; every negative
-- case must report a validation failure as well as exit unsuccessfully.
runCLIIntegrationTests :: IO ()
runCLIIntegrationTests = bracket temporaryWorkspace removePathForcibly $ \directory -> do
  writeFile (directory </> "input.s") fixture
  let original = directory </> "valid.bin"
      base = ["--datadir", directory, "--noreduce"]
      verify path = base ++ ["--verify", path, "input"]
  (generated, generationOutput, generationError) <- run directory (base ++ ["--certificate", original, "input"])
  unless (generated == ExitSuccess) (fail ("CLI certificate generation failed: " ++ generationOutput ++ generationError))
  (accepted, acceptanceOutput, acceptanceError) <- run directory (verify original)
  unless (accepted == ExitSuccess && "CERTIFICATE VALIDATION: OK (reference replay)" `isInfixOf` acceptanceOutput) $
    fail ("independent CLI verification failed: " ++ acceptanceOutput ++ acceptanceError)
  envelope <- readCertificateFile original >>= either fail pure
  unless (certificateService envelope == defaultTimingModel) $
    fail "reference CLI did not record its independently configured default LR contract"
  (mismatched, mismatchOutput, mismatchErrors) <- run directory
    (base ++ ["--lr-latency","1/2","--verify",original,"input"])
  unless (mismatched /= ExitSuccess &&
          "CERTIFICATE VALIDATION: FAILED" `isInfixOf` mismatchOutput &&
          "certificate service contract differs" `isInfixOf` (mismatchOutput ++ mismatchErrors)) $
    fail ("reference replay ignored changed LR assumptions with the same rounded delay: " ++
      mismatchOutput ++ mismatchErrors)
  let cert = certificatePayload envelope
      withPayload payload = envelope {certificatePayload = payload}
      invalidPackets =
        [ ("wcet", withPayload cert {wcet = wcet cert - 1})
        , ("bounds", withPayload cert {edgeCount = Map.map succ (edgeCount cert)})
        , ("timing", withPayload cert {timingEvidence = (timingEvidence cert)
              {transferCosts = Map.map (+1) (transferCosts (timingEvidence cert))}})
        , ("entry", withPayload cert {timingEvidence = (timingEvidence cert)
              {timingEntry = timingEntry (timingEvidence cert) + 1}})
        , ("invariant", withPayload cert {invariants = Map.map changeNode (invariants cert)})
        , ("source", envelope {certificateSource = certificateSource envelope ++ "\n"})
        , ("service", envelope {certificateService = TDMComparator})
        ]
  unless (not (Map.null (edgeCount cert))) (fail "CLI fixture has no flow evidence")
  unless (not (Map.null (invariants cert))) (fail "CLI fixture has no invariant evidence")
  forM_ invalidPackets $ \(name, packet) -> do
    unless (not (sameEvidence envelope packet)) (fail ("ineffective mutation: " ++ name))
    let path = directory </> (name ++ ".bin")
    writeCertificateFile path packet
    reject directory name (verify path)
  compressed <- StrictBS.readFile original
  let truncated = directory </> "truncated.bin"
      malformed = directory </> "malformed.bin"
  StrictBS.writeFile truncated (StrictBS.take (StrictBS.length compressed `div` 2) compressed)
  BS.writeFile malformed (BS.pack [0,1,2,3])
  reject directory "truncated" (verify truncated)
  reject directory "malformed" (verify malformed)
  -- This loop depends on a counter absent from its outer guard. Its five
  -- iterations must be executed even while the guard operand remains unchanged.
  writeFile (directory </> "indirect5.s") loopFixture
  let loopCertificate = directory </> "indirect5.bin"
  (loopGenerated, loopOutput, loopError) <- run directory
    (base ++ ["--certificate", loopCertificate, "indirect5"])
  unless (loopGenerated == ExitSuccess) $
    fail ("loop certificate generation failed: " ++ loopOutput ++ loopError)
  (loopAccepted, loopAcceptanceOutput, loopAcceptanceError) <- run directory
    (base ++ ["--verify", loopCertificate, "indirect5"])
  unless (loopAccepted == ExitSuccess && "CERTIFICATE VALIDATION: OK (reference replay)" `isInfixOf` loopAcceptanceOutput) $
    fail ("independent loop verification failed: " ++ loopAcceptanceOutput ++ loopAcceptanceError)

  let unfinished = directory </> "unfinished.bin"
  unknown directory "finite loop with insufficient budget" unfinished
    (base ++ ["--flow-budget", "1", "--certificate", unfinished, "indirect5"])
  (limitedReplay, replayOutput, replayError) <- run directory
    (base ++ ["--flow-budget", "1", "--verify", loopCertificate, "indirect5"])
  unless (limitedReplay /= ExitSuccess &&
          "LOOP BOUND UNKNOWN" `isInfixOf` (replayOutput ++ replayError) &&
          "CERTIFICATE VALIDATION: FAILED" `isInfixOf` replayOutput) $
    fail ("replay accepted an unfinished analysis: " ++ replayOutput ++ replayError)

  -- These loops must now terminate through real stores/reloads, with a full
  -- certificate accepted independently in both graph modes.
  mainwhileSource <- getDataFileName "mainwhile.s"
  copyFile mainwhileSource (directory </> "mainwhile.s")
  writeFile (directory </> "memory5.s") memoryFixture
  forM_ ["memory5", "mainwhile"] $ \name ->
    forM_ [("original", ["--noreduce"]), ("reduced", [])] $ \(mode, flags) -> do
      let certificate = directory </> (name ++ "-" ++ mode ++ ".bin")
          options = ["--datadir",directory,"--flow-budget","2000"] ++ flags
      (generatedMemory, memoryOutput, memoryError) <- run directory
        (options ++ ["--certificate", certificate, name])
      unless (generatedMemory == ExitSuccess) $
        fail (name ++ " " ++ mode ++ " certificate generation failed: " ++ memoryOutput ++ memoryError)
      (verifiedMemory, verificationOutput, verificationError) <- run directory
        (options ++ ["--verify", certificate, name])
      unless (verifiedMemory == ExitSuccess &&
              "CERTIFICATE VALIDATION: OK (reference replay)" `isInfixOf` verificationOutput) $
        fail (name ++ " " ++ mode ++ " independent replay failed: " ++ verificationOutput ++ verificationError)

  -- The former consecutive-branch failure must also produce a complete
  -- certificate. Check its architectural result before independent replay so
  -- agreement between producer and consumer cannot hide an omitted diamond.
  writeFile (directory </> "consecutive-branches.s") consecutiveBranchesFixture
  forM_ [("original", ["--noreduce"]), ("reduced", [])] $ \(mode, flags) -> do
    let certificate = directory </> ("consecutive-branches-" ++ mode ++ ".bin")
        options = ["--datadir",directory,"--flow-budget","2000"] ++ flags
    (generatedBranches, branchOutput, branchError) <- run directory
      (options ++ ["--certificate", certificate, "consecutive-branches"])
    unless (generatedBranches == ExitSuccess) $
      fail ("consecutive branches " ++ mode ++ " generation failed: " ++ branchOutput ++ branchError)
    branchEnvelope <- readCertificateFile certificate >>= either fail pure
    case Map.lookup (-1) (invariants (certificatePayload branchEnvelope)) of
      Just node -> case value node of
        BottomCPU -> fail ("consecutive branches " ++ mode ++ " has bottom exit evidence")
        cpu -> case Map.lookup (snd (active cpu)) (multi cpu) of
          Just core -> forM_ [(R6,121),(R8,231),(R10,77)] $ \(register,expected) ->
            unless (fromValue (getReg (registers core) register) == (expected,expected)) $
              fail ("consecutive branches " ++ mode ++ " has incorrect " ++ show register ++ " exit evidence")
          Nothing -> fail ("consecutive branches " ++ mode ++ " has no active core")
      Nothing -> fail ("consecutive branches " ++ mode ++ " has no exit evidence")
    (verifiedBranches, verificationOutput, verificationError) <- run directory
      (options ++ ["--verify", certificate, "consecutive-branches"])
    unless (verifiedBranches == ExitSuccess &&
            "CERTIFICATE VALIDATION: OK (reference replay)" `isInfixOf` verificationOutput) $
      fail ("consecutive branches " ++ mode ++ " independent replay failed: " ++ verificationOutput ++ verificationError)

  -- A formerly summarized name must execute its supplied body. This body is a
  -- small call/return witness, not an implementation of the division helper.
  -- Its r0=4 result distinguishes execution from the old no-effect summary,
  -- which left the caller's r0=8 unchanged.
  writeFile (directory </> "local-helper.s") localHelperFixture
  forM_ [("original", ["--noreduce"]), ("reduced", [])] $ \(mode, flags) -> do
    let certificate = directory </> ("local-helper-" ++ mode ++ ".bin")
        options = ["--datadir",directory,"--tdm"] ++ flags
    (generatedHelper, helperOutput, helperError) <- run directory
      (options ++ ["--certificate", certificate, "local-helper"])
    unless (generatedHelper == ExitSuccess) $
      fail ("local helper " ++ mode ++ " generation failed: " ++ helperOutput ++ helperError)
    helperEnvelope <- readCertificateFile certificate >>= either fail pure
    case Map.lookup (-1) (invariants (certificatePayload helperEnvelope)) of
      Just node -> case value node of
        BottomCPU -> fail ("local helper " ++ mode ++ " has bottom exit evidence")
        cpu -> case Map.lookup (snd (active cpu)) (multi cpu) of
          Just core | fromValue (getReg (registers core) R0) == (4,4) -> pure ()
          _ -> fail ("local helper " ++ mode ++ " did not retain the supplied body's r0=4 result")
      Nothing -> fail ("local helper " ++ mode ++ " has no exit evidence")
    (verifiedHelper, verificationOutput, verificationError) <- run directory
      (options ++ ["--verify", certificate, "local-helper"])
    unless (verifiedHelper == ExitSuccess &&
            "CERTIFICATE VALIDATION: OK (reference replay)" `isInfixOf` verificationOutput) $
      fail ("local helper " ++ mode ++ " independent replay failed: " ++ verificationOutput ++ verificationError)

  -- Missing bodies must be inconclusive, whether the name previously selected
  -- a library summary or was an ordinary unresolved control-flow symbol.
  forM_ [("division", "bl", "__divsi3"), ("printf", "bl", "printf"),
         ("ordinary-call", "bl", "unavailable_body"),
         ("ordinary-branch", "b", "unavailable_target")] $ \(name, opcode, target) -> do
    writeFile (directory </> (name ++ ".s")) (callFixture opcode target)
    forM_ [("original", ["--noreduce"]), ("reduced", [])] $ \(mode, flags) -> do
      let certificate = directory </> (name ++ "-" ++ mode ++ ".bin")
          options = ["--datadir",directory,"--tdm"] ++ flags
      (status, output, errors) <- run directory
        (options ++ ["--certificate", certificate, name])
      certificateExists <- doesFileExist certificate
      unless (status /= ExitSuccess &&
              "CONTROL FLOW UNKNOWN: unresolved branch/call target" `isInfixOf` (output ++ errors) &&
              target `isInfixOf` (output ++ errors) &&
              not ("WCET=" `isInfixOf` (output ++ errors)) && not certificateExists) $
        fail ("unavailable " ++ name ++ " " ++ mode ++ " did not report Unknown without a certificate: " ++ output ++ errors)
  putStrLn "CLI certificate integration checks passed."
  where
    changeNode node = node {value = changeCPU (value node)}
    changeCPU BottomCPU = BottomCPU
    changeCPU cpu = cpu {multi = Map.map (\core -> core {coreId = coreId core + 1}) (multi cpu)}

-- A real but deliberately small ARM input keeps transport/checking regressions
-- separate from the known convergence limitations of the larger benchmarks.
fixture :: String
fixture = unlines
  [ "\t.text", "\t.align\t2", "\t.global\tmain", "\t.type\tmain, %function"
  , "main:", "\tmov\tip, sp", "\tstmfd\tsp!, {fp, ip, lr, pc}"
  , "\tsub\tfp, ip, #4", "\tsub\tsp, sp, #4", "\tmov\tr0, #3"
  , "\tsub\tr0, r0, #1", "\tsub\tsp, fp, #12", "\tldmfd\tsp, {fp, sp, pc}"
  , "\t.size\tmain, .-main"
  ]

loopFixture :: String
loopFixture = unlines
  [ "\t.text", "\t.align\t2", "\t.global\tmain", "\t.type\tmain, %function"
  , "main:", "\tmov\tip, sp", "\tstmfd\tsp!, {fp, ip, lr, pc}"
  , "\tsub\tfp, ip, #4", "\tsub\tsp, sp, #8"
  , "\tmov\tr0, #1", "\tmov\tr1, #5", "\tb\t.Lcheck"
  , ".Lbody:", "\tsub\tr1, r1, #1", "\tcmp\tr1, #0", "\tmoveq\tr0, #0"
  , ".Lcheck:", "\tcmp\tr0, #0", "\tbgt\t.Lbody"
  , "\tmov\tr0, #0", "\tsub\tsp, fp, #12", "\tldmfd\tsp, {fp, sp, pc}"
  , "\t.size\tmain, .-main"
  ]

callFixture :: String -> String -> String
callFixture opcode target = unlines
  [ "\t.text", "\t.align\t2", "\t.global\tmain", "\t.type\tmain, %function"
  , "main:", "\tmov\tip, sp", "\tstmfd\tsp!, {fp, ip, lr, pc}"
  , "\tsub\tfp, ip, #4", "\tsub\tsp, sp, #4", "\tmov\tr0, #8"
  , "\tmov\tr1, #2", "\t" ++ opcode ++ "\t" ++ target
  , "\tsub\tsp, fp, #12", "\tldmfd\tsp, {fp, sp, pc}"
  , "\t.size\tmain, .-main"
  ]

localHelperFixture :: String
localHelperFixture = callFixture "bl" "__divsi3" ++ unlines
  [ "\t.align\t2", "\t.global\t__divsi3", "\t.type\t__divsi3, %function"
  , "__divsi3:", "\tmov\tip, sp", "\tstmfd\tsp!, {fp, ip, lr, pc}"
  , "\tsub\tfp, ip, #4", "\tsub\tsp, sp, #4", "\tmov\tr0, #4"
  , "\tsub\tsp, fp, #12", "\tldmfd\tsp, {fp, sp, pc}"
  , "\t.size\t__divsi3, .-__divsi3"
  ]

memoryFixture :: String
memoryFixture = $(do
  let path = "benchmarks/proof-audit/loop-bound/memory5.s"
  TH.qAddDependentFile path
  contents <- TH.runIO (readFile path)
  TH.lift contents)

consecutiveBranchesFixture :: String
consecutiveBranchesFixture = $(do
  let path = "tests/fixtures/control-flow/consecutive-branches.s"
  TH.qAddDependentFile path
  contents <- TH.runIO (readFile path)
  TH.lift contents)

run :: FilePath -> [String] -> IO (ExitCode, String, String)
run directory arguments = do
  result <- timeout (60 * 1000000) $
    readCreateProcessWithExitCode (proc "wcetac" (arguments ++ ["+RTS", "-M1024m", "-RTS"])) {cwd = Just directory} ""
  case result of
    Nothing -> fail ("CLI process exceeded 60 seconds: " ++ show arguments)
    Just value -> pure value

reject :: FilePath -> String -> [String] -> IO ()
reject directory label arguments = do
  (status, output, errors) <- run directory arguments
  unless (status /= ExitSuccess && "CERTIFICATE VALIDATION: FAILED" `isInfixOf` output) $
    fail ("CLI accepted or failed unexpectedly for " ++ label ++ ": " ++ output ++ errors)

unknown :: FilePath -> String -> FilePath -> [String] -> IO ()
unknown directory label certificatePath arguments = do
  (status, output, errors) <- run directory arguments
  certificateExists <- doesFileExist certificatePath
  unless (status /= ExitSuccess &&
          "LOOP BOUND UNKNOWN" `isInfixOf` (output ++ errors) &&
          not ("WCET=" `isInfixOf` output) && not certificateExists) $
    fail ("unfinished analysis did not fail closed for " ++ label ++ ": " ++ output ++ errors)

temporaryWorkspace :: IO FilePath
temporaryWorkspace = do
  base <- getTemporaryDirectory
  (path, handle) <- openBinaryTempFile base "wcetac-cli-tests"
  hClose handle
  removeFile path
  createDirectory path
  pure path
