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
import Analyzer.Certificate
import Analyzer.Serializer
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
        , ("arbiter", envelope {certificateTDM = not (certificateTDM envelope)})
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

memoryFixture :: String
memoryFixture = $(do
  let path = "benchmarks/proof-audit/loop-bound/memory5.s"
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
