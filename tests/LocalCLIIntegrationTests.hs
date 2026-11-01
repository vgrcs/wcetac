{-# LANGUAGE TemplateHaskell #-}
module LocalCLIIntegrationTests (runLocalCLIIntegrationTests) where

import Control.Exception (bracket)
import Control.Monad (forM_, unless)
import Data.Array ((!),(//),assocs,bounds,elems)
import Data.Binary (encode)
import qualified Data.ByteString.Lazy as BS
import qualified Codec.Compression.GZip as GZip
import Data.List (isInfixOf)
import Data.Ratio ((%))
import qualified Data.Map.Strict as Map
import Data.Word (Word8, Word16)
import qualified Language.Haskell.TH.Syntax as TH
import System.Directory (createDirectory, doesFileExist, getTemporaryDirectory,
                         removeFile, removePathForcibly)
import System.Exit (ExitCode(..))
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import System.IO (hClose, openBinaryTempFile)
import System.Process (CreateProcess(..), proc, readCreateProcessWithExitCode)
import System.Timeout (timeout)

import Analyzer.Certificate (Cert(..))
import Analyzer.CountCertificate (CountWitness(..))
import Analyzer.LocalCertificate
import Analyzer.LRService
import Analyzer.Serializer
import Analyzer.TimingModel

directFixture :: String
directFixture = $(do
  let path = "benchmarks/proof-audit/loop-bound/direct5.s"
  TH.qAddDependentFile path
  contents <- TH.runIO (readFile path)
  TH.lift contents)

source :: [String] -> String
source body = unlines $
  ["\t.text","\t.align 2","\t.global main","\t.type main, %function","main:",
   "\tmov ip, sp","\tstmfd sp!, {fp, ip, lr, pc}","\tsub fp, ip, #4","\tsub sp, sp, #4"] ++
  map ('\t':) body ++ ["\tsub sp, fp, #12","\tldmfd sp, {fp, sp, pc}","\t.size main, .-main"]

nonterminatingFixture :: String
nonterminatingFixture = source ["mov r0, #1","cmp r0, #0",".Lagain:","bgt .Lagain"]

run :: FilePath -> [String] -> IO (ExitCode,String,String)
run directory arguments = do
  result <- timeout (60 * 1000000) $
    readCreateProcessWithExitCode
      (proc "wcetac" (arguments ++ ["+RTS","-M1024m","-RTS"])) {cwd = Just directory} ""
  maybe (fail ("local CLI process exceeded 60 seconds: " ++ show arguments)) pure result

check :: String -> Bool -> IO ()
check label condition = unless condition (fail ("local CLI regression: " ++ label))

reject :: FilePath -> String -> String -> [String] -> IO ()
reject directory label diagnostic arguments = do
  (status,output,errors) <- run directory arguments
  check (label ++ ": accepted or failed unexpectedly: " ++ output ++ errors)
    (status /= ExitSuccess && "CERTIFICATE VALIDATION: FAILED" `isInfixOf` output &&
     diagnostic `isInfixOf` (output ++ errors) &&
     not ("CERTIFICATE VALIDATION: OK" `isInfixOf` output))

unknown :: FilePath -> String -> [String] -> String -> String -> IO ()
unknown directory label base name diagnostic = do
  let path = directory </> (label ++ "-unknown.bin")
  (status,output,errors) <- run directory
    (base ++ ["--check","--certificate",path,name])
  exists <- doesFileExist path
  check (label ++ ": incomplete analysis produced a result: " ++ output ++ errors)
    (status /= ExitSuccess && diagnostic `isInfixOf` (output ++ errors) &&
     not ("WCET=" `isInfixOf` (output ++ errors)) &&
     not ("CERTIFICATE VALIDATION: OK" `isInfixOf` output) && not exists)

runLocalCLIIntegrationTests :: IO ()
runLocalCLIIntegrationTests = bracket temporaryWorkspace removePathForcibly $ \directory -> do
  writeFile (directory </> "direct5.s") directFixture
  let lrBase = ["--datadir",directory,"--one-pass"]
      fractionalFlags = ["--lr-latency","1/3","--lr-rate","2/3"]
      fractionalPath = directory </> "fractional-lr.bin"
  fractional <- either fail pure (mkLRContract (1 % 3) (2 % 3))
  sameRoundedDelay <- either fail pure (mkLRContract (1 % 2) (2 % 3))
  check "changed-contract witness does not retain the same rounded service" $
    fractional /= sameRoundedDelay &&
    lrBlockingDelay fractional == lrBlockingDelay sameRoundedDelay
  forM_ [("default-lr",[],defaultTimingModel),
         ("fractional-lr",fractionalFlags,LRService fractional)] $
    \(name,flags,expectedModel) -> do
      let path = directory </> (name ++ ".bin")
          options = lrBase ++ flags
      (status,output,errors) <- run directory
        (options ++ ["--certificate",path,"direct5"])
      check (name ++ " generation failed: " ++ output ++ errors)
        (status == ExitSuccess && "WCET=" `isInfixOf` output)
      packet <- readCertificateFile path >>= either fail pure
      check (name ++ " certificate has wrong service contract")
        (certificateService packet == expectedModel && not (certificateReduced packet))
      check (name ++ " certificate has no local evidence") $ case packet of
        LocalCertificateFile {} -> True
        _ -> False
      (accepted,acceptance,acceptanceErrors) <- run directory
        (options ++ ["--flow-budget","1","--verify",path,"direct5"])
      check (name ++ " independent local verification failed: " ++ acceptance ++ acceptanceErrors)
        (accepted == ExitSuccess &&
         "CERTIFICATE VALIDATION: OK (one-pass local obligations)" `isInfixOf` acceptance &&
         not ("reference replay" `isInfixOf` acceptance))
      formalKernel <- lookupEnv "WCETAC_FORMAL_KERNEL"
      case formalKernel of
        Nothing -> return ()
        Just _ -> do
          (formalStatus,formalOutput,formalErrors) <- run directory
            (options ++ ["--formal-components","--flow-budget","1","--verify",path,"direct5"])
          check (name ++ " extracted checking failed: " ++ formalOutput ++ formalErrors)
            (formalStatus == ExitSuccess &&
             "ROCQ COMPONENTS: count, control progress, count-to-flow, flow and LR parameters OK" `isInfixOf` formalOutput &&
             "machine-semantic instantiation remains open" `isInfixOf` formalOutput &&
             "ROCQ LOCAL WORK: COUNT_VISITS=" `isInfixOf` formalOutput &&
             "CERTIFICATE VALIDATION: OK (one-pass local obligations)" `isInfixOf` formalOutput)
          (generatedFormal,generatedOutput,generatedErrors) <- run directory
            (options ++ ["--formal-components","--certificate",directory </> (name ++ "-formal.bin"),"direct5"])
          check (name ++ " formal flag silently skipped checking: " ++ generatedOutput ++ generatedErrors)
            (generatedFormal == ExitSuccess &&
             "ROCQ COMPONENTS:" `isInfixOf` generatedOutput &&
             "CERTIFICATE VALIDATION: OK (one-pass local obligations)" `isInfixOf` generatedOutput)
  (equivalent,equivalentOutput,equivalentErrors) <- run directory
    (lrBase ++ ["--lr-latency","2/6","--lr-rate","4/6","--flow-budget","1",
                "--verify",fractionalPath,"direct5"])
  check ("equivalent rational parameter spellings differ: " ++ equivalentOutput ++ equivalentErrors)
    (equivalent == ExitSuccess &&
     "CERTIFICATE VALIDATION: OK (one-pass local obligations)" `isInfixOf` equivalentOutput)
  reject directory "same rounded service, different LR contract" "certificate service contract differs"
    (lrBase ++ ["--lr-latency","1/2","--lr-rate","2/3","--flow-budget","1",
                "--verify",fractionalPath,"direct5"])
  forM_ [("negative-latency",["--lr-latency=-1"]),
         ("zero-rate",["--lr-rate","0"]),
         ("negative-rate",["--lr-rate=-1/2"]),
         ("zero-denominator",["--lr-rate","1/0"]),
         ("malformed-fraction",["--lr-latency","1/2/3"])] $ \(label,flags) ->
    unknown directory label (lrBase ++ flags) "direct5" "TIMING UNKNOWN"
  let base = ["--datadir",directory,"--one-pass","--tdm"]
      original = directory </> "local-valid.bin"
      verify path = base ++ ["--flow-budget","1","--verify",path,"direct5"]
  (generated,output,errors) <- run directory (base ++ ["--certificate",original,"direct5"])
  check ("local generation failed: " ++ output ++ errors)
    (generated == ExitSuccess && "WCET=" `isInfixOf` output)
  envelope <- readCertificateFile original >>= either fail pure
  evidence <- case envelope of
    LocalCertificateFile {certificateLocal = local} -> pure local
    _ -> fail "--one-pass produced reference-replay evidence"
  check "local CLI did not bind the original CFG and TDM mode"
    (not (certificateReduced envelope) && certificateTDM envelope)
  let annotationCount = length (elems (localAnnotations evidence))
      obligationCount = sum (map length (elems (localCoverage evidence)))
  check "loop fixture did not require more than one producer visit" (annotationCount > 1)
  -- The same budget demonstrably prevents production below. Acceptance here
  -- therefore checks a separate consumer path, not an unnoticed producer replay.
  (accepted,acceptance,acceptanceErrors) <- run directory (verify original)
  check ("independent local checking with budget one failed: " ++ acceptance ++ acceptanceErrors)
    (accepted == ExitSuccess &&
     "CERTIFICATE VALIDATION: OK (one-pass local obligations)" `isInfixOf` acceptance &&
     "INVARIANT CLOSURE: OK; COUNT WITNESS: OK; TIMING CHARGES: OK; LP WITNESS: OK" `isInfixOf` acceptance &&
     ("checkedAnnotations = " ++ show annotationCount) `isInfixOf` acceptance &&
     ("checkedObligations = " ++ show obligationCount) `isInfixOf` acceptance &&
     not ("reference replay" `isInfixOf` acceptance))
  let checkedPath = directory </> "checked.bin"
  (checkedStatus,checkedOutput,checkedErrors) <- run directory
    (base ++ ["--check","--certificate",checkedPath,"direct5"])
  check ("--check did not use local verification: " ++ checkedOutput ++ checkedErrors)
    (checkedStatus == ExitSuccess &&
     "CERTIFICATE VALIDATION: OK (one-pass local obligations)" `isInfixOf` checkedOutput)

  (node,slot,arc) <- case
    [(i,k,a) | (i,row) <- assocs (localCoverage evidence), (k,Just a) <- zip [0..] row,
               arcCounter a /= Nothing, arcCharge a > 0] of
    x:_ -> pure x
    [] -> fail "local CLI fixture has no charged machine transition"
  let alterArc changed = evidence {localCoverage = localCoverage evidence //
        [(node,[if k == slot then changed else old |
                 (k,old) <- zip [0..] (localCoverage evidence ! node)])]}
      withLocal local = envelope {certificateLocal = local}
      payload = certificatePayload envelope
      counts = localCounts evidence
      upper = countUpperBounds counts
  (dimension,bound) <- case [(i,n) | (i,n) <- assocs upper, n > 0] of
    x:_ -> pure x
    [] -> fail "local CLI fixture has no positive traversal capacity"
  let mutations =
        [("coverage","feasible successor was omitted",withLocal (alterArc Nothing)),
         ("target","invalid coverage reference",withLocal (alterArc
           (Just arc {arcTarget = snd (bounds (localAnnotations evidence)) + 1}))),
         ("charge","understated timing charge",withLocal (alterArc
           (Just arc {arcCharge = arcCharge arc - 1}))),
         ("counter","node bound exceeds",withLocal evidence {localCounts = counts
           {countUpperBounds = upper // [(dimension,bound-1)]}}),
         ("dual","dual witness",envelope {certificatePayload = payload
           {dual = Map.map (const 0) (dual payload)}}),
         ("source","certificate source differs",envelope
           {certificateSource = certificateSource envelope ++ "\n"}),
         ("service","certificate service contract differs",envelope
           {certificateService = defaultTimingModel})]
  forM_ mutations $ \(name,diagnostic,packet) -> do
    check ("mutation had no effect: " ++ name) (not (sameEvidence envelope packet))
    let path = directory </> (name ++ ".bin")
    writeCertificateFile path packet
    reject directory name diagnostic (verify path)

  -- Recreate the actual preceding transport header, rather than merely
  -- relabeling current local evidence with a previous model string.
  let previousPath = directory </> "v13.bin"
      previous = BS.concat
        [encode ("WCETAC-CERT" :: String),encode (1 :: Word16),
         encode ("wcetac-reference-v13:cfg-continuations1:guard-projections1:alu-forms1:register-alias1:pc-operands1:occurrences1:control-boundary1:resource-sync1:source-calls1:frontier2:word-memory1:word-semantics1:registers1:pipeline2:transfer-time1:dynamic-flow1:blocking-time1:arm5:lru1024:l2=0:tdm2:slot1:lr=1,0.5" :: String),
         encode (certificateSource envelope),encode False,encode True,encode payload]
  BS.writeFile previousPath (GZip.compress previous)
  reject directory "v13 transport" "unsupported certificate format" (verify previousPath)

  -- The v14 wire layout is unchanged, but it predates domain admission.
  -- Regeneration is required even when its individual values happen to pass.
  let previousModelPath = directory </> "v14.bin"
      previousModel = BS.concat
        [encode ("WCETAC-CERT" :: String),encode (2 :: Word16),
         encode ("wcetac-v14:local-closure1:relative-clock1:counter-witness1:sparse-lp1:cfg-continuations1:guard-projections1:alu-forms1:register-alias1:pc-operands1:occurrences1:control-boundary1:resource-sync1:source-calls1:frontier2:word-memory1:word-semantics1:registers1:pipeline2:transfer-time1:dynamic-flow1:blocking-time1:arm5:lru1024:l2=0:tdm2:slot1:lr=1,0.5" :: String),
         encode (1 :: Word8),encode (certificateSource envelope),
         encode False,encode True,encode payload,encode evidence]
  BS.writeFile previousModelPath (GZip.compress previousModel)
  reject directory "v14 model" "certificate timing model does not match" (verify previousModelPath)

  let v15Path = directory </> "v15.bin"
      v15 = BS.concat
        [encode ("WCETAC-CERT" :: String),encode (2 :: Word16),
         encode ("wcetac-v15:domain-admission1:local-closure1:relative-clock1:counter-witness1:sparse-lp1:cfg-continuations1:guard-projections1:alu-forms1:register-alias1:pc-operands1:occurrences1:control-boundary1:resource-sync1:source-calls1:frontier2:word-memory1:word-semantics1:registers1:pipeline2:transfer-time1:dynamic-flow1:blocking-time1:arm5:lru1024:l2=0:tdm2:slot1:lr=1,0.5" :: String),
         encode (1 :: Word8),encode (certificateSource envelope),
         encode False,encode True,encode payload,encode evidence]
  BS.writeFile v15Path (GZip.compress v15)
  reject directory "v15 model" "certificate timing model does not match" (verify v15Path)

  let v16Path = directory </> "v16.bin"
      v16 = BS.concat
        [encode ("WCETAC-CERT" :: String),encode (2 :: Word16),
         encode ("wcetac-v16:initialization1:instruction-effects1:domain-admission1:local-closure1:relative-clock1:counter-witness1:sparse-lp1:cfg-continuations1:guard-projections1:alu-forms1:register-alias1:pc-operands1:occurrences1:control-boundary1:resource-sync1:source-calls1:frontier2:word-memory1:word-semantics1:registers1:pipeline2:transfer-time1:dynamic-flow1:blocking-time1:arm5:lru1024:l2=0:tdm2:slot1:lr=1,0.5" :: String),
         encode (1 :: Word8),encode (certificateSource envelope),
         encode False,encode True,encode payload,encode evidence]
  BS.writeFile v16Path (GZip.compress v16)
  reject directory "v16 source model" "certificate timing model does not match" (verify v16Path)

  -- v17 can have fetched a control target before its PC was retired. Its
  -- cache/timing evidence must be regenerated under the control-fetch rule.
  let v17Path = directory </> "v17.bin"
      v17 = BS.concat
        [encode ("WCETAC-CERT" :: String),encode (2 :: Word16),
         encode ("wcetac-v17:source-correspondence1:initialization1:instruction-effects1:domain-admission1:local-closure1:relative-clock1:counter-witness1:sparse-lp1:cfg-continuations1:guard-projections1:alu-forms1:register-alias1:pc-operands1:occurrences1:control-boundary1:resource-sync1:source-calls1:frontier2:word-memory1:word-semantics1:registers1:pipeline2:transfer-time1:dynamic-flow1:blocking-time1:arm5:lru1024:l2=0:tdm2:slot1:lr=1,0.5" :: String),
         encode (1 :: Word8),encode (certificateSource envelope),
         encode False,encode True,encode payload,encode evidence]
  BS.writeFile v17Path (GZip.compress v17)
  reject directory "v17 control-fetch model" "certificate timing model does not match" (verify v17Path)

  -- v20 has the old boolean arbiter field and even-only normalization. The
  -- model header must fail before its service payload is interpreted as v21.
  let v20Path = directory </> "v20.bin"
      v20 = BS.concat
        [encode ("WCETAC-CERT" :: String),encode (2 :: Word16),
         encode ("wcetac-v20:must-cache2:coordinated-fetch1:control-fetch1:source-correspondence1:initialization1:instruction-effects1:domain-admission1:local-closure1:relative-clock1:counter-witness1:sparse-lp1:cfg-continuations1:guard-projections1:alu-forms1:register-alias1:pc-operands1:occurrences1:control-boundary1:resource-sync1:source-calls1:frontier2:word-memory1:word-semantics1:registers1:pipeline2:transfer-time1:dynamic-flow1:blocking-time1:arm5:lru1024:l2=0:tdm2:slot1:lr=1,0.5" :: String),
         encode (1 :: Word8),encode (certificateSource envelope),
         encode False,encode True,encode payload,encode evidence]
  BS.writeFile v20Path (GZip.compress v20)
  reject directory "v20 LR model" "certificate timing model does not match" (verify v20Path)

  writeFile (directory </> "missing-library.s") (source ["bl __divsi3"])
  writeFile (directory </> "nonterminating.s") nonterminatingFixture
  unknown directory "missing-library" base "missing-library" "CONTROL FLOW UNKNOWN"
  unknown directory "nonterminating" (base ++ ["--flow-budget","200"])
    "nonterminating" "UNKNOWN"
  unknown directory "producer-budget" (base ++ ["--flow-budget","1"])
    "direct5" "producer fixed-point budget exhausted"
  putStrLn "one-pass CLI integration tests passed"

temporaryWorkspace :: IO FilePath
temporaryWorkspace = do
  parent <- getTemporaryDirectory
  (directory,handle) <- openBinaryTempFile parent "wcetac-local-cli"
  hClose handle
  removeFile directory
  createDirectory directory
  pure directory
