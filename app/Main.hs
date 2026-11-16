{-# LANGUAGE DeriveDataTypeable #-}
-----------------------------------------------------------------------------
--
-- Module      :  Main
-- Copyright   :
-- License     :  AllRightsReserved
--
-- Maintainer  :  Vitor Rodrigues
-- Stability   :  prototype
-- Portability :
--
-- |
--
-----------------------------------------------------------------------------

module Main (
    main
) where


-----------------------------------------------------------------------------
-- Standard libraries.
-----------------------------------------------------------------------------

import Data.List
import Data.Maybe
import Data.Word
import Data.Bits
import System.Console.CmdArgs
import Control.Monad
import Data.IORef
import Data.Ratio ((%), numerator, denominator)
import Text.Read (readMaybe)
import System.Exit (exitFailure)
import System.Environment (lookupEnv, getArgs)
import System.Directory (findExecutable)
import System.FilePath ((</>), takeDirectory)
import System.IO (BufferMode(LineBuffering), hSetBuffering, stdout)

-----------------------------------------------------------------------------
-- Local libraries.
-----------------------------------------------------------------------------
import Arm.Instruction
import Arm.Pipeline
import Arm.Format
import Arm.BinaryNumber
import Analyzer.Semantics
import Analyzer.Label hiding (shift)
import Analyzer.PipelineModel
import Analyzer.ARM5StagePipeline
import Analyzer.Interpreter
import Analyzer.Analysis
import Analyzer.ACC
import Analyzer.Channel
import Analyzer.Analysis
import Analyzer.ValueAbstraction
import Analyzer.Serializer
import Analyzer.Frontier (defaultFlowBudget)
import Analyzer.LRService
import Analyzer.TimingModel
import Analyzer.CollectingKernel

data WCETAC = WCETAC { file :: FilePath,
                       profile :: String,
                       modelfile :: FilePath,
                       countsites :: String,
                       glpkbridge :: FilePath,
                       graph :: FilePath,
                       datadir :: FilePath,
                       tdm :: Bool,
                       lr :: Bool,
                       lrlatency :: String,
                       lrrate :: String,
                       analyze :: Bool,
                       check :: Bool,
                       certificate :: FilePath,
                       verifyfile :: FilePath,
                       flowbudget :: Int,
                       onepass :: Bool,
                       formalcomponents :: Bool,
                       noreduce :: Bool }
              deriving (Data,Typeable,Show,Eq)


wcetav = WCETAC {
         graph = "dependency.graphml" &= typFile &= help "export graph to <file>",
         file = def &= args &= typFile,
         profile = "reference" &= typ "PROFILE" &= help "reference, collecting-numeric (typed), collecting-assembly (verified numeric assembly), or cfg-register/cfg-memory/cfg-assembly/cfg-memory-assembly (optional -lr suffix)",
         modelfile = "" &= name "model-file" &= typFile &= help "independent model input for a verified collecting profile",
         countsites = "all" &= name "count-sites" &= typ "all|PC,..." &= help "CFG producer count sites (default all instructions); independent of invariant convergence",
         glpkbridge = "" &= name "glpk-bridge" &= typFile &= help "CFG producer GLPK bridge (or WCETAC_GLPK_BRIDGE); never used by --verify",
         datadir = "../share/wcetac-1.0.0/" &= name "d" &= typDir &= help "benchmarks location <datadir>/",
         tdm = def  &= help "use the optional two-slot TDM comparator",
         lr = True &= help "use the LR-rate server abstraction",
         lrlatency = "1" &= name "lr-latency" &= typ "N/D" &= help "LR latency in cycles (exact integer or fraction, default 1)",
         lrrate = "1/2" &= name "lr-rate" &= typ "N/D" &= help "LR service units per cycle (exact positive integer or fraction, default 1/2)",
         analyze = True  &= help "run the WCET analyzer",
         certificate = "certificate.bin" &= typFile &= help "write the complete certificate to <file>",
         verifyfile = "" &= name "verify" &= typFile &= help "validate an existing certificate without running the supplier",
         flowbudget = defaultFlowBudget &= name "flow-budget" &= typ "N" &= help "maximum producer annotations (one-pass) or reference flow transitions; exhaustion returns unknown",
         onepass = False &= name "one-pass" &= help "generate/check full original-CFG invariants and separate count/timing evidence without reference replay",
         formalcomponents = False &= name "formal-components" &= help "also run extracted Rocq count/progress/flow checks; implies one-pass, not full machine verification",
         noreduce = False &= help "don't apply the sequential recursive transformations",
         check = False &= name "c" &= help "generate, reload, and validate the selected certificate kind" } &=
         verbosity &=
         help "WCET Static Analyzer/Checker" &=
         summary "WCETAC v1.0.0, Vitor Rodrigues" &=
         details ["CFG profiles use an independent --model-file; append -lr for fetch-only LR service. --verify invokes only the extracted consumer",
                  "--profile collecting-numeric requires a full typed program path and --model-file; generation always validates its format-3 certificate",
                  "The collecting profile invokes wcetac-collecting-checker (WCETAC_COLLECTING_KERNEL) and wcetac-collecting-producer (WCETAC_COLLECTING_PRODUCER)",
                  "--profile collecting-assembly requires a full source path and profile-2 --model-file; parsing and loading occur inside the verified consumer",
                  "The assembly profile invokes wcetac-assembly-checker (WCETAC_ASSEMBLY_KERNEL) and wcetac-assembly-producer (WCETAC_ASSEMBLY_PRODUCER)",
                  "To analyze the WCET of an assembler <file> (without extension) use [FILE]",
                  "To generate and check the WCET estimate use --check or -c",
                  "To independently check an existing certificate use --verify certificate.bin; use the same service contract and --noreduce mode as generation",
                  "--one-pass uses local invariant closure, separate count evidence and exact sparse LP checking on the original CFG",
                  "--formal-components also invokes wcetac-proof-components (or WCETAC_FORMAL_KERNEL); machine-semantic mechanization remains open",
                  "Without --one-pass, validation uses development reference replay; neither mode establishes unproved machine-model premises",
                  "Use --flow-budget N to limit generation and reference replay; the local consumer does not use this convergence budget",
                  "To use the TDM arbiter instead of the default LR-server use --tdm or -t",
                  "The default data location '../share/wcetac-1.0.0/' can be changed using --datadir or -d",
                  "",
                  "Example of how to 'analyze' and 'check' the WCET of the assembler file 'benchmark.s': " ++
                  "'cd ~/.cabal/bin'" ++ " and then invoke " ++ "'./wcetac --check benchmark'" ]


main = do
       hSetBuffering stdout LineBuffering
       rawArguments <- getArgs
       line <- cmdArgs wcetav
       when (flowbudget line <= 0) (error "--flow-budget must be a positive integer")
       case lookup (profile line) cfgProfiles of
         Just selected -> runCfgProfile selected rawArguments line
         Nothing -> case profile line of
          "collecting-numeric" -> runCollectingProfile rawArguments line
          "collecting-assembly" -> runCollectingProfile rawArguments line
          "reference" -> runReferenceProfile line
          other -> profileFailure ("unknown profile: " ++ other)

runCollectingProfile rawArguments line = do
       unless (countsites line == "all" && null (glpkbridge line)) $
         profileFailure "--count-sites and --glpk-bridge require a CFG profile"
       let assemblyProfile = profile line == "collecting-assembly"
           marker = if assemblyProfile then "collecting-assembly-local-v1" else "collecting-numeric-local-v1"
           consumerName = if assemblyProfile then "wcetac-assembly-checker" else "wcetac-collecting-checker"
           consumerEnv = if assemblyProfile then "WCETAC_ASSEMBLY_KERNEL" else "WCETAC_COLLECTING_KERNEL"
           producerName = if assemblyProfile then "wcetac-assembly-producer" else "wcetac-collecting-producer"
           producerEnv = if assemblyProfile then "WCETAC_ASSEMBLY_PRODUCER" else "WCETAC_COLLECTING_PRODUCER"
           checkEvidence = if assemblyProfile then checkAssemblyCertificate else checkCollectingCertificate
       rejectReferenceOptions rawArguments line
       when (null (file line)) $ profileFailure
         (profile line ++ if assemblyProfile then " requires the full assembly source path" else " requires the full typed program file path")
       when (null (modelfile line)) $ profileFailure
         (profile line ++ " requires an independent --model-file")
       consumer <- fromMaybe consumerName <$> lookupEnv consumerEnv
       let evidence = if null (verifyfile line) then certificate line else verifyfile line
       when (null (verifyfile line)) $ do
         producer <- fromMaybe producerName <$> lookupEnv producerEnv
         generated <- generateCollectingCertificate producer (file line) (modelfile line)
           evidence (flowbudget line)
         case generated of
           Left reason -> do
             putStrLn ("CERTIFICATE GENERATION: UNKNOWN: " ++ reason)
             exitFailure
           Right () -> return ()
       result <- checkEvidence consumer (file line) (modelfile line) evidence
       case result of
         CollectingKernelAccepted bound rows -> do
           mapM_ putStrLn rows
           putStrLn ("CERTIFICATE VALIDATION: OK (verified " ++ marker ++ "; bound " ++
             show (numerator bound) ++ "/" ++ show (denominator bound) ++ ")")
         CollectingKernelInvalid reason -> do
           putStrLn ("CERTIFICATE VALIDATION: INVALID EVIDENCE: " ++ reason)
           exitFailure
         CollectingKernelUnknown reason -> do
           putStrLn ("CERTIFICATE VALIDATION: UNKNOWN: " ++ reason)
           exitFailure

rejectReferenceOptions rawArguments line = do
       let optionName = takeWhile (/= '=')
           incompatible = ["--tdm", "-t", "--lr", "--lr-latency", "--lrlatency",
                           "--lr-rate", "--lrrate", "--one-pass", "--onepass", "-o",
                           "--formal-components", "--formalcomponents", "--noreduce", "-n"]
           forbidden argument = let name = optionName argument in
             name `elem` incompatible ||
             ("--" `isPrefixOf` name && length name > 2 && any (name `isPrefixOf`) incompatible)
           supplied = filter forbidden rawArguments
       unless (null supplied) $ profileFailure
         ("these options belong to the reference profile: " ++ unwords supplied)
       when (tdm line || onepass line || formalcomponents line || noreduce line ||
             not (lr line) || lrlatency line /= "1" || lrrate line /= "1/2") $
         profileFailure ("reference-profile timing or analysis flags cannot select " ++ profile line ++ " semantics")

runCfgProfile selected rawArguments line = do
       rejectReferenceOptions rawArguments line
       when (flowbudget line /= defaultFlowBudget) $ profileFailure
         "--flow-budget applies to reference/legacy collecting production, not the CFG profiles"
       when (null (file line)) $ profileFailure (profile line ++ " requires an independent program/source file")
       when (null (modelfile line)) $ profileFailure (profile line ++ " requires an independent --model-file")
       consumer <- fromMaybe (cfgKernelName selected) <$> lookupEnv (cfgKernelEnv selected)
       let evidence = if null (verifyfile line) then certificate line else verifyfile line
       when (null (verifyfile line)) $ do
         when (null (countsites line)) $ profileFailure "--count-sites must be all or a comma-separated list of instruction addresses"
         producer <- fromMaybe (cfgProducerName selected) <$> lookupEnv (cfgProducerEnv selected)
         located <- fromMaybe producer <$> findExecutable producer
         configuredBridge <- lookupEnv "WCETAC_GLPK_BRIDGE"
         let bridge = if null (glpkbridge line)
               then fromMaybe (takeDirectory located </> "cfg_glpk.py") configuredBridge
               else glpkbridge line
         generated <- generateCfgCertificate selected producer (file line) (modelfile line)
           (countsites line) evidence bridge
         case generated of
           Left reason -> putStrLn ("CERTIFICATE GENERATION: UNKNOWN: " ++ reason) >> exitFailure
           Right () -> return ()
       result <- checkCfgCertificate selected consumer (file line) (modelfile line) evidence
       case result of
         CollectingKernelAccepted bound rows -> do
           mapM_ putStrLn rows
           putStrLn ("CERTIFICATE VALIDATION: OK (verified " ++ cfgMarker selected ++ "; bound " ++
             show (numerator bound) ++ "/" ++ show (denominator bound) ++ ")")
         CollectingKernelInvalid reason -> putStrLn ("CERTIFICATE VALIDATION: INVALID EVIDENCE: " ++ reason) >> exitFailure
         CollectingKernelUnknown reason -> putStrLn ("CERTIFICATE VALIDATION: UNKNOWN: " ++ reason) >> exitFailure

profileFailure message = do
       putStrLn ("PROFILE ERROR: " ++ message)
       exitFailure

runReferenceProfile line = do
       unless (countsites line == "all" && null (glpkbridge line)) $
         profileFailure "--count-sites and --glpk-bridge require a CFG profile"
       unless (null (modelfile line)) $
         profileFailure "--model-file requires --profile selecting a verified consumer"
       when (file line == "") (error $ "missing benchmark name (without .s extension)\n" ++
                                       "use 'wcetac <benchmark> --datadir <directory>'" )
       let directory = datadir line
           separator = if null directory || last directory == '/' then "" else "/"
           path = directory ++ separator ++ file line
       putStrLn $ "\nREADING ASSEMBLER " ++ path ++ ".s\n"
       verbosity <- isLoud

       contract <- either (ioError . userError . ("TIMING UNKNOWN: " ++)) return $ do
         theta <- exactParameter (lrlatency line)
         rho <- exactParameter (lrrate line)
         mkLRContract theta rho
       writeIORef lrServerOff (tdm line)
       writeIORef lrServiceContract contract
       model <- configuredTimingModel
       when (not (tdm line)) $ putStrLn
         ("USING THE LR-SERVER ABSTRACTION: " ++ show contract ++ "; unit blocking fetch requests")

       let localMode = onepass line || formalcomponents line
           rmode = if (noreduce line || localMode) then NotReduced else Reduced
       formalExecutable <- if formalcomponents line
         then Just . fromMaybe "wcetac-proof-components" <$> lookupEnv "WCETAC_FORMAL_KERNEL"
         else return Nothing

       if not (null (verifyfile line))
         then do
           source <- readFile (path ++ ".s")
           validateFile formalExecutable (flowbudget line) source (verifyfile line) rmode model verbosity
         else do
           source <- timeStamp verbosity "GENERATION TIME SUPPLIER=" $
             if localMode
               then fst <$> senderLocalToWithLimit (flowbudget line) (certificate line) path verbosity
               else fst <$> senderToWithLimit (flowbudget line) (certificate line) path rmode verbosity
           when (check line || formalcomponents line) $
             validateFile formalExecutable (flowbudget line) source (certificate line) rmode model verbosity
       putStrLn ""

-- Parsing never passes through Double: these are independently supplied
-- semantic premises, not parameters recovered from the certificate.
exactParameter :: String -> Either String Rational
exactParameter text = case break (== '/') text of
  (n,"") -> maybe invalid (Right . fromInteger) (readMaybe n :: Maybe Integer)
  (n,'/':d) -> case (readMaybe n,readMaybe d) of
    (Just numerator,Just denominator) | denominator > 0 -> Right (numerator % denominator)
    _ -> invalid
  _ -> invalid
  where invalid = Left "LR parameters require an integer or a fraction with positive denominator"

validateFile formalExecutable limit source certificatePath mode model verbosity = do
  decoded <- readCertificateFile certificatePath
  case decoded of
    Left message -> rejected message
    Right envelope
      | certificateSource envelope /= source -> rejected "certificate source differs from the assembler input"
      | certificateReduced envelope /= (mode == Reduced) -> rejected "certificate reduction mode differs from the requested mode"
      | certificateService envelope /= model -> rejected "certificate service contract differs from the requested model"
      | LocalCertificateFile {} <- envelope -> do
          result <- receiverLocalWithFormal formalExecutable source envelope verbosity
          case result of
            Left message -> rejected message
            Right stats -> do
              putStrLn ("LOCAL CHECK WORK: " ++ show stats)
              putStrLn "CERTIFICATE VALIDATION: OK (one-pass local obligations)"
      | isJust formalExecutable -> rejected "formal component checks require a local one-pass certificate"
      | otherwise -> do
          valid <- timeStamp verbosity "REFERENCE VALIDATION TIME=" $
                     receiverWithLimit limit source (certificatePayload envelope) mode verbosity
          if valid
            then putStrLn "CERTIFICATE VALIDATION: OK (reference replay)"
            else rejected "reference validation failed"
  where
    rejected message = do
      putStrLn ("CERTIFICATE VALIDATION: FAILED: " ++ message)
      exitFailure
