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
import Data.Ratio ((%))
import Text.Read (readMaybe)
import System.Exit (exitFailure)
import System.Environment (lookupEnv)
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

data WCETAC = WCETAC { file :: FilePath,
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
         details ["To analyze the WCET of an assembler <file> (without extension) use [FILE]",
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
       line <- cmdArgs wcetav
       when (flowbudget line <= 0) (error "--flow-budget must be a positive integer")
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
