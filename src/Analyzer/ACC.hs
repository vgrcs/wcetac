
-----------------------------------------------------------------------------
--
-- Module      :  Analyzer.ACC
-- Copyright   :  None
-- License     :  BSD3
--
-- Maintainer  :  Vitor Rodrigues
-- Stability   :
-- Portability :
--
-- |
--
-----------------------------------------------------------------------------
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE NamedFieldPuns #-}
module Analyzer.ACC ( timeStamp, receiver, receiverWithLimit, sender, senderTo,
                      senderLocalToWithLimit, receiverLocal, receiverLocalWithFormal,
                      senderToWithLimit, defensive

) where


-----------------------------------------------------------------------------
-- Standard libraries.
-----------------------------------------------------------------------------
import qualified Data.Map as Map
import qualified Data.Vec as Vec
import Data.List
import Data.Word
import Text.Printf
import Control.Exception
import System.CPUTime
import System.Process (system)
import qualified Data.Binary as Binary
import qualified Data.ByteString.Lazy as ByteString
import qualified Codec.Compression.GZip as GZip
import System.IO.Unsafe
import Control.Monad
import Data.IORef (readIORef)

-----------------------------------------------------------------------------
-- Local libraries.
-----------------------------------------------------------------------------
import Arm.CPU
import Arm.Pipeline
import Arm.Instruction
import Analyzer.Certificate
import Analyzer.Analysis
import Analyzer.Frontier (defaultFlowBudget)
import Analyzer.Semantics
import Analyzer.ILP
import Analyzer.TimingLP (calculationTimed)
import Analyzer.Lattice
import Analyzer.Label
import Analyzer.PipelineModel
import Analyzer.ARM5StagePipeline
import Analyzer.Serializer
import Analyzer.OnePass
import Analyzer.LocalCertificate
import qualified Analyzer.LPChecker as LocalLP
import Analyzer.CountCertificate (countUpperBounds)
import Analyzer.FlowCertificate (checkFlowCertificate)
import Analyzer.FormalKernel (checkFormalComponents)
import Analyzer.Interpreter
import Analyzer.LPModel
import AMPL.AMPL hiding (var)
import ParserC


process
  :: (Cost t, Show t, Ord t, Binary.Binary t, Ord (Coord t), Show (Node (CPU t)), Show (Core t)) =>
     Maybe (Cert (CPU t))
     -> FilePath
     -> ReductionMode
     -> Bool
     -> IO (Relations t, Relations t, Relations t, Cert (CPU t))

process = processWithLimit defaultFlowBudget

processWithLimit
  :: (Cost t, Show t, Ord t, Binary.Binary t, Ord (Coord t), Show (Node (CPU t)), Show (Core t)) =>
     Int
     -> Maybe (Cert (CPU t))
     -> FilePath
     -> ReductionMode
     -> Bool
     -> IO (Relations t, Relations t, Relations t, Cert (CPU t))

processWithLimit limit cert fname mode verbosity
  = do str <- readFile fname

       (r, linear, rel, acc, original, edges, timing) <- timeStamp verbosity "FIXPOINT SOLVER= " $
                                                 analysisWithTimingLimit limit str cert mode

       wcets <- timeStamp verbosity "LP SOLVER= " $
                calculationTimed edges timing Supplier Nothing

       let (_,wcet, primal, dual) = head wcets

       putStrLn ("WCET= " ++ show (head $ map (\(_,w,_,_) -> w) wcets))

       let cert = Cert { invariants = acc, iterations = original,
                         timingEvidence = timing,
                         edgeCount = edges, wcet = wcet, primal = primal, dual = dual }

       --okay <- tic "MODEL" $  return $
       --                       verifyModel rel acc_ edges' (wcet, primal, dual)
       --putStrLn $ "OKAY? " ++ show okay

       --let wcet1 = solveModelVars rel acc_ edges'
       --putStrLn $ "MODEL =>" ++ (show wcet1)

       return (r, linear, rel, cert)


receiver
  :: String
  -> Cert (CPU WCET)
  -> ReductionMode
  -> Bool
  -> IO Bool

receiver = receiverWithLimit defaultFlowBudget

-- | A separate supplier path: collecting fixed point, independent affine
-- counter witness, sparse optimization. No reference unfolding is performed.
senderLocalToWithLimit :: Int -> FilePath -> String -> Bool -> IO (String, CertificateFile)
senderLocalToWithLimit limit certificatePath fileName verbosity = do
  source <- readFile (fileName ++ ".s")
  evidence <- timeStamp verbosity "COLLECTING FIXPOINT= " $
    produceLocalCertificate limit source
  semantic <- checkLocalCertificate source evidence
  (capacities,timing,_) <- either (ioError . userError) return semantic
  results <- calculationTimed capacities timing Supplier Nothing
  (bound,p,d) <- case results of
    [(True,w,p,d)] -> return (w,p,d)
    _ -> ioError (userError "LOCAL CERTIFICATE UNKNOWN: supplier did not certify its LP")
  model <- configuredTimingModel
  let payload = Cert { invariants = Map.empty, iterations = capacities,
        edgeCount = capacities, timingEvidence = timing, wcet = bound, primal = p, dual = d }
      envelope = LocalCertificateFile source False model payload evidence
  writeCertificateFile certificatePath envelope
  putStrLn ("WCET= " ++ show bound)
  return (source,envelope)

-- | Per-component validation. The consumer calls no fixed-point/count producer
-- and no optimizer. Compatibility maps in the envelope must agree with the
-- independently checked local certificate; they are not trusted inputs.
receiverLocal :: String -> CertificateFile -> Bool -> IO (Either String LocalCheckStats)
receiverLocal = receiverLocalWithFormal Nothing

receiverLocalWithFormal :: Maybe FilePath -> String -> CertificateFile -> Bool
                       -> IO (Either String LocalCheckStats)
receiverLocalWithFormal formalExecutable source envelope verbosity = catch validate failed
  where
    failed :: SomeException -> IO (Either String LocalCheckStats)
    failed err = return (Left (displayException err))
    validate = case envelope of
      CertificateFile {} -> return (Left "reference evidence requires reference replay")
      LocalCertificateFile {certificateLocal = evidence, certificatePayload = payload} -> do
        model <- configuredTimingModel
        unless (certificateSource envelope == source && not (certificateReduced envelope) &&
                certificateService envelope == model) $
          ioError (userError "certificate source, graph or service contract differs from the requested model")
        result <- timeStamp verbosity "LOCAL INVARIANT/COUNT/TIMING CHECK= " $
          checkLocalCertificateWithGraph source evidence
        case result of
          Left message -> return (Left message)
          Right (graph,capacities,timing,stats) -> do
            unless (Map.null (invariants payload) &&
                    sameEvidence capacities (iterations payload) &&
                    sameEvidence capacities (edgeCount payload) &&
                    sameEvidence timing (timingEvidence payload)) $
              ioError (userError "certificate summary differs from checked local evidence")
            case checkFlowCertificate (timingEntry timing) (localCountEdges evidence)
                   (countUpperBounds (localCounts evidence)) (localCostVector evidence)
                   (localFlowLayout evidence) (wcet payload,primal payload,dual payload) of
              Left message -> return (Left message)
              Right work -> do
                case formalExecutable of
                  Nothing -> return ()
                  Just executable -> do
                    formal <- checkFormalComponents executable model graph evidence
                      (wcet payload,primal payload,dual payload)
                    either (ioError . userError) return formal
                    putStrLn "ROCQ COMPONENTS: count, control progress, count-to-flow, flow and LR parameters OK; machine-semantic instantiation remains open"
                putStrLn "INVARIANT CLOSURE: OK; COUNT WITNESS: OK; TIMING CHARGES: OK; LP WITNESS: OK"
                return (Right stats {checkedLPEntries = fromInteger (LocalLP.checkedCoefficients work)})

receiverWithLimit
  :: Int
  -> String
  -> Cert (CPU WCET)
  -> ReductionMode
  -> Bool
  -> IO Bool

receiverWithLimit limit str cert@Cert { wcet = w, primal = p, dual = d } mode verbosity
  = catch checkReplay rejected
  where
    -- Reference validation deliberately recomputes the abstract evidence from
    -- the source. The historical one-pass checker relies on coarse equality and
    -- skips loop subgraphs; its published checking-time claim does not apply to
    -- this recovery mode. No LP optimization is performed by the consumer.
    checkReplay = do
      putStrLn "REFERENCE REPLAY VALIDATION (recomputes abstract evidence)"
      (_, _, _, acc, original, edges, timing) <- timeStamp verbosity "REFERENCE ANALYSIS= " $
                                           analysisWithTimingLimit limit str Nothing mode
      let supplied = (invariants cert, iterations cert, edgeCount cert, timingEvidence cert)
          regenerated = (acc, original, edges, timing)
      if not (sameEvidence supplied regenerated)
        then do
          putStrLn "CERTIFICATE REJECTED: invariant, flow or timing evidence differs from source analysis"
          return False
        else do
          results <- timeStamp verbosity "LP CERTIFICATE CHECK= " $
                       calculationTimed edges timing Consumer (Just (w, p, d))
          return (not (null results) && all (\(valid, _, _, _) -> valid) results)
    rejected :: SomeException -> IO Bool
    rejected err = do
      putStrLn ("CERTIFICATE REJECTED: " ++ displayException err)
      return False

defensive
  :: String -> ReductionMode -> Maybe (Cert (CPU WCET))
  -> IO (String, Cert (CPU WCET))

defensive fileName rmode boot
  = do
    let sourceFile = fileName ++ ".c"
        machineFile =  fileName ++ ".s"

    exit_s <- system (" arm-gp2x-linux-gcc -O0 -S  -o" ++ show machineFile ++ " " ++ sourceFile)
    exit_o <- system (" arm-gp2x-linux-gcc -O0 -gdwarf-2 -lpthread -lrt -o " ++ fileName ++ " " ++ sourceFile)
    exit_d <- system ("dwarfdump " ++ fileName ++ " > dwarf")
    (r, linear, rel, cert) <- process boot machineFile rmode True

    str <- readFile (fileName ++ ".s")

    {-dwarf <- readFile "dwarf"
    str <- readFile (fileName ++ ".s")
    (table, invs) <- processDwarf sourceFile dwarf cert
    let program = \b -> return invs

    (c:cmnts) <- comments (fileName ++ ".c")
    let comment = commentTextWithoutMarks c
        pre = derive []
        post = derive $ parse (Contract (runWhile comment)) []
        check = fork_ *** (pre /// (program *** post)) *** verify
    print  =<< check env-}
    acc str cert rmode

acc str cert Reduced
  = do
    saveCertificate "certificate.bin" str Reduced True cert
    return (str, cert)


acc str cert NotReduced
  = do
    saveCertificate "certificate.bin" str NotReduced True cert
    return (str, cert)


sender :: String -> ReductionMode -> Bool -> IO (String, Cert (CPU WCET))
sender = senderTo "certificate.bin"

senderTo :: FilePath -> String -> ReductionMode -> Bool -> IO (String, Cert (CPU WCET))
senderTo = senderToWithLimit defaultFlowBudget

senderToWithLimit :: Int -> FilePath -> String -> ReductionMode -> Bool -> IO (String, Cert (CPU WCET))
senderToWithLimit limit certificatePath fileName rmode verbose
   =  do  let sourceFile = fileName ++ ".c"
              machineFile =  fileName ++ ".s"
              outputFile = fileName ++ "_out.c"
          --exit_s <- system (" arm-gp2x-linux-gcc -O0 -S  -o" ++ show machineFile ++ " " ++ sourceFile)
          --exit_o <- system (" arm-gp2x-linux-gcc -O0 -gdwarf-2 -lpthread -lrt -o " ++ fileName ++
          --                  " " ++ sourceFile)
          --exit_d <- system ("dwarfdump " ++ fileName ++ " > dwarf")
          --dwarf <- readFile "dwarf"

          --putStrLn (show (exit_s, exit_o, exit_d))

          (r, linear, rel, cert) <- processWithLimit limit Nothing machineFile rmode verbose
          str <- readFile machineFile
          --putStrLn "Processing DWARF"
          --(table, vars) <- processDwarf sourceFile dwarf cert
          --putStrLn "Processing Contract"
          --dbc sourceFile vars
          --backannotation fileName cert table rel

          -- Preserve complete semantic state. The legacy lossy certificate
          -- reduction below is not suitable for independent replay validation.
          saveCertificate certificatePath str rmode verbose cert
          return (str, cert)


removePointAfterReduce r rel
 = let toPoints r = ((ppoint . source) r):((ppoint . sink) r):[]
       r'   = nub $ concat $ map toPoints r
       rel' = nub $ concat $ map toPoints rel
   in foldl (flip delete) r' rel'

chaoticTransf :: (Cost t, Show t, Ord t, Binary.Binary t) =>
                 [Rel (St (CPU a))] -> [Rel (St (CPU a))] ->
                 (Cert (CPU t)) -> ReductionMode -> IO (Cert (CPU t))

chaoticTransf r rel cert@Cert { invariants } rmode
 = do
   let remove = removePointAfterReduce r rel
   let keepPipeline at node
        = let cpu = value node
              cpu' = case elem at remove of
                          True -> BottomCPU
                          False -> let (parent, ac) = active cpu
                                       main = multi cpu Map.! ac
                                       dones = filter done (pipeline main)
                                       core' = case rmode of
                                                    Reduced -> main { pipeline = nub $ map (removeStubs False) dones }
                                                    NotReduced -> main
                                       multi' = Map.insert ac core' (multi cpu)
                                   in cpu { multi = multi' }

              done p@PState { coords = Coord c }
                = let  f t@AbsTaskState { task = Done st } = True
                       f _ = False
                  in or $ Vec.toList $ Vec.map f c

          in  node { value = cpu', stableFixpoint = False,
                          stableValue = [], insideLoop = No,
                          contexts = []}

       acc = Map.filterWithKey (\at c -> value c /= BottomCPU) $
             Map.mapWithKey keepPipeline invariants

   return (cert { invariants = acc} )


saveCertificate path source mode verbose cert = do
  model <- configuredTimingModel
  let envelope = CertificateFile source (mode == Reduced) model cert
  writeCertificateFile path envelope
  when verbose $ do
    bytes <- ByteString.readFile path
    putStrLn ("COMPLETE CERTIFICATE SIZE= " ++ show (ByteString.length bytes) ++ " bytes")


timeStamp :: Bool -> String -> IO t -> IO t
timeStamp verbosity str a = do
    start <- getCPUTime
    v <- a
    end   <- getCPUTime
    let diff = (fromIntegral (end - start)) / (10^12)
    when verbosity (printf (str ++ " : %0.3f sec\n") (diff :: Double))
    return v
