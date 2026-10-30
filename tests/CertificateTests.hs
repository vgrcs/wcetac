{-# LANGUAGE ScopedTypeVariables #-}
module CertificateTests (runCertificateTests) where

import Control.Exception (SomeException, bracket, try)
import Control.Monad (forM_, unless)
import Data.Binary (Binary, decodeOrFail, encode)
import qualified Data.ByteString.Lazy as BS
import qualified Codec.Compression.GZip as GZip
import qualified Data.Map as Map
import qualified Data.Array as Array
import qualified Data.Sequence as Seq
import qualified Data.Vec as Vec
import Data.List (isInfixOf, nub)
import Data.Int (Int64)
import Data.Word (Word8, Word16)
import Data.Ratio ((%))
import System.Directory (removeFile)
import System.IO (hClose, openBinaryTempFile)

import Arm.CPU
import Arm.Memory
import Arm.Pipeline
import Arm.Register
import Arm.RegisterName
import Arm.Instruction
import Arm.Operand
import Analyzer.Certificate
import Analyzer.Chaotic (chaotic, cpuCoveredBy)
import Analyzer.Label
import Analyzer.Lattice
import Analyzer.LRU (L1Box(..))
import Analyzer.LRService
import Analyzer.PipelineModel
import Analyzer.Serializer
import Analyzer.TimingModel
import qualified Analyzer.Semantics as Semantics
import Analyzer.ValueAbstraction

assertTest :: String -> Bool -> IO ()
assertTest name passed = unless passed (fail ("certificate regression: " ++ name))

roundTrip :: forall a. Binary a => String -> a -> IO ()
roundTrip name original = case decodeOrFail (encode original) of
  Left (_, _, message) -> fail (name ++ ": " ++ message)
  Right (rest, _, recovered :: a) ->
    assertTest name (BS.null rest && sameEvidence original recovered)

sampleLabels :: [Label]
sampleLabels = Empty : map ($ Identifier 7 (Proc 2 "section" "procedure") (Just 3))
  [Head, NodeL, ExitL, CallL, RootL, HookL]

sampleOperands :: [Operand]
sampleOperands =
  [Aut (Reg SP), Bas FP (-20), BasShift R1 (ArithShiftL R2 2), Con 4294967295,
   Ind R3, Mrg [R1, FP, SP, LR, SL], Pos (Reg R4) (-8), Reg PC,
   Rel (-16), Lab "target", LabRel "constant" (-4), ArithShiftL R2 1,
   ArithShiftR R3 2, ArithRegShiftL R4 R5, ArithRegShiftR R5 R6,
   BinShiftL R6 3, BinShiftR R7 4]

sampleValues :: [Value]
sampleValues =
  [Bottom, RegVal (1,9), BackVal (2,8), MemVal ((3,7),[12,16]), PtrVal (4,6),
   PcVal (5,5), LrVal (6,6), SpVal (7,7), ConVal (8,8), CtrVal sampleControl,
   StdVal 42, CharVal 65]

sampleControl :: Control
sampleControl = Control 3 table table table table table table table table
  where table = Map.fromList [(R1, RegVal (1,9)), (R2, BackVal (2,8))]

sampleTask :: Task
sampleTask = Task (SMul (Reg R0) (Reg R1) (Reg R2) (Reg R3)) 28 7
  sampleRegisters sampleInstructionMemory bottom (Just (InstructionOccurrence 24 8))

sampleInstructionMemory :: Memory
sampleInstructionMemory = initial {mustL1 = L1Box
  (Seq.update 0 [(0,must initial Array.! 0)]
    (Seq.update 1 [(3,must initial Array.! 3)] entries))}
  where
    initial = bottom :: Memory
    L1Box entries = mustL1 initial

sampleRegisters :: Registers
sampleRegisters = setReg (setReg bottom CPSR (CtrVal sampleControl)) R1 (RegVal (1,9))

sampleCost :: WCET
sampleCost = WCET 11 (Just 3) (Just 14) 2 1 True

sampleState :: PState WCET
sampleState = PState
  { simtime = 14, nextpc = 28, cpsr = 7, regfile = sampleRegisters,
    mem = sampleInstructionMemory, shared = bottom,
    coords = Coord (AbsTaskState sampleCost WB (Done sampleTask) Vec.:.
                    AbsTaskState sampleCost DI (Fetched sampleTask Map.empty) Vec.:.
                    AbsTaskState sampleCost FI (Stalled Structural sampleTask Map.empty) Vec.:. ()),
    targets = [(InstructionOccurrence 24 8,28)], final = True, stableP = True, parallelP = True,
    busytime = 14, busyPeriods = (2,3), nextIssue = 9 }

sampleCPU :: CPU WCET
sampleCPU = CPU bottom (Map.singleton 0 (Core sampleRegisters [sampleState] 0 sampleInstructionMemory))
  (0,0) sampleLabels True True

sampleCertificate :: Cert (CPU WCET)
sampleCertificate = Cert
  (Map.fromList [(7, node sampleCPU),(-1,node BottomCPU)])
  (Map.fromList [((0,7),TopL 3),((7,-1),BottomL)])
  (Map.singleton (0,7) (TopL 5))
  (TimingEvidence 0 (Map.fromList [((0,7),11),((7,-1),0)]))
  33 (Map.fromList [(1,3),(2,1)]) (Map.fromList [(1,-2),(2,3)])
  where node cpu = Node cpu True [DataStable,MemStable,PipelineStable] True
                    (Yes sampleLabels) sampleLabels (Just sampleLabels) True

sampleEnvelope :: CertificateFile
sampleEnvelope = CertificateFile "main:\n mov r0, #1\n" True defaultTimingModel sampleCertificate

decodeService :: BS.ByteString -> Either (BS.ByteString, Int64, String)
                                      (BS.ByteString, Int64, TimingModel)
decodeService = decodeOrFail

runCertificateTests :: IO ()
runCertificateTests = do
  mapM_ (roundTrip "label tag") sampleLabels
  mapM_ (roundTrip "operand tag") sampleOperands
  mapM_ (roundTrip "value tag") sampleValues
  mapM_ (roundTrip "register tag") [R0 .. SL]
  mapM_ (roundTrip "instruction tag") sampleInstructions
  assertTest "every instruction has a distinct transport tag"
    (length (nub (map (BS.head . encode) sampleInstructions)) == length sampleInstructions)
  assertTest "register aliases retain their original constructor transport tags"
    (map (BS.unpack . encode . (toEnum :: Int -> RegisterName)) [0..22] ==
      [[tag] | tag <- [0..22]])
  mapM_ (roundTrip "task-state tag")
    [Ready sampleTask { taskOccurrence = Nothing }, Fetched sampleTask Map.empty, Decoded sampleTask Map.empty,
     Stalled Data sampleTask Map.empty, Executed sampleTask Map.empty, Done sampleTask]
  roundTrip "complete certificate (all semantic fields)" sampleCertificate
  roundTrip "must cache guarantees" sampleInstructionMemory
  assertTest "exact evidence retains must cache guarantees" $
    not (sameEvidence sampleInstructionMemory (bottom :: Memory))
  roundTrip "source/model envelope" sampleEnvelope
  fractional <- either fail pure (mkLRContract (1 % 2) (1 % 2))
  mapM_ (roundTrip "service contract")
    [defaultTimingModel, LRService fractional, TDMComparator]
  assertTest "exact evidence retains service assumptions with equal rounded delay" $
    lrBlockingDelay fractional == lrBlockingDelay defaultLRContract &&
    not (sameEvidence sampleEnvelope sampleEnvelope
      {certificateService = LRService fractional})
  -- Construct the wire values directly: using the public constructor would
  -- normalize rationals before serialization and hide malformed identities.
  forM_ [("zero latency denominator",(1,0,1,2,1)),
         ("negative latency denominator",(1,-1,1,2,1)),
         ("zero rate denominator",(1,1,1,0,1)),
         ("negative rate denominator",(1,1,1,-2,1)),
         ("negative latency",(-1,1,1,2,1)),
         ("zero rate",(1,1,0,1,1)),
         ("negative rate",(1,1,-1,2,1)),
         ("zero request units",(1,1,1,2,0)),
         ("different request units",(1,1,1,2,2)),
         ("noncanonical latency",(2,2,1,2,1)),
         ("noncanonical zero latency",(0,2,1,2,1)),
         ("noncanonical rate",(1,1,2,4,1))] $ \(name,identity) ->
    assertTest ("malformed LR contract: " ++ name) $
      case decodeService (BS.append (encode (0 :: Word8))
             (encode (identity :: (Integer,Integer,Integer,Integer,Integer)))) of
        Left _ -> True
        Right _ -> False
  assertTest "unknown service contract tag" $
    case decodeService (encode (255 :: Word8)) of
      Left _ -> True
      Right _ -> False
  assertTest "truncated certificate rejected" $
    case (decodeOrFail (BS.init (encode sampleEnvelope)) :: Either (BS.ByteString, Int64, String) (BS.ByteString, Int64, CertificateFile)) of
      Left _ -> True
      Right _ -> False
  assertTest "invalid constructor tag rejected" $
    case (decodeOrFail (BS.singleton 255) :: Either (BS.ByteString, Int64, String) (BS.ByteString, Int64, Value)) of
      Left _ -> True
      Right _ -> False
  assertTest "exact evidence includes flow bounds" $
    not (sameEvidence sampleCertificate sampleCertificate {edgeCount = Map.empty})
  assertTest "exact evidence includes transfer charges" $
    not (sameEvidence sampleCertificate sampleCertificate {timingEvidence = TimingEvidence 0 Map.empty})
  assertTest "exact evidence includes LP witness" $
    not (sameEvidence sampleCertificate sampleCertificate {primal = Map.empty})
  assertTest "exact evidence includes control refinement" $
    not (sameEvidence sampleControl sampleControl {back = Map.empty})
  assertTest "exact evidence distinguishes successive occurrences at the same address" $
    not (sameEvidence sampleTask sampleTask {taskOccurrence = Just (InstructionOccurrence 24 9)})
  assertTest "exact evidence includes the next occurrence counter" $
    not (sameEvidence sampleState sampleState {nextIssue = 10})
  assertTest "strict local checker accepts identical evidence" (cpuCoveredBy sampleCPU sampleCPU)
  let changeState f = sampleCPU {multi = Map.adjust (\c -> c {pipeline = map f (pipeline c)}) 0 (multi sampleCPU)}
      changedPc = changeState (\p -> p {nextpc = nextpc p + 4})
      changedTime = changeState (\p -> p {busytime = busytime p + 1})
      changedIssue = changeState (\p -> p {nextIssue = nextIssue p + 1})
  assertTest "pipeline equality detects the changed PC at equal cost" (sampleCPU /= changedPc)
  assertTest "strict local checker rejects changed PC at equal cost" (not (cpuCoveredBy changedPc sampleCPU))
  assertTest "strict local checker rejects changed bus context" (not (cpuCoveredBy changedTime sampleCPU))
  assertTest "strict local checker preserves occurrence allocation" (not (cpuCoveredBy changedIssue sampleCPU))
  let at = NodeL (Identifier 7 (Proc 2 "section" "procedure") Nothing)
      state = Semantics.St at Map.empty Map.empty (0,0)
      relation = Semantics.Rel (state, Semantics.Exec Nop, state)
      localEvidence cpu = Map.singleton 7 (Node cpu False [] False No sampleLabels Nothing False)
  validLocal <- try (chaotic relation (localEvidence sampleCPU) Consumer sampleCPU)
    :: IO (Either SomeException (Invs (CPU WCET)))
  assertTest "local consumer accepts exact successor" (either (const False) (const True) validLocal)
  invalidLocal <- try (chaotic relation (localEvidence changedPc) Consumer sampleCPU)
    :: IO (Either SomeException (Invs (CPU WCET)))
  assertTest "local consumer rejects corrupted invariant instead of repairing it"
    (either (const True) (const False) invalidLocal)
  missingLocal <- try (chaotic relation Map.empty Consumer sampleCPU)
    :: IO (Either SomeException (Invs (CPU WCET)))
  assertTest "local consumer rejects missing invariant"
    (either (const True) (const False) missingLocal)
  bracket (openBinaryTempFile "/tmp" "wcetac-certificate-test.bin")
          (\(path, _) -> removeFile path) $ \(path, handle) -> do
    hClose handle
    writeCertificateFile path sampleEnvelope
    recovered <- readCertificateFile path
    assertTest "compressed transport roundtrip" $ case recovered of
      Right envelope -> sameEvidence envelope sampleEnvelope
      Left _ -> False
    BS.writeFile path (GZip.compress (BS.append (encode sampleEnvelope) (BS.singleton 0)))
    trailing <- readCertificateFile path
    assertTest "trailing certificate data rejected" (either (const True) (const False) trailing)
    let otherModel = BS.concat
          [ encode ("WCETAC-CERT" :: String), encode (2 :: Word16),
            encode ("different-hardware-model" :: String),
            encode (certificateSource sampleEnvelope), encode True, encode False,
            encode sampleCertificate ]
    BS.writeFile path (GZip.compress otherModel)
    mismatched <- readCertificateFile path
    assertTest "different timing model rejected" $ case mismatched of
      Left message -> "timing model" `isInfixOf` message
      Right _ -> False
    -- Earlier control-fetch/cache evidence and the v20 service assumptions
    -- require regeneration. Check identity before interpreting payloads.
    let previousSuffix = "control-fetch1:source-correspondence1:initialization1:instruction-effects1:domain-admission1:local-closure1:relative-clock1:counter-witness1:sparse-lp1:cfg-continuations1:guard-projections1:alu-forms1:register-alias1:pc-operands1:occurrences1:control-boundary1:resource-sync1:source-calls1:frontier2:word-memory1:word-semantics1:registers1:pipeline2:transfer-time1:dynamic-flow1:blocking-time1:arm5:lru1024:l2=0:tdm2:slot1:lr=1,0.5"
    forM_ [("v18","wcetac-v18:"),
           ("v19","wcetac-v19:collecting-fetch1:may-residency1:"),
           ("v20","wcetac-v20:must-cache2:coordinated-fetch1:")] $ \(version,prefix) -> do
      let oldHeader = BS.concat
            [ encode ("WCETAC-CERT" :: String), encode (2 :: Word16),
              encode (prefix ++ previousSuffix) ]
      BS.writeFile path (GZip.compress oldHeader)
      previousCacheModel <- readCertificateFile path
      assertTest (version ++ " evidence is refused before reading the changed representation") $
        case previousCacheModel of
          Left message -> "timing model" `isInfixOf` message
          Right _ -> False
    let previousModel = BS.concat
          [ encode ("WCETAC-CERT" :: String), encode (1 :: Word16),
            encode ("wcetac-reference-v13:cfg-continuations1:guard-projections1:alu-forms1:register-alias1:pc-operands1:occurrences1:control-boundary1:resource-sync1:source-calls1:frontier2:word-memory1:word-semantics1:registers1:pipeline2:transfer-time1:dynamic-flow1:blocking-time1:arm5:lru1024:l2=0:tdm2:slot1:lr=1,0.5" :: String),
            encode (certificateSource sampleEnvelope), encode True, encode False,
            encode sampleCertificate ]
    BS.writeFile path (GZip.compress previousModel)
    previous <- readCertificateFile path
    assertTest "v13 evidence requires regeneration for local certificate format" $
      case previous of
        Left message -> "unsupported certificate format" `isInfixOf` message
        Right _ -> False
    BS.writeFile path (BS.pack [0,1,2,3])
    malformed <- readCertificateFile path
    assertTest "malformed compressed certificate rejected" (either (const True) (const False) malformed)

-- Exercise every currently declared instruction constructor, including those
-- outside the executable ISA subset, so transport is complete.
sampleInstructions :: [Instruction]
sampleInstructions =
  [Add (Reg R0) (Reg R1) (Reg R2),
   And (Reg R0) (Reg R1) (Reg R2),
   B (Reg R0),
   Beq (Reg R0),
   Bgt (Reg R0),
   Bic (Reg R0) (Reg R1) (Reg R2),
   Bl (Reg R0),
   Blt (Reg R0),
   Bx (Reg R0),
   Bne (Reg R0),
   Bge (Reg R0),
   Ble (Reg R0),
   Bls (Reg R0),
   Blo (Reg R0),
   Bhs (Reg R0),
   Bhi (Reg R0),
   Bcc (Reg R0),
   Adr (Reg R0) (Reg R1),
   Cmp (Reg R0) (Reg R1),
   Eor (Reg R0) (Reg R1) (Reg R2),
   Ldmia (Reg R0) (Reg R1),
   Ldmfd (Reg R0) (Reg R1),
   Ldr (Reg R0) (Reg R1),
   Ldrls (Reg R0) (Reg R1),
   Ldrb (Reg R0) (Reg R1),
   Ldrh (Reg R0) (Reg R1),
   Ldrsh (Reg R0) (Reg R1),
   Mov (Reg R0) (Reg R1),
   Movlt (Reg R0) (Reg R1),
   Movne (Reg R0) (Reg R1),
   Moveq (Reg R0) (Reg R1),
   Movge (Reg R0) (Reg R1),
   Movls (Reg R0) (Reg R1),
   Movhi (Reg R0) (Reg R1),
   Movcs (Reg R0) (Reg R1),
   Movcc (Reg R0) (Reg R1),
   Mvn (Reg R0) (Reg R1),
   Mul (Reg R0) (Reg R1) (Reg R2),
   SMul (Reg R0) (Reg R1) (Reg R2) (Reg R3),
   Orr (Reg R0) (Reg R1) (Reg R2),
   Stmfd (Reg R0) (Reg R1),
   Stmia (Reg R0) (Reg R1),
   Str (Reg R0) (Reg R1),
   Strb (Reg R0) (Reg R1),
   Strh (Reg R0) (Reg R1),
   Strsh (Reg R0) (Reg R1),
   Sub (Reg R0) (Reg R1) (Reg R2),
   Rsb (Reg R0) (Reg R1) (Reg R2),
   Swi (Reg R0),
   Nop,
   Ann1 (Reg R0),
   Ann2 (Reg R0) (Reg R1),
   Ann3 (Reg R0) (Reg R1) (Reg R2),
   Printf (Reg R0),
   Const (Reg R0),
   PThreadCreate (Reg R0),
   PThreadExit (Reg R0),
   Exit (Reg R0),
   PthreadMutexLock (Reg R0),
   PthreadCondWait (Reg R0),
   PthreadMutexUnlock (Reg R0),
   PthreadMutexDestroy (Reg R0),
   PthreadCondSignal (Reg R0),
   PthreadMutexattrInit (Reg R0),
   PthreadMutexattrSetpshared (Reg R0),
   ShmOpen (Reg R0),
   ShmUnlink (Reg R0),
   Ftruncate (Reg R0),
   Mmap (Reg R0),
   Munmap (Reg R0),
   PthreadMutexInit (Reg R0),
   PthreadMutexattrDestroy (Reg R0),
   Fork (Reg R0),
   Waitpid (Reg R0),
   Generic (Reg R0)]
