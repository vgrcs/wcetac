-----------------------------------------------------------------------------
-- Complete, versioned certificate transport. The old serializer omitted tags
-- and semantic fields and was only usable for approximate size measurements.
-----------------------------------------------------------------------------
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE ScopedTypeVariables #-}
module Analyzer.Serializer
  ( CertificateFile(..), certificateTDM, certificateModelId, readCertificateFile,
    writeCertificateFile, sameEvidence ) where

import Control.Exception (SomeException, evaluate, try)
import Control.Monad (unless)
import Data.Binary
import qualified Data.ByteString as StrictByteString
import qualified Data.ByteString.Lazy as ByteString
import qualified Codec.Compression.GZip as GZip
import qualified Data.Vec as Vec
import Data.Word
import Data.Ratio ((%))

import Arm.CPU
import Arm.Memory
import Arm.Register
import Arm.RegisterName
import Arm.Pipeline
import Arm.Instruction
import Arm.Operand
import Analyzer.Stack
import Analyzer.LRU
import Analyzer.Label
import Analyzer.ValueAbstraction
import Analyzer.Certificate
import Analyzer.LocalCertificate
import Analyzer.PipelineModel
import Analyzer.LRService
import Analyzer.TimingModel

-- This identifies the implemented timing/abstraction model, not a signature.
-- Source and mode are checked against the consumer's independent inputs.
certificateModelId :: String
certificateModelId = "wcetac-v21:lr-contract1:lr-envelope-composition1:must-cache2:coordinated-fetch1:control-fetch1:source-correspondence1:initialization1:instruction-effects1:domain-admission1:local-closure1:relative-clock2:counter-witness1:sparse-lp1:cfg-continuations1:guard-projections1:alu-forms1:register-alias1:pc-operands1:occurrences1:control-boundary1:resource-sync1:source-calls1:frontier2:word-memory1:word-semantics1:registers1:pipeline2:transfer-time1:dynamic-flow1:blocking-time1:arm5:lru1024:l2=0:unit-fetch1:optional-tdm2-slot1"

data CertificateFile = CertificateFile
  { certificateSource :: String
  , certificateReduced :: Bool
  , certificateService :: TimingModel
  , certificatePayload :: Cert (CPU WCET)
  }
  | LocalCertificateFile
  { certificateSource :: String
  , certificateReduced :: Bool
  , certificateService :: TimingModel
  , certificatePayload :: Cert (CPU WCET)
  , certificateLocal :: LocalCertificate (CPU WCET)
  }

certificateTDM :: CertificateFile -> Bool
certificateTDM = isTDM . certificateService

instance Binary TimingModel where
  put (LRService contract) = putWord8 0 >> put (lrContractIdentity contract)
  put TDMComparator = putWord8 1
  get = do
    tag <- getWord8
    case tag of
      0 -> do
        identity@(tn,td,rn,rd,units) <- get
        unless (td > 0 && rd > 0 && units == 1) $
          fail "invalid LR contract denominators or request units"
        contract <- either fail return (mkLRContract (tn % td) (rn % rd))
        unless (lrContractIdentity contract == identity) $
          fail "noncanonical LR contract identity"
        return (LRService contract)
      1 -> return TDMComparator
      _ -> fail "unsupported service contract"

instance Binary CertificateFile where
  put envelope = do
    put ("WCETAC-CERT" :: String)
    put (2 :: Word16)
    put certificateModelId
    case envelope of
      CertificateFile {} -> putWord8 0
      LocalCertificateFile {} -> putWord8 1
    put (certificateSource envelope)
    put (certificateReduced envelope)
    put (certificateService envelope)
    put (certificatePayload envelope)
    case envelope of
      CertificateFile {} -> return ()
      LocalCertificateFile {certificateLocal} -> put certificateLocal
  get = do
    magic <- get :: Get String
    version <- get :: Get Word16
    model <- get :: Get String
    unless (magic == "WCETAC-CERT" && version == 2) $
      fail "unsupported certificate format (expected WCETAC-CERT version 2)"
    unless (model == certificateModelId) $ fail "certificate timing model does not match this analyzer"
    tag <- getWord8
    case tag of
      0 -> CertificateFile <$> get <*> get <*> get <*> get
      1 -> LocalCertificateFile <$> get <*> get <*> get <*> get <*> get
      _ -> fail "unsupported certificate checking mode"

instance Binary b => Binary (LocalAnnotation b) where
  put x = put (annotationLocation x) >> put (annotationLabel x) >> put (annotationState x)
  get = LocalAnnotation <$> get <*> get <*> get

instance Binary LocalArc where
  put x = put (arcTarget x) >> put (arcCounter x) >> put (arcCharge x)
  get = LocalArc <$> get <*> get <*> get

instance Binary b => Binary (LocalCertificate b) where
  put x = do
    put (localEntry x)
    put (localAnnotations x)
    put (localCoverage x)
    put (localCountEdges x)
    put (localCounts x)
    put (localFlowLayout x)
  get = LocalCertificate <$> get <*> get <*> get <*> get <*> get <*> get

-- Structural equality deliberately bypasses the analyzer's coarse Eq instances
-- (notably CPU, Control and PState), which are unsuitable for evidence validation.
sameEvidence :: Binary a => a -> a -> Bool
sameEvidence a b = encode a == encode b

writeCertificateFile :: FilePath -> CertificateFile -> IO ()
writeCertificateFile path = ByteString.writeFile path . GZip.compress . encode

readCertificateFile :: FilePath -> IO (Either String CertificateFile)
readCertificateFile path = do
  result <- try $ do
    bytes <- StrictByteString.readFile path
    case decodeOrFail (GZip.decompress (ByteString.fromStrict bytes)) of
      Left (_, _, message) -> return (Left message)
      Right (rest, _, envelope) -> do
        unless (ByteString.null rest) $ fail "trailing data in certificate"
        -- Force the complete decoded value while malformed input is caught here.
        _ <- evaluate (ByteString.length (encode envelope))
        return (Right envelope)
  case result of
    Left (err :: SomeException) -> return (Left (show err))
    Right decoded -> return decoded

instance Binary b => Binary (Cert b) where
  put x = do
    put (invariants x)
    put (edgeCount x)
    put (iterations x)
    put (timingEvidence x)
    put (wcet x)
    put (primal x)
    put (dual x)
  get = Cert <$> get <*> get <*> get <*> get <*> get <*> get <*> get

instance Binary TimingEvidence where
  put x = put (timingEntry x) >> put (transferCosts x)
  get = TimingEvidence <$> get <*> get

instance Binary b => Binary (Node b) where
  put x = do
    put (value x)
    put (stableFixpoint x)
    put (stableValue x)
    put (stableLoop x)
    put (insideLoop x)
    put (contexts x)
    put (redirect x)
    put (infeasibleNode x)
  get = Node <$> get <*> get <*> get <*> get <*> get <*> get <*> get <*> get

instance Binary Stable where
  put DataStable = do { putWord8 0 }
  put MemStable = do { putWord8 1 }
  put PipelineStable = do { putWord8 2 }
  get = do
    tag <- getWord8
    case tag of
      0 -> pure DataStable
      1 -> pure MemStable
      2 -> pure PipelineStable
      _ -> fail "invalid Stable tag"

instance Binary InLoop where
  put No = do { putWord8 0 }
  put (Yes a0) = do { putWord8 1; put a0 }
  get = do
    tag <- getWord8
    case tag of
      0 -> pure No
      1 -> Yes <$> get
      _ -> fail "invalid InLoop tag"

instance Binary Loop where
  put BottomL = do { putWord8 0 }
  put (TopL a0) = do { putWord8 1; put a0 }
  get = do
    tag <- getWord8
    case tag of
      0 -> pure BottomL
      1 -> TopL <$> get
      _ -> fail "invalid Loop tag"

instance Binary Label where
  put Empty = do { putWord8 0 }
  put (Head a0) = do { putWord8 1; put a0 }
  put (NodeL a0) = do { putWord8 2; put a0 }
  put (ExitL a0) = do { putWord8 3; put a0 }
  put (CallL a0) = do { putWord8 4; put a0 }
  put (RootL a0) = do { putWord8 5; put a0 }
  put (HookL a0) = do { putWord8 6; put a0 }
  get = do
    tag <- getWord8
    case tag of
      0 -> pure Empty
      1 -> Head <$> get
      2 -> NodeL <$> get
      3 -> ExitL <$> get
      4 -> CallL <$> get
      5 -> RootL <$> get
      6 -> HookL <$> get
      _ -> fail "invalid Label tag"

instance Binary Identifier where
  put x = do
    put (labelId x)
    put (procedure x)
    put (ilvpos x)
  get = Identifier <$> get <*> get <*> get

instance Binary Proc where
  put x = do
    put (procId x)
    put (section x)
    put (procName x)
  get = Proc <$> get <*> get <*> get

instance Binary a => Binary (CPU a) where
  put BottomCPU = putWord8 0
  put x = do
    putWord8 1
    put (memory x)
    put (multi x)
    put (active x)
    put (context x)
    put (stable x)
    put (parallel x)
  get = do
    tag <- getWord8
    case tag of
      0 -> pure BottomCPU
      1 -> CPU <$> get <*> get <*> get <*> get <*> get <*> get
      _ -> fail "invalid CPU tag"

instance Binary a => Binary (Core a) where
  put x = do
    put (registers x)
    put (pipeline x)
    put (coreId x)
    put (instrMem x)
  get = Core <$> get <*> get <*> get <*> get

instance Binary SharedMemory where
  put x = do
    put (datam x)
    put (stack x)
  get = SharedMemory <$> get <*> get

instance Binary a => Binary (Stack a) where
  put (St xs) = put xs
  get = St <$> get

instance Binary DataMem where
  put (DataMem xs) = put xs
  get = DataMem <$> get

instance Binary Registers where
  put (Registers xs) = put xs
  get = Registers <$> get

instance Binary Memory where
  put x = do
    put (must x)
    put (mustL1 x)
    put (mustL2 x)
  get = Memory <$> get <*> get <*> get

instance Binary L1Box where
  put (L1Box xs) = put xs
  get = L1Box <$> get

instance Binary L2Box where
  put (L2Box xs) = put xs
  get = L2Box <$> get

instance Binary Value where
  put Bottom = do { putWord8 0 }
  put (RegVal a0) = do { putWord8 1; put a0 }
  put (BackVal a0) = do { putWord8 2; put a0 }
  put (MemVal a0) = do { putWord8 3; put a0 }
  put (PtrVal a0) = do { putWord8 4; put a0 }
  put (PcVal a0) = do { putWord8 5; put a0 }
  put (LrVal a0) = do { putWord8 6; put a0 }
  put (SpVal a0) = do { putWord8 7; put a0 }
  put (ConVal a0) = do { putWord8 8; put a0 }
  put (CtrVal a0) = do { putWord8 9; put a0 }
  put (StdVal a0) = do { putWord8 10; put a0 }
  put (CharVal a0) = do { putWord8 11; put a0 }
  get = do
    tag <- getWord8
    case tag of
      0 -> pure Bottom
      1 -> RegVal <$> get
      2 -> BackVal <$> get
      3 -> MemVal <$> get
      4 -> PtrVal <$> get
      5 -> PcVal <$> get
      6 -> LrVal <$> get
      7 -> SpVal <$> get
      8 -> ConVal <$> get
      9 -> CtrVal <$> get
      10 -> StdVal <$> get
      11 -> CharVal <$> get
      _ -> fail "invalid Value tag"

instance Binary Control where
  put x = do
    put (control x)
    put (lower x)
    put (lowersame x)
    put (lessthan x)
    put (equal x)
    put (greaterthan x)
    put (higher x)
    put (highersame x)
    put (back x)
  get = Control <$> get <*> get <*> get <*> get <*> get <*> get <*> get <*> get <*> get

instance Binary a => Binary (PState a) where
  put x = do
    put (simtime x)
    put (nextpc x)
    put (cpsr x)
    put (regfile x)
    put (mem x)
    put (shared x)
    put (coords x)
    put (targets x)
    put (final x)
    put (stableP x)
    put (parallelP x)
    put (busytime x)
    put (busyPeriods x)
    put (nextIssue x)
  get = PState <$> get <*> get <*> get <*> get <*> get <*> get <*> get <*> get <*> get <*> get <*> get <*> get <*> get <*> get

instance Binary OpCode where
  put (OpCode a0) = do { putWord8 0; put a0 }
  put BottomW = do { putWord8 1 }
  get = do
    tag <- getWord8
    case tag of
      0 -> OpCode <$> get
      1 -> pure BottomW
      _ -> fail "invalid OpCode tag"

instance Binary RegisterName where
  put = putWord8 . fromIntegral . fromEnum
  get = do
    tag <- getWord8
    if fromIntegral tag <= fromEnum SL
      then pure (toEnum (fromIntegral tag))
      else fail "invalid register tag"

instance Binary a => Binary (Coord a) where
  put (Coord xs) = mapM_ put (Vec.toList xs)
  get = do
    a <- get
    b <- get
    c <- get
    pure (Coord (a Vec.:. b Vec.:. c Vec.:. ()))

instance Binary Instruction where
  put (Add a0 a1 a2) = do { putWord8 0; put a0; put a1; put a2 }
  put (And a0 a1 a2) = do { putWord8 1; put a0; put a1; put a2 }
  put (B a0) = do { putWord8 2; put a0 }
  put (Beq a0) = do { putWord8 3; put a0 }
  put (Bgt a0) = do { putWord8 4; put a0 }
  put (Bic a0 a1 a2) = do { putWord8 5; put a0; put a1; put a2 }
  put (Bl a0) = do { putWord8 6; put a0 }
  put (Blt a0) = do { putWord8 7; put a0 }
  put (Bx a0) = do { putWord8 8; put a0 }
  put (Bne a0) = do { putWord8 9; put a0 }
  put (Bge a0) = do { putWord8 10; put a0 }
  put (Ble a0) = do { putWord8 11; put a0 }
  put (Bls a0) = do { putWord8 12; put a0 }
  put (Blo a0) = do { putWord8 13; put a0 }
  put (Bhs a0) = do { putWord8 14; put a0 }
  put (Bhi a0) = do { putWord8 15; put a0 }
  put (Bcc a0) = do { putWord8 16; put a0 }
  put (Adr a0 a1) = do { putWord8 17; put a0; put a1 }
  put (Cmp a0 a1) = do { putWord8 18; put a0; put a1 }
  put (Eor a0 a1 a2) = do { putWord8 19; put a0; put a1; put a2 }
  put (Ldmia a0 a1) = do { putWord8 20; put a0; put a1 }
  put (Ldmfd a0 a1) = do { putWord8 21; put a0; put a1 }
  put (Ldr a0 a1) = do { putWord8 22; put a0; put a1 }
  put (Ldrls a0 a1) = do { putWord8 23; put a0; put a1 }
  put (Ldrb a0 a1) = do { putWord8 24; put a0; put a1 }
  put (Ldrh a0 a1) = do { putWord8 25; put a0; put a1 }
  put (Ldrsh a0 a1) = do { putWord8 26; put a0; put a1 }
  put (Mov a0 a1) = do { putWord8 27; put a0; put a1 }
  put (Movlt a0 a1) = do { putWord8 28; put a0; put a1 }
  put (Movne a0 a1) = do { putWord8 29; put a0; put a1 }
  put (Moveq a0 a1) = do { putWord8 30; put a0; put a1 }
  put (Movge a0 a1) = do { putWord8 31; put a0; put a1 }
  put (Movls a0 a1) = do { putWord8 32; put a0; put a1 }
  put (Movhi a0 a1) = do { putWord8 33; put a0; put a1 }
  put (Movcs a0 a1) = do { putWord8 34; put a0; put a1 }
  put (Movcc a0 a1) = do { putWord8 35; put a0; put a1 }
  put (Mvn a0 a1) = do { putWord8 36; put a0; put a1 }
  put (Mul a0 a1 a2) = do { putWord8 37; put a0; put a1; put a2 }
  put (SMul a0 a1 a2 a3) = do { putWord8 38; put a0; put a1; put a2; put a3 }
  put (Orr a0 a1 a2) = do { putWord8 39; put a0; put a1; put a2 }
  put (Stmfd a0 a1) = do { putWord8 40; put a0; put a1 }
  put (Stmia a0 a1) = do { putWord8 41; put a0; put a1 }
  put (Str a0 a1) = do { putWord8 42; put a0; put a1 }
  put (Strb a0 a1) = do { putWord8 43; put a0; put a1 }
  put (Strh a0 a1) = do { putWord8 44; put a0; put a1 }
  put (Strsh a0 a1) = do { putWord8 45; put a0; put a1 }
  put (Sub a0 a1 a2) = do { putWord8 46; put a0; put a1; put a2 }
  put (Rsb a0 a1 a2) = do { putWord8 47; put a0; put a1; put a2 }
  put (Swi a0) = do { putWord8 48; put a0 }
  put Nop = do { putWord8 49 }
  put (Ann1 a0) = do { putWord8 50; put a0 }
  put (Ann2 a0 a1) = do { putWord8 51; put a0; put a1 }
  put (Ann3 a0 a1 a2) = do { putWord8 52; put a0; put a1; put a2 }
  put (Printf a0) = do { putWord8 53; put a0 }
  put (Const a0) = do { putWord8 54; put a0 }
  put (PThreadCreate a0) = do { putWord8 55; put a0 }
  put (PThreadExit a0) = do { putWord8 56; put a0 }
  put (Exit a0) = do { putWord8 57; put a0 }
  put (PthreadMutexLock a0) = do { putWord8 58; put a0 }
  put (PthreadCondWait a0) = do { putWord8 59; put a0 }
  put (PthreadMutexUnlock a0) = do { putWord8 60; put a0 }
  put (PthreadMutexDestroy a0) = do { putWord8 61; put a0 }
  put (PthreadCondSignal a0) = do { putWord8 62; put a0 }
  put (PthreadMutexattrInit a0) = do { putWord8 63; put a0 }
  put (PthreadMutexattrSetpshared a0) = do { putWord8 64; put a0 }
  put (ShmOpen a0) = do { putWord8 65; put a0 }
  put (ShmUnlink a0) = do { putWord8 66; put a0 }
  put (Ftruncate a0) = do { putWord8 67; put a0 }
  put (Mmap a0) = do { putWord8 68; put a0 }
  put (Munmap a0) = do { putWord8 69; put a0 }
  put (PthreadMutexInit a0) = do { putWord8 70; put a0 }
  put (PthreadMutexattrDestroy a0) = do { putWord8 71; put a0 }
  put (Fork a0) = do { putWord8 72; put a0 }
  put (Waitpid a0) = do { putWord8 73; put a0 }
  put (Generic a0) = do { putWord8 74; put a0 }
  get = do
    tag <- getWord8
    case tag of
      0 -> Add <$> get <*> get <*> get
      1 -> And <$> get <*> get <*> get
      2 -> B <$> get
      3 -> Beq <$> get
      4 -> Bgt <$> get
      5 -> Bic <$> get <*> get <*> get
      6 -> Bl <$> get
      7 -> Blt <$> get
      8 -> Bx <$> get
      9 -> Bne <$> get
      10 -> Bge <$> get
      11 -> Ble <$> get
      12 -> Bls <$> get
      13 -> Blo <$> get
      14 -> Bhs <$> get
      15 -> Bhi <$> get
      16 -> Bcc <$> get
      17 -> Adr <$> get <*> get
      18 -> Cmp <$> get <*> get
      19 -> Eor <$> get <*> get <*> get
      20 -> Ldmia <$> get <*> get
      21 -> Ldmfd <$> get <*> get
      22 -> Ldr <$> get <*> get
      23 -> Ldrls <$> get <*> get
      24 -> Ldrb <$> get <*> get
      25 -> Ldrh <$> get <*> get
      26 -> Ldrsh <$> get <*> get
      27 -> Mov <$> get <*> get
      28 -> Movlt <$> get <*> get
      29 -> Movne <$> get <*> get
      30 -> Moveq <$> get <*> get
      31 -> Movge <$> get <*> get
      32 -> Movls <$> get <*> get
      33 -> Movhi <$> get <*> get
      34 -> Movcs <$> get <*> get
      35 -> Movcc <$> get <*> get
      36 -> Mvn <$> get <*> get
      37 -> Mul <$> get <*> get <*> get
      38 -> SMul <$> get <*> get <*> get <*> get
      39 -> Orr <$> get <*> get <*> get
      40 -> Stmfd <$> get <*> get
      41 -> Stmia <$> get <*> get
      42 -> Str <$> get <*> get
      43 -> Strb <$> get <*> get
      44 -> Strh <$> get <*> get
      45 -> Strsh <$> get <*> get
      46 -> Sub <$> get <*> get <*> get
      47 -> Rsb <$> get <*> get <*> get
      48 -> Swi <$> get
      49 -> pure Nop
      50 -> Ann1 <$> get
      51 -> Ann2 <$> get <*> get
      52 -> Ann3 <$> get <*> get <*> get
      53 -> Printf <$> get
      54 -> Const <$> get
      55 -> PThreadCreate <$> get
      56 -> PThreadExit <$> get
      57 -> Exit <$> get
      58 -> PthreadMutexLock <$> get
      59 -> PthreadCondWait <$> get
      60 -> PthreadMutexUnlock <$> get
      61 -> PthreadMutexDestroy <$> get
      62 -> PthreadCondSignal <$> get
      63 -> PthreadMutexattrInit <$> get
      64 -> PthreadMutexattrSetpshared <$> get
      65 -> ShmOpen <$> get
      66 -> ShmUnlink <$> get
      67 -> Ftruncate <$> get
      68 -> Mmap <$> get
      69 -> Munmap <$> get
      70 -> PthreadMutexInit <$> get
      71 -> PthreadMutexattrDestroy <$> get
      72 -> Fork <$> get
      73 -> Waitpid <$> get
      74 -> Generic <$> get
      _ -> fail "invalid Instruction tag"

instance Binary a => Binary (AbsTaskState a) where
  put x = do
    put (property x)
    put (stage x)
    put (task x)
  get = AbsTaskState <$> get <*> get <*> get

instance Binary Stage where
  put FI = do { putWord8 0 }
  put DI = do { putWord8 1 }
  put EX = do { putWord8 2 }
  put MEM = do { putWord8 3 }
  put WB = do { putWord8 4 }
  get = do
    tag <- getWord8
    case tag of
      0 -> pure FI
      1 -> pure DI
      2 -> pure EX
      3 -> pure MEM
      4 -> pure WB
      _ -> fail "invalid Stage tag"

instance Binary TaskState where
  put (Ready a0) = do { putWord8 0; put a0 }
  put (Fetched a0 a1) = do { putWord8 1; put a0; put a1 }
  put (Decoded a0 a1) = do { putWord8 2; put a0; put a1 }
  put (Stalled a0 a1 a2) = do { putWord8 3; put a0; put a1; put a2 }
  put (Executed a0 a1) = do { putWord8 4; put a0; put a1 }
  put (Done a0) = do { putWord8 5; put a0 }
  get = do
    tag <- getWord8
    case tag of
      0 -> Ready <$> get
      1 -> Fetched <$> get <*> get
      2 -> Decoded <$> get <*> get
      3 -> Stalled <$> get <*> get <*> get
      4 -> Executed <$> get <*> get
      5 -> Done <$> get
      _ -> fail "invalid TaskState tag"

instance Binary Reason where
  put Structural = do { putWord8 0 }
  put Data = do { putWord8 1 }
  get = do
    tag <- getWord8
    case tag of
      0 -> pure Structural
      1 -> pure Data
      _ -> fail "invalid Reason tag"

instance Binary Operand where
  put (Aut a0) = do { putWord8 0; put a0 }
  put (Bas a0 a1) = do { putWord8 1; put a0; put a1 }
  put (BasShift a0 a1) = do { putWord8 2; put a0; put a1 }
  put (Con a0) = do { putWord8 3; put a0 }
  put (Ind a0) = do { putWord8 4; put a0 }
  put (Mrg a0) = do { putWord8 5; put a0 }
  put (Pos a0 a1) = do { putWord8 6; put a0; put a1 }
  put (Reg a0) = do { putWord8 7; put a0 }
  put (Rel a0) = do { putWord8 8; put a0 }
  put (Lab a0) = do { putWord8 9; put a0 }
  put (LabRel a0 a1) = do { putWord8 10; put a0; put a1 }
  put (ArithShiftL a0 a1) = do { putWord8 11; put a0; put a1 }
  put (ArithShiftR a0 a1) = do { putWord8 12; put a0; put a1 }
  put (ArithRegShiftL a0 a1) = do { putWord8 13; put a0; put a1 }
  put (ArithRegShiftR a0 a1) = do { putWord8 14; put a0; put a1 }
  put (BinShiftL a0 a1) = do { putWord8 15; put a0; put a1 }
  put (BinShiftR a0 a1) = do { putWord8 16; put a0; put a1 }
  get = do
    tag <- getWord8
    case tag of
      0 -> Aut <$> get
      1 -> Bas <$> get <*> get
      2 -> BasShift <$> get <*> get
      3 -> Con <$> get
      4 -> Ind <$> get
      5 -> Mrg <$> get
      6 -> Pos <$> get <*> get
      7 -> Reg <$> get
      8 -> Rel <$> get
      9 -> Lab <$> get
      10 -> LabRel <$> get <*> get
      11 -> ArithShiftL <$> get <*> get
      12 -> ArithShiftR <$> get <*> get
      13 -> ArithRegShiftL <$> get <*> get
      14 -> ArithRegShiftR <$> get <*> get
      15 -> BinShiftL <$> get <*> get
      16 -> BinShiftR <$> get <*> get
      _ -> fail "invalid Operand tag"

instance Binary InstructionOccurrence where
  put x = do
    put (occurrenceAddress x)
    put (occurrenceSerial x)
  get = InstructionOccurrence <$> get <*> get

instance Binary Task where
  put x = do
    put (taskInstr x)
    put (taskNextPc x)
    put (taskCpsr x)
    put (taskRegisters x)
    put (taskMemory x)
    put (taskShared x)
    put (taskOccurrence x)
  get = Task <$> get <*> get <*> get <*> get <*> get <*> get <*> get

instance Binary WCET where
  put x = do
    put (taskcycles x)
    put (arrival x)
    put (finish x)
    put (delay x)
    put (cpu x)
    put (busy x)
  get = WCET <$> get <*> get <*> get <*> get <*> get <*> get
