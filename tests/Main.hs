module Main where

import InvariantDomainTests (runInvariantDomainTests)
import SourceCFGTests (runSourceCFGTests)
import SourceLayoutTests (runSourceLayoutTests)
import SourceParserTests (runSourceParserTests)
import InitializationTests (runInitializationTests)
import InstructionEffectTests (runInstructionEffectTests)
import InvariantStateTests (runInvariantStateTests)
import CountCertificateTests (runCountCertificateTests)
import OnePassTests (runOnePassTests)
import FlowCertificateTests (runFlowCertificateTests)
import LocalCLIIntegrationTests (runLocalCLIIntegrationTests)
import CFGAdmissionTests (runCFGAdmissionTests)

import GuardProjectionTests (runGuardProjectionTests)
import AluOperandTests (runAluOperandTests)
import MemoryTests (runMemoryTests)
import WordSemanticsTests (runWordSemanticsTests)
import PipelineStateTests (runPipelineStateTests)
import PipelineCorrespondenceTests (runPipelineCorrespondenceTests)
import PipelineAlternativesTests (runPipelineAlternativesTests)
import TimingTests (runTimingTests)
import LRServiceTests (runLRServiceTests)
import LRCompositionTests (runLRCompositionTests)
import TimingRecurrenceTests (runTimingRecurrenceTests)
import CacheTimingTests (runCacheTimingTests)
import TransferTimingTests (runTransferTimingTests)
import LibraryCallTests (runLibraryCallTests)
import TimingLPTests (runTimingLPTests)
import TimingCompositionTests (runTimingCompositionTests)
import RegisterDomainTests (runRegisterDomainTests)
import ControlFlowTests (runControlFlowTests)
import CFGCompositionTests (runCFGCompositionTests)
import PipelineMemoryTests (runPipelineMemoryTests)
import LoopBoundTests (runLoopBoundTests)
import LPCheckerTests (runLPCheckerTests)
import LPMappingTests (runLPMappingTests)
import SemanticsTests (runSemanticsTests)
import CertificateTests (runCertificateTests)
import CLIIntegrationTests (runCLIIntegrationTests)

main :: IO ()
main = do
  runSourceParserTests
  runSourceLayoutTests
  runSourceCFGTests
  runInitializationTests
  runInstructionEffectTests
  runInvariantDomainTests
  runInvariantStateTests
  runCountCertificateTests
  runOnePassTests
  runCFGAdmissionTests
  runFlowCertificateTests
  runLPCheckerTests
  runLPMappingTests
  runTimingLPTests
  runTimingCompositionTests
  runAluOperandTests
  runGuardProjectionTests
  runSemanticsTests
  runWordSemanticsTests
  runRegisterDomainTests
  runTimingTests
  runLRServiceTests
  runLRCompositionTests
  runTimingRecurrenceTests
  runCacheTimingTests
  runTransferTimingTests
  runLibraryCallTests
  runPipelineStateTests
  runPipelineCorrespondenceTests
  runPipelineAlternativesTests
  runMemoryTests
  runPipelineMemoryTests
  runCertificateTests
  runLoopBoundTests
  runControlFlowTests
  runCFGCompositionTests
  runCLIIntegrationTests
  runLocalCLIIntegrationTests
  putStrLn "All regression tests passed."
