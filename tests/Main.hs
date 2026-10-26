module Main where

import GuardProjectionTests (runGuardProjectionTests)
import AluOperandTests (runAluOperandTests)
import MemoryTests (runMemoryTests)
import WordSemanticsTests (runWordSemanticsTests)
import PipelineStateTests (runPipelineStateTests)
import PipelineAlternativesTests (runPipelineAlternativesTests)
import TimingTests (runTimingTests)
import TransferTimingTests (runTransferTimingTests)
import LibraryCallTests (runLibraryCallTests)
import TimingLPTests (runTimingLPTests)
import TimingCompositionTests (runTimingCompositionTests)
import RegisterDomainTests (runRegisterDomainTests)
import ControlFlowTests (runControlFlowTests)
import PipelineMemoryTests (runPipelineMemoryTests)
import LoopBoundTests (runLoopBoundTests)
import LPCheckerTests (runLPCheckerTests)
import LPMappingTests (runLPMappingTests)
import SemanticsTests (runSemanticsTests)
import CertificateTests (runCertificateTests)
import CLIIntegrationTests (runCLIIntegrationTests)

main :: IO ()
main = do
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
  runTransferTimingTests
  runLibraryCallTests
  runPipelineStateTests
  runPipelineAlternativesTests
  runMemoryTests
  runPipelineMemoryTests
  runCertificateTests
  runLoopBoundTests
  runControlFlowTests
  runCLIIntegrationTests
  putStrLn "All regression tests passed."
