module Main where

import MemoryTests (runMemoryTests)
import WordSemanticsTests (runWordSemanticsTests)
import PipelineStateTests (runPipelineStateTests)
import TimingTests (runTimingTests)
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
  runSemanticsTests
  runWordSemanticsTests
  runRegisterDomainTests
  runTimingTests
  runPipelineStateTests
  runMemoryTests
  runPipelineMemoryTests
  runCertificateTests
  runLoopBoundTests
  runControlFlowTests
  runCLIIntegrationTests
  putStrLn "All regression tests passed."
