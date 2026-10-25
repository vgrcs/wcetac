module Main where

import LoopBoundTests (runLoopBoundTests)
import LPCheckerTests (runLPCheckerTests)
import SemanticsTests (runSemanticsTests)
import CertificateTests (runCertificateTests)
import CLIIntegrationTests (runCLIIntegrationTests)

main :: IO ()
main = do
  runLPCheckerTests
  runSemanticsTests
  runCertificateTests
  runLoopBoundTests
  runCLIIntegrationTests
  putStrLn "All regression tests passed."
