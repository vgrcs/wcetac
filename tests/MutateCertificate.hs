-- Integration helper: create a deliberately invalid transport file for the CLI
-- rejection tests. Usage: mutate-certificate INPUT OUTPUT KIND
module Main where

import qualified Data.Map as Map
import System.Environment (getArgs)
import Arm.CPU
import Analyzer.Certificate
import Analyzer.Serializer
import Analyzer.TimingModel

main :: IO ()
main = do
  arguments <- getArgs
  case arguments of
    [input, output, kind] -> do
      decoded <- readCertificateFile input
      envelope <- either fail pure decoded
      changed <- mutate kind envelope
      writeCertificateFile output changed
    _ -> fail "usage: mutate-certificate INPUT OUTPUT {wcet|bounds|invariant|source|arbiter}"

mutate :: String -> CertificateFile -> IO CertificateFile
mutate kind envelope =
  let cert = certificatePayload envelope
      update payload = pure envelope {certificatePayload = payload}
  in case kind of
    "wcet" -> update cert {wcet = wcet cert - 1}
    "bounds" -> update cert {edgeCount = Map.map succ (edgeCount cert)}
    "invariant" -> update cert {invariants = Map.map changeNode (invariants cert)}
    "source" -> pure envelope {certificateSource = certificateSource envelope ++ "\n"}
    "arbiter" -> pure envelope {certificateService =
      if certificateTDM envelope then defaultTimingModel else TDMComparator}
    _ -> fail "unknown mutation"
  where
    changeNode node = node {value = changeCPU (value node)}
    changeCPU BottomCPU = BottomCPU
    changeCPU cpu = cpu {multi = Map.map (\core -> core {coreId = coreId core + 1}) (multi cpu)}
