{-# LANGUAGE TemplateHaskell #-}
module CFGAdmissionTests (runCFGAdmissionTests) where

import Control.Exception (SomeException, displayException, try)
import Control.Monad (forM_, unless)
import Data.Binary (encode)
import Data.List (isInfixOf)
import qualified Language.Haskell.TH.Syntax as TH
import System.Timeout (timeout)

import Analyzer.Analysis (prepareAnalysis, defaultCFG, defaultCFGBounded, Relations)
import Analyzer.ARM5StagePipeline ()
import qualified Analyzer.IR as IR
import Analyzer.Label
import Analyzer.PipelineModel (WCET)
import Analyzer.Semantics
import Arm.CPU (CPU)

check :: String -> Bool -> IO ()
check label condition = unless condition (fail ("CFG admission regression: " ++ label))

function :: String -> [String] -> [String]
function name body =
  ["\t.align 2","\t.global " ++ name,"\t.type " ++ name ++ ", %function",name ++ ":",
   "\tmov ip, sp","\tstmfd sp!, {fp, ip, lr, pc}","\tsub fp, ip, #4","\tsub sp, sp, #4"] ++
  map ('\t':) body ++ ["\tsub sp, fp, #12","\tldmfd sp, {fp, sp, pc}",
                       "\t.size " ++ name ++ ", .-" ++ name]

unsupported :: [(String,String)]
unsupported =
  [("direct recursive call",unlines $ ["\t.text"] ++ function "main" ["bl main"]),
   ("mutual recursive calls",unlines $ ["\t.text"] ++ function "main" ["bl first"] ++
      function "first" ["bl second"] ++ function "second" ["bl first"]),
   ("two-node unconditional cycle",unlines $ ["\t.text"] ++
      function "main" [".La:","b .Lb",".Lb:","b .La"])]

finiteSources :: [(String,String)]
finiteSources = $(do
  let fixtures = [("conditional loop","benchmarks/proof-audit/loop-bound/direct5.s"),
                  ("nested continuations","tests/fixtures/control-flow/consecutive-branches.s")]
  mapM_ (TH.qAddDependentFile . snd) fixtures
  contents <- TH.runIO (mapM (readFile . snd) fixtures)
  TH.lift (zip (map fst fixtures) contents))

prepare :: String -> IO (CPU WCET,Relations WCET)
prepare = prepareAnalysis

expectUnknown :: String -> String -> IO a -> IO ()
expectUnknown label diagnostic action = do
  result <- timeout (3 * 1000000) (try (action >> pure ()) :: IO (Either SomeException ()))
  case result of
    Just (Left err) -> check (label ++ ": wrong failure: " ++ displayException err)
      (diagnostic `isInfixOf` displayException err)
    Just (Right ()) -> fail (label ++ ": returned a graph instead of Unknown")
    Nothing -> fail (label ++ ": admission budget did not stop expansion")

runCFGAdmissionTests :: IO ()
runCFGAdmissionTests = do
  forM_ unsupported $ \(name,input) -> do
    (cpu,relations) <- prepare input
    expectUnknown name "CONTROL FLOW UNKNOWN: CFG construction budget exhausted"
      (defaultCFGBounded 128 Nothing cpu relations)
  forM_ finiteSources $ \(name,input) -> do
    (cpu,relations) <- prepare input
    (_,_,_,original,_,_,_) <- defaultCFG Nothing cpu relations
    (_,_,_,bounded,_,_,_) <- defaultCFGBounded 1000 Nothing cpu relations
    let edges graph = [(source r,sink r,toListExpr (expr r)) | r <- IR.toList graph]
    check (name ++ ": admission changed an admitted graph")
      (show original == show bounded && encode (edges original) == encode (edges bounded))
    expectUnknown (name ++ " with exhausted syntax budget")
      "CONTROL FLOW UNKNOWN: CFG construction budget exhausted"
      (defaultCFGBounded 1 Nothing cpu relations)
    expectUnknown (name ++ " with nonpositive syntax budget")
      "CONTROL FLOW UNKNOWN: CFG construction budget must be positive"
      (defaultCFGBounded 0 Nothing cpu relations)
  putStrLn "bounded CFG admission tests passed"
