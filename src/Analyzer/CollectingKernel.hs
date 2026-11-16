{-# LANGUAGE ScopedTypeVariables #-}
-- SPDX-License-Identifier: BSD-3-Clause
-- | Process adapter for the extracted collecting numeric consumer. Program,
-- model and certificate files are parsed and checked inside that consumer.
-- This module supplies no semantic successors, inclusion results or charges.
module Analyzer.CollectingKernel
  ( CollectingKernelResult(..)
  , checkCollectingCertificate
  , checkMemoryCertificate
  , checkAssemblyCertificate
  , CfgProfile(..), cfgProfiles, checkCfgCertificate, generateCfgCertificate
  , generateCollectingCertificate
  ) where

import Control.Exception (IOException, catch, displayException)
import Data.List (stripPrefix)
import Data.Maybe (mapMaybe)
import Data.Ratio ((%), Rational)
import System.Exit (ExitCode(..))
import System.Process (readProcessWithExitCode)
import Text.Read (readMaybe)

data CollectingKernelResult
  = CollectingKernelAccepted Rational [String]
  | CollectingKernelInvalid String
  | CollectingKernelUnknown String
  deriving (Eq, Show)

-- Acceptance is taken only from a successful consumer process with an
-- unambiguous profile/result/bound. A successful evidence generator is never
-- an acceptance decision. Rational output is parsed without floating point.
checkCollectingCertificate :: FilePath -> FilePath -> FilePath -> FilePath
                          -> IO CollectingKernelResult
checkCollectingCertificate = checkProfileCertificate "collecting-numeric-local-v1"

-- The assembly profile uses the extracted lexer/parser/loader; the process
-- adapter never translates assembly into an authoritative typed input.
checkAssemblyCertificate :: FilePath -> FilePath -> FilePath -> FilePath
                         -> IO CollectingKernelResult
checkAssemblyCertificate = checkProfileCertificate "collecting-assembly-local-v1"

-- The memory CFG profile accepts independently supplied typed program input.
checkMemoryCertificate :: FilePath -> FilePath -> FilePath -> FilePath
                       -> IO CollectingKernelResult
checkMemoryCertificate = checkProfileCertificate "cfg-memory-local-v3"

checkProfileCertificate :: String -> FilePath -> FilePath -> FilePath -> FilePath
                        -> IO CollectingKernelResult
checkProfileCertificate expectedProfile = checkProfileCertificateWithArgs expectedProfile []

checkProfileCertificateWithArgs :: String -> [String] -> FilePath -> FilePath -> FilePath -> FilePath
                                -> IO CollectingKernelResult
checkProfileCertificateWithArgs expectedProfile arguments executable program model certificate =
  catch invoke unavailable
  where
    invoke = do
      (status, output, errors) <- readProcessWithExitCode executable
        (arguments ++ [program, model, certificate]) ""
      let rows = lines output
          field prefix = case mapMaybe (stripPrefix prefix) rows of
            [value] -> Just value
            _ -> Nothing
          bound = field "ACCEPTED_BOUND=" >>= exactBound
          details = unlines (filter (not . null) [output, errors])
      case (status, field "PROFILE=", field "CHECK_RESULT=", bound) of
        (ExitSuccess, Just actualProfile, Just "Accepted", Just value)
          | actualProfile == expectedProfile ->
          return (CollectingKernelAccepted value rows)
        (_, _, Just "InvalidEvidence", _) ->
          return (CollectingKernelInvalid details)
        (_, _, Just "Unknown", _) ->
          return (CollectingKernelUnknown details)
        _ -> return (CollectingKernelUnknown
          ("collecting consumer did not return a valid successful result\n" ++ details))
    unavailable (err :: IOException) = return (CollectingKernelUnknown
      ("collecting consumer unavailable: " ++ displayException err))

    exactBound text = case break (== '/') text of
      (n, '/':d) -> case (readMaybe n :: Maybe Integer, readMaybe d :: Maybe Integer) of
        (Just numerator, Just denominator) | numerator >= 0 && denominator > 0 ->
          Just (numerator % denominator)
        _ -> Nothing
      _ -> Nothing

-- The producer may search or optimize; its output remains untrusted until
-- checkCollectingCertificate accepts the file against the independent inputs.
generateCollectingCertificate :: FilePath -> FilePath -> FilePath -> FilePath
                             -> Int -> IO (Either String ())
generateCollectingCertificate executable program model certificate limit =
  catch invoke unavailable
  where
    invoke = do
      (status, output, errors) <- readProcessWithExitCode executable
        [program, model, certificate, show limit] ""
      if status == ExitSuccess
        then do
          putStr output
          putStr errors
          return (Right ())
        else return (Left ("collecting evidence generation did not complete\n" ++ output ++ errors))
    unavailable (err :: IOException) = return (Left
      ("collecting producer unavailable: " ++ displayException err))

-- Explicit profiles select a kernel and invocation mode, never certificate data.
data CfgProfile = CfgProfile
  { cfgMarker :: String, cfgKernelName :: FilePath, cfgKernelEnv :: String
  , cfgKernelArgs :: [String], cfgProducerName :: FilePath, cfgProducerEnv :: String
  , cfgProducerArgs :: [String] }
  deriving (Eq, Show)

cfgProfiles :: [(String, CfgProfile)]
cfgProfiles =
  [ (name, CfgProfile marker kernel kernelEnv kernelArgs producer producerEnv producerArgs)
  | (name, memory, assembly, shared) <-
      [("cfg-register",False,False,False), ("cfg-register-lr",False,False,True)
      ,("cfg-memory",True,False,False), ("cfg-memory-lr",True,False,True)
      ,("cfg-assembly",False,True,False), ("cfg-assembly-lr",False,True,True)
      ,("cfg-memory-assembly",True,True,False), ("cfg-memory-assembly-lr",True,True,True)]
  , let producer = if memory then "wcetac-memory-producer" else "wcetac-cfg-producer"
        producerEnv = if memory then "WCETAC_MEMORY_PRODUCER" else "WCETAC_CFG_PRODUCER"
        producerArgs = ["--assembly" | assembly] ++ ["--lr" | shared]
        (kernel,kernelEnv,kernelArgs,marker)
          | assembly =
              (if memory then "wcetac-memory-source-verify" else "wcetac-cfg-source-verify"
              ,if memory then "WCETAC_MEMORY_SOURCE_KERNEL" else "WCETAC_CFG_SOURCE_KERNEL"
              ,["--lr" | shared]
              ,(if memory then "cfg-memory-assembly" else "cfg-assembly") ++
                (if shared then "-lr-v3" else "-local-v3"))
          | shared = ("lr-verify","WCETAC_LR_KERNEL",[if memory then "memory" else "cfg"]
                     ,if memory then "cfg-memory-lr-v3" else "cfg-lr-v3")
          | memory = ("wcetac-memory-verify","WCETAC_MEMORY_KERNEL",[],"cfg-memory-local-v3")
          | otherwise = ("wcetac-cfg-verify","WCETAC_CFG_KERNEL",[],"cfg-register-local-v3")
  ]

checkCfgCertificate :: CfgProfile -> FilePath -> FilePath -> FilePath -> FilePath
                    -> IO CollectingKernelResult
checkCfgCertificate selected = checkProfileCertificateWithArgs (cfgMarker selected) (cfgKernelArgs selected)

generateCfgCertificate :: CfgProfile -> FilePath -> FilePath -> FilePath -> String -> FilePath -> FilePath
                       -> IO (Either String ())
generateCfgCertificate selected executable program model sites certificate bridge =
  catch invoke unavailable
  where
    invoke = do
      (status, output, errors) <- readProcessWithExitCode executable
        (cfgProducerArgs selected ++ [program, model, sites, certificate, bridge]) ""
      if status == ExitSuccess
        then putStr output >> putStr errors >> return (Right ())
        else return (Left ("CFG evidence generation did not complete\n" ++ output ++ errors))
    unavailable (err :: IOException) = return (Left ("CFG producer unavailable: " ++ displayException err))
