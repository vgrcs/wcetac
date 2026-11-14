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
checkProfileCertificate expectedProfile executable program model certificate =
  catch invoke unavailable
  where
    invoke = do
      (status, output, errors) <- readProcessWithExitCode executable
        [program, model, certificate] ""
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
