module LRServiceTests (runLRServiceTests) where

import Control.Monad (forM_, unless)
import Data.Either (isLeft)
import Data.Ratio ((%))

import Analyzer.LRService

check :: String -> Bool -> IO ()
check label passed = unless passed (fail ("LR service regression: " ++ label))

contract :: Rational -> Rational -> LRContract
contract theta rho = case mkLRContract theta rho of
  Right valid -> valid
  Left reason -> error reason

completion :: LRContract -> Rational -> Rational -> Rational -> Rational
completion service at previous size =
  case lrCompletion service at previous size of
    Right value -> value
    Left reason -> error reason

runLRServiceTests :: IO ()
runLRServiceTests = do
  forM_ [((-1), 1), (0, 0), (0, (-1))] $ \(theta, rho) ->
    check "invalid contract parameters" (isLeft (mkLRContract theta rho))
  check "canonical identity includes the unit request interpretation" $
    lrContractIdentity defaultLRContract == (1, 1, 1, 2, 1)
  check "equivalent rational parameters have one identity" $
    lrContractIdentity (contract (2 % 2) (2 % 4)) ==
      lrContractIdentity defaultLRContract
  check "parameter changes change identity" $
    all ((/= lrContractIdentity defaultLRContract) . lrContractIdentity)
      [contract 0 (1 % 2), contract 1 (1 % 3)]

  check "default blocking finish" $
    lrBlockingCompletion defaultLRContract 9 8 == Right 12
  check "busy recurrence retains the previous envelope" $
    lrCompletion defaultLRContract 0 10 1 == Right 12
  check "actual blocking alone supplies no envelope separation" $
    isLeft (lrBlockingCompletion defaultLRContract 0 10)
  check "response need not be bounded by the blocking increment" $
    completion defaultLRContract 0 10 1 >
      fromInteger (lrBlockingDelay defaultLRContract)
  check "later arrival can reduce response while finish is unchanged" $
    completion defaultLRContract 0 10 1 ==
      completion defaultLRContract 1 10 1

  forM_ [((-1), 0, 1), (0, (-1), 1), (0, 0, 0), (0, 0, (-1))] $
    \(at, previous, size) ->
      check "invalid request arguments" $
        isLeft (lrCompletion defaultLRContract at previous size)
  forM_ [((-1), (-1)), (0, (-1))] $ \(at, previous) ->
    check "blocking clock validation" $
      isLeft (lrBlockingCompletion defaultLRContract at previous)

  let services = [defaultLRContract, contract 0 1,
                  contract (1 % 3) (2 % 3), contract (3 % 2) (5 % 4)]
      clocks = [0, 1 % 3, 1, 7 % 2, 9]
      sizes = [1 % 2, 1, 3]
  forM_ services $ \service -> do
    forM_ clocks $ \at ->
      forM_ clocks $ \previous ->
        forM_ sizes $ \size -> do
          let bound = completion service at previous size
              rounded = ceiling bound :: Integer
          check "absolute finish is rounded outward by less than one cycle" $
            lrCompletionCeiling service at previous size == Right rounded &&
            bound <= fromInteger rounded && fromInteger rounded < bound + 1
          forM_ [0, 1, 7, 1024] $ \shift ->
            check "all common integral clock translations preserve service" $
              lrCompletion service (at + shift) (previous + shift) size ==
                Right (bound + shift)
          forM_ (filter (>= at) clocks) $ \later ->
            check "absolute finish is monotone in arrival" $
              bound <= completion service later previous size
          forM_ (filter (>= previous) clocks) $ \largerEnvelope ->
            check "absolute finish is monotone in its previous envelope" $
              bound <= completion service at largerEnvelope size
          forM_ (filter (>= size) sizes) $ \largerSize ->
            check "absolute finish is monotone in request size" $
              bound <= completion service at previous largerSize
    forM_ [0..12] $ \at ->
      forM_ [0..at] $ \previous ->
        check "blocking specialization commutes with outward rounding" $
          lrBlockingCompletion service at previous ==
            Right (at + lrBlockingDelay service)

  check "fractional service parameters use exact outward rounding" $
    lrCompletion (contract (1 % 3) (2 % 3)) 0 0 1 == Right (11 % 6) &&
    lrBlockingDelay (contract (1 % 3) (2 % 3)) == 2
  let huge = 10 ^ (80 :: Integer)
      smallRate = contract 0 (1 % huge)
  check "contract arithmetic has no machine-integer overflow" $
    lrBlockingCompletion smallRate huge huge == Right (2 * huge)
  check "positive unit service rounds to at least one cycle" $
    lrBlockingDelay (contract 0 (fromInteger huge)) == 1
  putStrLn "Exact LR contract, absolute-envelope and blocking specialization regressions passed."
