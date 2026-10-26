module TimingTests (runTimingTests) where

import Control.Exception (SomeException, bracket, displayException, evaluate, try)
import Control.Monad (forM_, unless)
import Data.IORef
import Data.List (isInfixOf)

import Analyzer.PipelineModel
import Arm.Pipeline

check :: String -> Bool -> IO ()
check label passed = unless passed (fail ("timing regression: " ++ label))

forceCost :: WCET -> IO ()
forceCost cost = do
  mapM_ evaluate [taskcycles cost, delay cost, cpu cost]
  mapM_ evaluate [arrival cost, finish cost]
  -- Force the clocks inside their Maybe constructors too.
  mapM_ (mapM_ evaluate) [arrival cost, finish cost]
  _ <- evaluate (busy cost)
  return ()

unknown :: String -> IO WCET -> IO ()
unknown label action = do
  result <- try (action >>= forceCost) :: IO (Either SomeException ())
  check label $ case result of
    Left err -> "TIMING UNKNOWN" `isInfixOf` displayException err
    Right () -> False

request :: Int -> Int -> Int -> WCET
request core at prior = WCET 7 (Just (fromIntegral at))
  (Just (fromIntegral prior)) 0 core False

runTimingTests :: IO ()
runTimingTests = bracket (readIORef lrServerOff) (writeIORef lrServerOff) $ \_ -> do
  -- Every phase of both slots is covered repeatedly. The oracle enumerates
  -- concrete unit service slots, independently of the implementation formula.
  forM_ [False, True] $ \tdm -> do
    writeIORef lrServerOff tdm
    forM_ [1,2] $ \core ->
      forM_ [0..24] $ \at ->
        forM_ [0..at] $ \prior -> do
          result <- sharedAccess (request core at prior)
          let slot = core - 1
              scheduled = head [clock | clock <- [at..], clock `mod` 2 == slot]
              expected = if tdm then scheduled + 1 - at else 3
          check "blocking service delay contains the declared service" $
            taskcycles result == 7 + expected && delay result == expected &&
            finish result == Just (fromIntegral (at + expected)) && not (busy result)

    let valid = request 1 10 9
    forM_ [valid { arrival = Nothing }, valid { finish = Nothing },
           valid { cpu = 0 }, valid { cpu = 3 },
           valid { taskcycles = -1 }, valid { taskcycles = maxBound },
           valid { arrival = Just (-1) }, valid { finish = Just (-1) },
           valid { arrival = Just 2.5 }, valid { finish = Just 2.5 },
           valid { arrival = Just (0/0) }, valid { finish = Just (0/0) },
           valid { arrival = Just (1/0) }, valid { finish = Just (1/0) },
           valid { arrival = Just (2^63) },
           valid { finish = Just 11 }] $ \invalid ->
      unknown "unsupported request is rejected" (sharedAccess invalid)

  -- At the Double precision boundary an odd finishing clock would otherwise
  -- be silently rounded. Such a request is outside the supported clock domain.
  writeIORef lrServerOff False
  unknown "inexact finish conversion" $
    sharedAccess ((request 1 0 0) { arrival = Just (2^53) })
  writeIORef lrServerOff True
  unknown "inexact TDMA finish conversion" $
    sharedAccess ((request 1 0 0) { arrival = Just (2^53) })

  let base = request 1 0 0
      increments = [fetchedInstr, structHazard, decodedOps, dataHazard,
                    executedALU, memoryExchange, writeBack]
  forM_ increments $ \increment -> do
    check "unit stage charge" (taskcycles (increment base) == 8)
    unknown "stage counter overflow" (pure (increment base {taskcycles = maxBound}))
    unknown "negative stage counter" (pure (increment base {taskcycles = -1}))
  check "constant charge at exact Int bound" $
    taskcycles (constantBound 1 base {taskcycles = maxBound - 1}) == maxBound
  unknown "constant charge overflow" (pure (constantBound maxBound base))
  unknown "negative constant charge" (pure (constantBound (-1) base))
  unknown "invalid initial core" (pure (start 0 0))
  unknown "negative initial clock" (pure (start 1 (-1)))
  unknown "inexact initial clock conversion" (pure (start 1 (2^53 + 1)))
  unknown "negative reset clock" (pure (reset (-1) 0 base))
  unknown "nonfinite reset finish" (pure (reset 0 (1/0) base))
  unknown "fractional update finish" (pure (update 1 0.5 base))
  unknown "negative flush clock" (pure (flushed (-1) base))
  putStrLn "Blocking LR/TDM timing and checked-clock regressions passed."
