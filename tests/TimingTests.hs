module TimingTests (runTimingTests) where

import Control.Exception (SomeException, bracket, displayException, evaluate, try)
import Control.Monad (forM_, unless)
import Data.IORef
import Data.List (isInfixOf)
import Data.Ratio ((%))

import Analyzer.PipelineModel
import Analyzer.LRService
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

-- Completion, rather than the varying service delay, is the monotone timing
-- quantity. LR admits every common integral translation; the optional TDM
-- comparator preserves eligible slots only under even translations.
checkServiceComposition :: Bool -> IO ()
checkServiceComposition tdm = forM_ [1,2] $ \core -> do
  results <- mapM (\at -> sharedAccess (request core at at)) [0..24]
  check "later arrivals cannot finish earlier" $
    and (zipWith (<=) (map finish results) (map finish (drop 1 results)))
  forM_ (zip [0..24] results) $ \(at, original) ->
    forM_ (if tdm then [2,18,1024] else [1,2,17,18,1024]) $ \offset -> do
      shifted <- sharedAccess (request core (at + offset) (at + offset))
      check "common TDM-period translation preserves the service result" $
        finish shifted == fmap (+ fromIntegral offset) (finish original) &&
        taskcycles shifted == taskcycles original &&
        delay shifted == delay original
  if tdm then do
    before <- sharedAccess (request core (2 - core) (2 - core))
    atSlot <- sharedAccess (request core (3 - core) (3 - core))
    check "decreasing TDM delay still gives a monotone completion" $
      delay before == 2 && delay atSlot == 1 && finish before == finish atSlot
  else pure ()

runTimingTests :: IO ()
runTimingTests = bracket (readIORef lrServerOff) (writeIORef lrServerOff) $ \_ ->
  bracket (readIORef lrServiceContract) (writeIORef lrServiceContract) $ \_ -> do
  writeIORef lrServiceContract defaultLRContract
  -- Every phase of both slots is covered repeatedly. The oracle enumerates
  -- concrete unit service slots, independently of the implementation formula.
  forM_ [False, True] $ \tdm -> do
    writeIORef lrServerOff tdm
    checkServiceComposition tdm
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
           valid { cpu = 0 },
           valid { taskcycles = -1 }, valid { taskcycles = maxBound },
           valid { arrival = Just (-1) }, valid { finish = Just (-1) },
           valid { arrival = Just 2.5 }, valid { finish = Just 2.5 },
           valid { arrival = Just (0/0) }, valid { finish = Just (0/0) },
           valid { arrival = Just (1/0) }, valid { finish = Just (1/0) },
           valid { arrival = Just (2^63) },
           valid { finish = Just 11 }] $ \invalid ->
      unknown "unsupported request is rejected" (sharedAccess invalid)
    if tdm then unknown "TDM requestor needs a configured slot" (sharedAccess (valid {cpu = 3}))
    else forM_ [3,42,maxBound] $ \requestor -> do
      result <- sharedAccess (valid {cpu = requestor})
      check "LR requestor was constrained by TDM slots" (finish result == Just 13)

  writeIORef lrServerOff False
  fractional <- either fail pure (mkLRContract (1 % 3) (2 % 3))
  writeIORef lrServiceContract fractional
  rounded <- sharedAccess (request 42 7 6)
  check "pipeline did not use outward exact LR rounding"
    (finish rounded == Just 9 && delay rounded == 2 && taskcycles rounded == 9)
  huge <- either fail pure (mkLRContract (fromInteger (toInteger (maxBound :: Int))) (1 % 2))
  writeIORef lrServiceContract huge
  unknown "unrepresentable LR contract cannot overflow the clock" (sharedAccess (request 1 0 0))
  writeIORef lrServiceContract defaultLRContract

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
