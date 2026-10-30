module LRCompositionTests (runLRCompositionTests) where

import Control.Monad (forM_, unless)
import Data.List (intersect)
import Data.Ratio ((%))

import Analyzer.LRService

check :: String -> Bool -> IO ()
check label valid = unless valid (fail ("LR composition regression: " ++ label))

-- This oracle is the unrolled busy-period expression, not the implementation's
-- one-step max recurrence. The initial envelope and every arrival retain their
-- absolute epoch. Unit requests are the currently admitted fetch interface.
envelope :: Rational -> Rational -> Rational -> [Rational] -> Rational
envelope theta rho initial arrivals = maximum
  ((initial + fromIntegral count / rho) :
   [at + theta + fromIntegral (count - index) / rho |
      (index,at) <- zip [0..] arrivals])
  where count = length arrivals

data History = History
  { actualClock :: Rational
  , previousEnvelope :: Rational
  , initialEnvelope :: Rational
  , requestArrivals :: [Rational]
  , observedFinish :: Rational
  , ghostClock :: Integer
  } deriving (Eq, Show)

initialHistory :: History
initialHistory = History 0 0 0 [] 0 0

-- Every chosen finish satisfies the supplied service guarantee. Actual
-- blocking waits for the observed finish, not for the preceding LR envelope.
-- At least one pipeline cycle elapses even if service finishes within a cycle.
nextHistories :: Rational -> Rational -> Integer -> Bool -> History -> [History]
nextHistories theta rho d miss before
  | not miss = [before {actualClock = actualClock before + 1,
                       ghostClock = ghostClock before + 1}]
  | otherwise =
      [before { actualClock = max (at + 1) completed,
                previousEnvelope = bound,
                requestArrivals = arrivals,
                observedFinish = completed,
                ghostClock = ghostClock before + d } |
       completed <- [soonest,(soonest + bound) / 2,bound]]
  where
    at = actualClock before
    arrivals = requestArrivals before ++ [at]
    bound = envelope theta rho (initialEnvelope before) arrivals
    soonest = min (at + 1) bound

checkHistory :: String -> History -> IO ()
checkHistory label history = do
  let upper = fromInteger (ghostClock history)
  check (label ++ ": actual clock escaped its ghost bound: " ++ show history)
    (actualClock history <= upper)
  check (label ++ ": LR history escaped its ghost bound: " ++ show history)
    (previousEnvelope history <= upper)
  check (label ++ ": the generated history is not actually blocking")
    (observedFinish history <= actualClock history)

-- Validate every prefix of each bounded service history. This jointly checks
-- the clock and envelope induction, including prefixes whose next arrival is
-- smaller than the prior virtual finish. No response-time <= d premise occurs.
walk :: String -> Rational -> Rational -> Integer -> [Bool] -> History -> IO [History]
walk label theta rho d rounds start = do
  checkHistory label start
  case rounds of
    [] -> pure [start]
    miss:rest -> concat <$> mapM (walk label theta rho d rest)
      (nextHistories theta rho d miss start)

data Scheduled = Scheduled {issue :: Int, retire :: Int} deriving (Eq, Show)

-- The already established pipeline recurrence supplies event order and its
-- response to conservative extra cache misses. Keeping this independent of
-- the service oracle makes the two composition arguments meet explicitly.
schedule :: [[Int]] -> [Bool] -> [Scheduled]
schedule reservations misses = map (\(i,d) -> Scheduled i (d + 2)) entries
  where
    entries = foldl append [] [0 .. length misses - 1]
    append previous index = previous ++ [(issued,decoded)]
      where
        oldIssue i = fst (previous !! i)
        oldDecode i = snd (previous !! i)
        oldRetire i = oldDecode i + 2
        issued = maximum (0 : [oldIssue (index-1)+1 | index > 0] ++
                              [oldRetire (index-3)+1 | index >= 3])
        conflicts = [i | i <- [0 .. index-1], not (null
          ((reservations !! index) `intersect` (reservations !! i)))]
        decoded = maximum ([issued + 1 + if misses !! index then 1 else 0] ++
          [oldDecode (index-1)+1 | index > 0] ++
          [oldRetire i+1 | i <- conflicts])

roundsThrough :: Int -> [Scheduled] -> [Bool] -> [Bool]
roundsThrough lastRound scheduled misses =
  [or [miss | (event,miss) <- zip scheduled misses, issue event == roundNumber] |
   roundNumber <- [0 .. lastRound]]

patterns :: [([Bool],[Bool])]
patterns = [(map fst pairs,map snd pairs) |
  pairs <- sequence (replicate 4 [(False,False),(False,True),(True,True)])]

checkScheduledHistories :: IO ()
checkScheduledHistories =
  forM_ [(1,1%2),(1%2,3%4),(0,2)] $ \(theta,rho) -> do
    contract <- either fail pure (mkLRContract theta rho)
    let d = ceiling (theta + 1 / rho)
    check "the service increment differs from the independently rounded bound"
      (lrBlockingDelay contract == d && d >= 1)
    forM_ [[[0],[1],[2],[3]], [[0],[0],[0],[0]],
           [[0],[0,1],[2],[1,2,3]]] $ \reservations ->
      forM_ patterns $ \(trueMisses,abstractMisses) -> do
        let precise = schedule reservations trueMisses
            abstract = schedule reservations abstractMisses
            label = show (theta,rho,reservations,trueMisses,abstractMisses)
        -- Retirements 0 and 1 have all two younger instructions available.
        -- Later retirements would require extending this finite fixture.
        forM_ [0,1] $ \retired -> do
          let preciseRound = retire (precise !! retired)
              abstractRound = retire (abstract !! retired)
              trueRounds = roundsThrough preciseRound precise trueMisses
              abstractRounds = roundsThrough abstractRound abstract abstractMisses
              trueCount = toInteger (length (filter id trueRounds))
              abstractCount = toInteger (length (filter id abstractRounds))
              preciseGhost = toInteger (length trueRounds) + (d-1)*trueCount
              abstractBound = toInteger (length abstractRounds) + (d-1)*abstractCount
              prefix scheduled horizon = length (filter ((<= horizon) . issue) scheduled)
          check (label ++ ": retirement changed the compared fetch prefix")
            (prefix precise preciseRound == retired+3 &&
             prefix abstract abstractRound == retired+3)
          check (label ++ ": extra abstract misses reduced the whole-path bound")
            (preciseRound <= abstractRound && trueCount <= abstractCount &&
             preciseGhost <= abstractBound)
          finals <- walk label theta rho d trueRounds initialHistory
          forM_ finals $ \history -> do
            check (label ++ ": ghost clock disagrees with service-event charging")
              (ghostClock history == preciseGhost)
            check (label ++ ": actual completion exceeds the composed abstract bound")
              (actualClock history <= fromInteger abstractBound &&
               previousEnvelope history <= fromInteger abstractBound)

checkHistoryWitness :: IO ()
checkHistoryWitness = do
  let theta = 1
      rho = 1%2
      first = head (nextHistories theta rho 3 True initialHistory)
      second = last (nextHistories theta rho 3 True first)
      secondArrival = actualClock first
      response = observedFinish second - secondArrival
  check "the envelope-lag witness changed"
    (actualClock first == 1 && previousEnvelope first == 3 &&
     previousEnvelope first > secondArrival && previousEnvelope second == 5)
  check "actual blocking was mistaken for a fixed individual response bound"
    (response == 4 && response > 3 && actualClock second == 5 && ghostClock second == 6)
  checkHistory "two-request envelope-lag witness" second
  -- Resetting the virtual history at a CFG/control boundary, or replacing it
  -- by the previously observed finish, would claim 4 while 5 remains legal.
  let resetBound = envelope theta rho (observedFinish first) [secondArrival]
  check "discarding service history no longer exposes an understated finish"
    (resetBound == 4 && observedFinish second > resetBound)
  implementation <- either fail pure
    (lrCompletion defaultLRContract secondArrival (previousEnvelope first) 1)
  check "the implemented absolute LR recurrence loses the history witness"
    (implementation == previousEnvelope second)
  check "blocking specialization silently accepted overlapping envelopes" $
    case lrBlockingCompletion defaultLRContract 1 3 of
      Left _ -> True
      Right _ -> False

checkSplits :: IO ()
checkSplits = do
  let rounds = [True,False,True,True,False]
      theta = 1%2
      rho = 3%4
      d = ceiling (theta + 1/rho)
      evolve = foldl (\history miss ->
        last (nextHistories theta rho d miss history))
      complete = evolve initialHistory rounds
  forM_ [0 .. length rounds] $ \cut -> do
    let saved = evolve initialHistory (take cut rounds)
        resumed = evolve saved (drop cut rounds)
    check "partitioning local execution discarded the LR history"
      (resumed == complete)
    checkHistory "split local execution" resumed
    -- The service history has no TDM phase: every common integer translation
    -- preserves the finish envelope and all elapsed quantities.
    forM_ [1,2,17] $ \offset -> do
      let shift history = history
            { actualClock = actualClock history + fromInteger offset,
              previousEnvelope = previousEnvelope history + fromInteger offset,
              initialEnvelope = initialEnvelope history + fromInteger offset,
              requestArrivals = map (+ fromInteger offset) (requestArrivals history),
              observedFinish = observedFinish history + fromInteger offset,
              ghostClock = ghostClock history + offset }
      check "common clock translation changed a resumed LR service history"
        (evolve (shift saved) (drop cut rounds) == shift complete)

runLRCompositionTests :: IO ()
runLRCompositionTests = do
  checkHistoryWitness
  checkSplits
  checkScheduledHistories
  putStrLn "LR absolute-envelope, retained-history and pipeline composition tests passed."
