-- | Exact certificate checking for the WCET linear relaxation.
--
-- The generated problem maximizes an integer objective over /free/ continuous
-- columns, subject to equality rows and upper-bound rows.  Consequently its
-- dual requires A^T y = c, with y >= 0 on upper-bound rows and unrestricted y
-- on equality rows.  No integrality assumption is needed to check a witness.
--
-- This module deliberately has no solver or floating-point arithmetic in its
-- verification logic.  Finite Double witnesses are converted to their exact
-- Rational values; rounding a received certificate is never permitted.
module Analyzer.LPChecker
  ( RowBound(..)
  , Row(..)
  , Problem(..)
  , CertificateWork(..)
  , checkCertificate
  , checkCertificateWithWork
  , certifySolverResult
  ) where

import Control.Monad (foldM, unless)
import Control.Monad.ST (ST, runST)
import Data.Array (Array, (!), elems, listArray)
import Data.Array.MArray (freeze, newArray, readArray, writeArray)
import Data.Array.ST (STArray)
import Data.List (foldl')
import qualified Data.Map as Map

data RowBound = EqualTo Integer | AtMost Integer
  deriving (Eq, Show)

data Row = Row
  { rowCoefficients :: Map.Map Int Integer
  , rowBound :: RowBound
  } deriving (Eq, Show)

-- | All row and objective keys must be exactly 1..count.  Matrix rows may be
-- sparse, but may only refer to columns within that range.
data Problem = Problem
  { rowCount :: Int
  , columnCount :: Int
  , problemRows :: Map.Map Int Row
  , objectiveCoefficients :: Map.Map Int Integer
  } deriving (Eq, Show)

type Witness = (Double, Map.Map Int Double, Map.Map Int Double)

-- | Successful checking visits each row and objective column once, and each
-- stored matrix coefficient once when accumulating both products. Structural
-- validation also scans the keys; arithmetic bit costs are not counted here.
data CertificateWork = CertificateWork
  { checkedRows :: !Int
  , checkedColumns :: !Int
  , checkedCoefficients :: !Integer
  } deriving (Eq, Show)

checkCertificate :: Problem -> Witness -> Either String ()
checkCertificate problem witness = do
  _ <- checkCertificateWithWork problem witness
  return ()

checkCertificateWithWork :: Problem -> Witness -> Either String CertificateWork
checkCertificateWithWork problem (wcet, primal, dual) = do
  let rows = problemRows problem
      objective = objectiveCoefficients problem
      rowKeys = [1 .. rowCount problem]
      columnKeys = [1 .. columnCount problem]
  require (rowCount problem > 0 && columnCount problem > 0)
    "empty or negative LP dimensions"
  require (Map.keys rows == rowKeys) "LP row keys do not match its dimensions"
  require (Map.keys objective == columnKeys)
    "LP objective keys do not match its dimensions"
  require (all (all (\column -> column >= 1 && column <= columnCount problem)
                    . Map.keys . rowCoefficients)
               (Map.elems rows)) "LP row contains an unknown column"
  require (Map.keys primal == columnKeys) "primal keys do not match LP columns"
  require (Map.keys dual == rowKeys) "dual keys do not match LP rows"
  require (all finite (wcet : Map.elems primal ++ Map.elems dual))
    "certificate contains NaN or infinity"

  -- Indexing is safe only after the complete key/range checks above. Map
  -- iteration supplies the validated dense order; no map searches or unions
  -- occur in the matrix products.
  let x = listArray (1, columnCount problem) (map toRational (Map.elems primal))
      (primalFeasible, dualSigns, dualActivity, dualObjective, rowsChecked, terms) =
        scanRows (columnCount problem) x
          (zip (Map.elems rows) (map toRational (Map.elems dual)))
      checkColumn (feasible, activity, visits) (coefficient, value, dualValue) =
        let feasible' = feasible && dualValue == fromInteger coefficient
            activity' = activity + fromInteger coefficient * value
            visits' = visits + 1
        in feasible' `seq` activity' `seq` visits' `seq`
             (feasible', activity', visits')
      (dualFeasible, primalObjective, columnsChecked) = foldl' checkColumn (True, 0, 0)
        (zip3 (Map.elems objective) (elems x) (elems dualActivity))

  require primalFeasible "primal witness is infeasible"
  require dualSigns "upper-bound dual multiplier is negative"
  require dualFeasible "dual witness does not satisfy A^T y = c for free columns"
  require (primalObjective == dualObjective) "primal and dual objectives differ"
  require (toRational wcet == primalObjective) "claimed WCET differs from the objective"
  return (CertificateWork rowsChecked columnsChecked terms)

-- Accumulate Ax and A^T y in one traversal of the stored coefficients. Strict
-- array updates avoid a long deferred sum when many rows share one column.
scanRows :: Int -> Array Int Rational -> [(Row, Rational)]
         -> (Bool, Bool, Array Int Rational, Rational, Int, Integer)
scanRows columns x rows = runST $ do
  totals <- newRationalArray (1, columns)
  let visit (feasible, signs, objective, rowVisits, coefficientVisits) (row, multiplier) = do
        let add (activity, visits) (column, coefficient) = do
              previous <- readArray totals column
              let factor = fromInteger coefficient
                  updated = previous + factor * multiplier
                  activity' = activity + factor * (x ! column)
                  visits' = visits + 1
              updated `seq` activity' `seq` visits' `seq` writeArray totals column updated
              return (activity', visits')
        (activity, visits) <- foldM add (0, coefficientVisits)
                                     (Map.toAscList (rowCoefficients row))
        let (fits, sign, bound) = case rowBound row of
              EqualTo bound -> (activity == fromInteger bound, True, bound)
              AtMost bound -> (activity <= fromInteger bound, multiplier >= 0, bound)
            feasible' = feasible && fits
            signs' = signs && sign
            objective' = objective + multiplier * fromInteger bound
            rowVisits' = rowVisits + 1
        feasible' `seq` signs' `seq` objective' `seq` rowVisits' `seq`
          return (feasible', signs', objective', rowVisits', visits)
  (feasible, signs, objective, rowVisits, coefficientVisits) <-
    foldM visit (True, True, 0, 0, 0) rows
  result <- freezeRationalArray totals
  return (feasible, signs, result, objective, rowVisits, coefficientVisits)

newRationalArray :: (Int, Int) -> ST s (STArray s Int Rational)
newRationalArray bounds = newArray bounds 0

freezeRationalArray :: STArray s Int Rational -> ST s (Array Int Rational)
freezeRationalArray = freeze

-- | Supplier-only reconstruction.  The flow model admits integral optima, but
-- a floating-point solver may return small residuals.  First try its original
-- witness; otherwise propose an integral witness and check it /exactly/ before
-- publishing it.  This is not a tolerance in the consumer's acceptance rule.
certifySolverResult :: Problem -> Witness -> Either String Witness
certifySolverResult problem witness@(wcet, primal, dual) =
  case checkCertificate problem witness of
    Right () -> Right witness
    Left _ -> do
      require (all finite (wcet : Map.elems primal ++ Map.elems dual))
        "solver returned NaN or infinity"
      let integral value = fromInteger (round value :: Integer)
          candidate = (integral wcet, Map.map integral primal, Map.map integral dual)
      checkCertificate problem candidate
      return candidate

finite :: Double -> Bool
finite value = not (isNaN value || isInfinite value)

require :: Bool -> String -> Either String ()
require condition message = unless condition (Left message)
