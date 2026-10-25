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
  , checkCertificate
  , certifySolverResult
  ) where

import Control.Monad (unless)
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

checkCertificate :: Problem -> Witness -> Either String ()
checkCertificate problem (wcet, primal, dual) = do
  let rows = problemRows problem
      objective = objectiveCoefficients problem
      rowKeys = [1 .. rowCount problem]
      columnKeys = [1 .. columnCount problem]
  require (rowCount problem > 0 && columnCount problem > 0)
    "empty or negative LP dimensions"
  require (Map.keys rows == rowKeys) "LP row keys do not match its dimensions"
  require (Map.keys objective == columnKeys)
    "LP objective keys do not match its dimensions"
  require (all (all (`Map.member` objective) . Map.keys . rowCoefficients)
               (Map.elems rows)) "LP row contains an unknown column"
  require (Map.keys primal == columnKeys) "primal keys do not match LP columns"
  require (Map.keys dual == rowKeys) "dual keys do not match LP rows"
  require (all finite (wcet : Map.elems primal ++ Map.elems dual))
    "certificate contains NaN or infinity"

  let x = Map.map toRational primal
      y = Map.map toRational dual
      rowActivity row = sum
        [fromInteger coefficient * (x Map.! column)
        | (column, coefficient) <- Map.toList (rowCoefficients row)]
      primalFeasible row = case rowBound row of
        EqualTo bound -> rowActivity row == fromInteger bound
        AtMost bound -> rowActivity row <= fromInteger bound
      dualSign (index, row) = case rowBound row of
        EqualTo _ -> True
        AtMost _ -> y Map.! index >= 0
      dualActivity = Map.unionsWith (+)
        [Map.map (\coefficient -> fromInteger coefficient * (y Map.! index))
                 (rowCoefficients row)
        | (index, row) <- Map.toList rows]
      dualFeasible = and
        [Map.findWithDefault 0 column dualActivity == fromInteger coefficient
        | (column, coefficient) <- Map.toList objective]
      primalObjective = sum
        [fromInteger coefficient * (x Map.! column)
        | (column, coefficient) <- Map.toList objective]
      boundValue (EqualTo bound) = bound
      boundValue (AtMost bound) = bound
      dualObjective = sum
        [(y Map.! index) * fromInteger (boundValue (rowBound row))
        | (index, row) <- Map.toList rows]

  require (all primalFeasible (Map.elems rows)) "primal witness is infeasible"
  require (all dualSign (Map.toList rows)) "upper-bound dual multiplier is negative"
  require dualFeasible "dual witness does not satisfy A^T y = c for free columns"
  require (primalObjective == dualObjective) "primal and dual objectives differ"
  require (toRational wcet == primalObjective) "claimed WCET differs from the objective"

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
