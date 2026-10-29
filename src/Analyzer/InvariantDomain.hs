-- | The checker uses finite collecting invariants, not componentwise joins of
-- the prototype's initialized register, memory or comparison containers.
-- Unreachable has no alternatives. An initialized container containing Bottom
-- slots is still a reachable alternative, and is never the union identity.
module Analyzer.InvariantDomain
  ( Collecting, unreachable, collecting, alternatives,
    unionCollecting, includedCollecting ) where

import qualified Data.Map.Strict as Map

-- Keep the constructors private so a reachable collection is never empty.
data Collecting a = Unreachable | Reachable [a] deriving (Eq,Show)

unreachable :: Collecting a
unreachable = Unreachable

-- | The supplied key must be a complete canonical representation, not the
-- prototype's coarse Eq CPU/PState. Equal keys must imply identical semantic
-- state. Sorting makes the finite union representation independent of order.
collecting :: Ord key => (a -> key) -> [a] -> Collecting a
collecting key values = case Map.elems (Map.fromList [(key value,value) | value <- values]) of
  [] -> Unreachable
  xs -> Reachable xs

alternatives :: Collecting a -> [a]
alternatives Unreachable = []
alternatives (Reachable values) = values

-- | Ordinary finite set union: associative, commutative and idempotent modulo
-- the complete representation key, with Unreachable as its identity. No
-- numeric hull, comparison-mask merge or resource-state merge occurs here.
unionCollecting :: Ord key => (a -> key) -> Collecting a -> Collecting a -> Collecting a
unionCollecting key a b = collecting key (alternatives a ++ alternatives b)

-- | Every candidate alternative needs one covering upper alternative. The
-- component predicate must establish inclusion of the complete machine state;
-- finite testing alone cannot establish that prerequisite. This sufficient
-- predicate does not try to prove coverage by a union of several intervals.
includedCollecting :: (a -> a -> Bool) -> Collecting a -> Collecting a -> Bool
includedCollecting included candidate upper =
  all (\value -> any (included value) (alternatives upper)) (alternatives candidate)
