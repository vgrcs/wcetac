import Control.Monad
import Data.Foldable (toList)
import Data.List (permutations, subsequences, elemIndex)
import qualified Data.Sequence as Seq
import Analyzer.LRU

universe = [0,1,2]
concretes = concatMap permutations (subsequences universe)
abstracts = [Seq.fromList [[(address,OpCode 1) | (address, age') <- zip universe ages, age == age'] | age <- [0..2]] | ages <- replicateM 3 [-1..2]]
-- Independent concretization: an abstract resident's age is an upper bound
-- on its position in an actual LRU list. Absence imposes no residency claim.
gamma cache concrete = and
  [maybe False (<= age) (elemIndex address concrete)
  | (age,line) <- zip [0..] (toList cache), (address,_) <- line]
main = do
  let obligations = [(a,b,c) | a <- abstracts, b <- abstracts, c <- concretes, gamma a c || gamma b c]
      valid (a,b,c) = gamma (mergeMustLRU a b) c
  unless (all valid obligations) (fail "must join failed concretization containment")
  putStrLn ("Independent must-join coverage: " ++ show (length abstracts) ++ " abstractions, " ++ show (length concretes) ++ " concrete LRU lists, " ++ show (length obligations) ++ " nonvacuous obligations passed.")
