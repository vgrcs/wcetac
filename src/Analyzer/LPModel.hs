-----------------------------------------------------------------------------
--
-- Module      :  Analyzer.LPModel
-- Copyright   :  None
-- License     :  BSD3
--
-- Maintainer  :  Vitor Rodrigues
-- Stability   :
-- Portability :
--
-- |
--
-----------------------------------------------------------------------------
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE FlexibleContexts #-}
module Analyzer.LPModel ( solveModelVars, verifyModel

) where


-----------------------------------------------------------------------------
-- Standard libraries.
-----------------------------------------------------------------------------
import Data.List
import qualified Data.Map as Map
import System.IO.Unsafe

-----------------------------------------------------------------------------
-- Local libraries.
-----------------------------------------------------------------------------
import Data.LinearProgram hiding (direction, objective, constraints)
import AMPL.AMPL
import Analyzer.Label
import Analyzer.Semantics
import Analyzer.Certificate
import Analyzer.ILP
import qualified Analyzer.LPChecker as Checker
import Arm.Pipeline

type Labels = String
type Nodes = String
type Edges = String


model (s :: Set Labels)
      (e :: Set Edges)
      (nodes :: Param_ Nodes)
      (cycles :: Param_ Nodes)
      (edges :: Param_ Edges)
      (bounds :: Param_ Edges)
  = do x <- var__ "x" s
       y <- var_ "d" e
       maximize "wcet" $ sum [cycles(j)*x(j) | j<-s]
       subject_to "incoming" [ x(i) %== sum [ y(j) | j<-e , nodes(i) %>> (edges(j)) ] | i <- s]
       subject_to "outgoing" [ x(i) %== sum [ y(j) | j<-e , nodes(i) %<< (edges(j)) ] | i <- s]
       subject_to "bounds" [ y(j) %<= bounds(j) | j<-e ]


modelInstance rel invariants count
  = let pairs = foldl (\a r -> if exit (sink r)
                                  then a ++ (pred (sink r), source r):[]
                                  else a ++ (sink r, source r):[]) [] rel
        states = concat $ map (\(a, b) -> a:b:[]) pairs
        instructions = foldl (\a r -> if False -- exit (sink r)
                                         then a
                                         else a ++ ((show . expr) r):[]) [] rel
        transitions = zipWith (\i n -> i++"_"++(show n)) instructions [0.. (length instructions)-1]
        exit sink = (procName . parent) sink /= "main" && (ppoint sink) == -1
        ids = sort $ nub $ delete (-2) (map (fromInteger . ppoint) states)
        labels = map (\i -> "node_" ++ show i) ids
        nodes = param_ (zip labels (map Val ids))
        id l = if (fromInteger . ppoint) l == -2
                  then NonComp
                  else (Val . fromInteger . ppoint) l
        edges = param_ (zip transitions (map (\(a, b) -> Pair (id a, id b) ) pairs))
        bounds = param_ (zip transitions (map (\(TopL b) -> Val b) (Map.elems count)))

        (rdts, instrsToExits) =  processCallingContexts invariants
        locals = unsafePerformIO $ mapM (maxCountAt rel invariants instrsToExits rdts)
                                   (map toInteger ids)
        cycles = param_ (zip labels (map (Val . snd) locals))

        mInstance = runModel (model labels transitions nodes cycles edges bounds)

        getEquations cs = (map fst $ filter (\c -> "incoming" ==  snd c) cs) ++
                          (map fst $ filter (\c -> "outgoing" ==  snd c) cs)
        getBounds cs = map fst $ filter (\c -> "bounds" ==  snd c) cs

        mergeEquations cs = let a = map fst $ filter (\c -> "incoming" ==  snd c) cs
                                b = map fst $ filter (\c -> "outgoing" ==  snd c) cs
                            in concat $ zipWith (\x y -> x:y:[]) a b

        x = (mergeEquations . constraints) mInstance
        y = zip ([1..length x]) x

    in toGLPK ((fst . objective) mInstance)
              ((mergeEquations . constraints) mInstance)
              ((getBounds . constraints) mInstance)

solveModelVars
  :: (Show t, Cost t, Ord t, Transition (Rel a), Stateable a) => [(Rel a)]
  -> Times t
  -> NodeCount
  -> Double

solveModelVars rel invariants count
  = let program = runGLPK (modelInstance rel invariants count)
        solution = unsafePerformIO $ glpSolveVars simplexDefaults "new.lp" program
    in case (checkerProblem program, solution) of
      (Right problem, (Success, Just (wcet, _, _, primal, dual))) ->
        case Checker.certifySolverResult problem (wcet, primal, dual) of
          Right (verifiedWCET, _, _) -> verifiedWCET
          Left reason -> error ("LP solver certificate rejected: " ++ reason)
      (Left reason, _) -> error reason
      (_, (code, _)) -> error ("GLPK did not return an optimal solution: " ++ show code)


verifyModel rel invariants count (wcet, primal, dual)
  = case checkerProblem (runGLPK (modelInstance rel invariants count)) of
      Left _ -> False
      Right problem -> case Checker.checkCertificate problem (wcet, primal, dual) of
        Left _ -> False
        Right () -> True


runGLPK :: LPM String Int () -> LP String Int
runGLPK lp = execLPM lp
