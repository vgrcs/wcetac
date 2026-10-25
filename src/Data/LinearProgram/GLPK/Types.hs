{-# LANGUAGE EmptyDataDecls, ForeignFunctionInterface #-}

module Data.LinearProgram.GLPK.Types where

import Control.Monad.Trans (MonadIO (..))

import Foreign.Ptr
import Foreign.ForeignPtr

foreign import ccall unsafe "c_glp_create_prob" glpCreateProb :: IO (Ptr GlpProb)
foreign import ccall unsafe "&c_glp_delete_prob" glpDelProb :: FunPtr (Ptr GlpProb -> IO ())

data GlpProb

data ReturnCode = Success | InvalidBasis | SingularMatrix | IllConditionedMatrix | 
	InvalidBounds | SolverFailed | ObjLowerLimReached | ObjUpperLimReached | 
	IterLimReached | TimeLimReached | NoPrimalFeasible | NoDualFeasible | RootLPOptMissing |
	SearchTerminated | MipGapTolReached | NoPrimDualFeasSolution | NoConvergence |
	NumericalInstability | InvalidData | ResultOutOfRange deriving (Eq, Show, Enum)

gaveAnswer :: ReturnCode -> Bool
gaveAnswer = flip elem [Success, IterLimReached, TimeLimReached, SearchTerminated, MipGapTolReached]

-- GLPK solution statuses are distinct from solver return codes.  In particular,
-- GLP_OPT is 5; treating that number as a ReturnCode misclassifies it.
data SolutionStatus = SolutionUndefined | SolutionFeasible | SolutionInfeasible
  | SolutionNoFeasible | SolutionOptimal | SolutionUnbounded | SolutionUnknown Int
  deriving (Eq, Show)

solutionStatusFromCode :: Int -> SolutionStatus
solutionStatusFromCode code = case code of
  1 -> SolutionUndefined
  2 -> SolutionFeasible
  3 -> SolutionInfeasible
  4 -> SolutionNoFeasible
  5 -> SolutionOptimal
  6 -> SolutionUnbounded
  _ -> SolutionUnknown code

newtype GLPK a = GLP {execGLPK :: Ptr GlpProb -> IO a}

runGLPK :: GLPK a -> IO a
runGLPK m = do	lp <- newForeignPtr glpDelProb =<< glpCreateProb
		withForeignPtr lp (execGLPK m)

instance Functor GLPK where
	fmap f (GLP action) = GLP (fmap f . action)

instance Applicative GLPK where
	pure value = GLP (const (pure value))
	GLP f <*> GLP x = GLP $ \ lp -> f lp <*> x lp

instance Monad GLPK where
	{-# INLINE return #-}
	{-# INLINE (>>=) #-}
	return = pure
	m >>= k = GLP $ \ lp -> do	x <- execGLPK m lp
					execGLPK (k x) lp

instance MonadFail GLPK where
	fail message = GLP (const (fail message))

instance MonadIO GLPK where
	liftIO m = GLP (const m)

data MsgLev = MsgOff | MsgErr | MsgOn | MsgAll deriving (Eq, Enum, Read, Show)
data BranchingTechnique = FirstFrac | LastFrac | MostFrac | DrTom | HybridP deriving (Eq, Enum, Read, Show)
data BacktrackTechnique = DepthFirst | BreadthFirst | LocBound | ProjHeur deriving (Eq, Enum, Read, Show)
data Preprocessing = NoPre | RootPre | AllPre deriving (Eq, Enum, Read, Show)
data Cuts = GMI | MIR | Cov | Clq deriving (Eq, Enum, Read, Show)
