-----------------------------------------------------------------------------
--
-- Module      :  Arm.Pipeline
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
{-# LANGUAGE TypeSynonymInstances #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE FlexibleContexts, FlexibleInstances #-}
module Arm.Pipeline  where

-----------------------------------------------------------------------------
-- Standard libraries.
-----------------------------------------------------------------------------
import Data.List
import Data.Word
import Data.Map
import qualified Data.Vec as Vec
import Data.Number.PartialOrd
import System.IO.Unsafe
import Data.Binary

-----------------------------------------------------------------------------
-- Local libraries.
-----------------------------------------------------------------------------
import Arm.Memory
import Arm.Register
import Arm.Instruction
import Analyzer.Lattice
import Analyzer.Certificate

-- | The Pipeline abstract domain is a set of "concrete" pipeline states where
--   the resources registers and memory are abstract domains adjoined with a timing property.
type Pipeline a = [PState a]

-- | Concatenation of sets of states
instance (Eq a, Ord (PState a), Show (PState a)) => Lattice (Pipeline a) where
  bottom = []
  join  new existing
       = (sort) (existing ++ new)

instance (Eq a, Ord a, Cost a) => PartialOrd (Pipeline a) where
  cmp a b
    = case (all (`elem` b) a, all (`elem` a) b) of
        (True, True) -> Just EQ
        (True, False) -> Just LT
        (False, True) -> Just GT
        (False, False) -> Nothing


-- | The "concrete" pipeline state has the next program counter to fetch, the internal state of
--   resources (cpsr), a copy of the Registers and the Memory, plus a coordinates vector with
--   pipeline tasks.
data PState a = PState { simtime :: Int,
                         nextpc :: Word32,
                         cpsr :: Word32,
                         regfile :: Registers,
                         mem :: Memory,
                         shared :: SharedMemory,
                         coords :: Coord a ,
                         targets :: Targets,
                         final :: Bool,
                         stableP :: Bool,
                         parallelP :: Bool,
                         busytime :: Double,
                         busyPeriods :: (Int, Int),
                         nextIssue :: Integer }

-- Fetch addresses identify program instructions; serials distinguish their
-- overlapping dynamic occurrences, including repeated loop iterations.
data InstructionOccurrence = InstructionOccurrence
  { occurrenceAddress :: Word32,
    occurrenceSerial :: Integer }
  deriving (Eq, Ord, Show)

type Targets = [(InstructionOccurrence, Word32)]

-- |
-- State identity must preserve every live alternative. Equal completion costs
-- say nothing about registers, cache contents, pending tasks or future timing.
instance Eq a => Eq (PState a) where
  a == b = simtime a == simtime b && nextpc a == nextpc b &&
           cpsr a == cpsr b && regfile a == regfile b &&
           mem a == mem b && shared a == shared b &&
           coords a == coords b && targets a == targets b &&
           final a == final b && stableP a == stableP b &&
           parallelP a == parallelP b && busytime a == busytime b &&
           busyPeriods a == busyPeriods b && nextIssue a == nextIssue b




-- | Abstract task states are "concrete" states adjoined with a cost type variable a.
data AbsTaskState a = AbsTaskState { property :: a,
                                     stage :: Stage,
                                     task :: TaskState } -- deriving (Eq)



instance Eq a => Eq (AbsTaskState a) where
  a == b = property a == property b && stage a == stage b && task a == task b


-- | For a pipeline with 3 lines, there is coordinates vector with 3 task abstract states.
data Coord a = Coord (Vec.Vec3 (AbsTaskState a))


-- Slot positions participate in scheduling, so equality preserves their order.
instance Eq a => Eq (Coord a) where
  Coord a == Coord b
    = Vec.toList a == Vec.toList b


instance (Ord a, Eq a, Show (AbsTaskState a), Cost a) => Ord (Coord a) where
  compare a b = compare (maxcycles a) (maxcycles b)

-- | Define a Cost variable
class Cost a where
  emptyCost :: a
  start :: Int -> Int -> a
  reset :: Int -> Double -> a -> a
  flushed :: Int -> a -> a
  update :: Int -> Double -> a -> a
  infeasible :: a -> a
  fetchFailed :: a -> a
  sharedAccess :: a -> IO a
  fetchedInstr :: a -> a
  structHazard :: a -> a
  decodedOps  :: a -> a
  dataHazard :: a -> a
  executedALU  :: a -> a
  memoryExchange  :: a -> a
  writeBack :: a -> a
  constantBound :: Int -> a -> a
  relative :: a -> Int
  prevSharedAccess :: a -> Maybe Double
  busdelay :: a -> Int
  isBusy :: a -> Bool



-- | Extracts from the pipeline states in the WriteBack (WB) phase the maximum of elapsed cycles
maxcycles
  :: (Cost a, Ord a)
  =>  (Coord a)
  ->  a

maxcycles (Coord state)
  = let count = (\ node -> case node of { task@AbsTaskState { property = c, stage = WB } -> c; _ -> emptyCost})
        cycles = Vec.map count state
    in Vec.maximum cycles


-- | This function takes a cost property and an actual task state and produces a
--   new abstract task state.
type AbsTask a = a -> (TaskState) -> IO (AbsTaskState a)

-- | The vector of transfer functions
type FunArray a =  Vec.Vec3 (AbsTask a)

-- | The five stages of a pipeline
data Stage = FI | DI | EX | MEM | WB  deriving (Eq,Show, Ord)

-- | A task for a given Instruction carries the updated next PC, the actual state of resources,
--   and the main resources from which it reads and writes.
data Task = Task { taskInstr :: Instruction,
                   taskNextPc :: Word32,
                   taskCpsr :: Word32,
                   taskRegisters :: Registers,
                   taskMemory :: Memory,
                   taskShared :: SharedMemory,
                   taskOccurrence :: Maybe InstructionOccurrence }
            deriving (Eq)


-- | The reason for staling pipeline states.
data Reason = Structural | Data deriving (Eq,Show)

-- | Possible task states
data TaskState = Ready Task
                | Fetched Task Stubs
                | Decoded Task Stubs
                | Stalled Reason Task Stubs
                | Executed Task Stubs
                | Done Task
                deriving (Eq)

-- Legacy chronological sorting key for evidence presentation only. Its EQ is
-- not state identity or a simulation order: never use it to prune live states.
-- In particular, equal keys can have different pending tasks and resources.
instance (Eq a, Ord a, Cost a, Show a) => Ord (PState a) where
  compare a b
    = compare (simtime a, maxcycles (coords a)) (simtime b, maxcycles (coords b))



