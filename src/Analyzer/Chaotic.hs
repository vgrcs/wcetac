

-----------------------------------------------------------------------------
--
-- Module      :  Analyzer.Chaotic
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
{-# LANGUAGE NamedFieldPuns  #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE UndecidableInstances  #-}
{-# LANGUAGE CPP #-}
module Analyzer.Chaotic ( chaotic, cpuCoveredBy

) where


-----------------------------------------------------------------------------
-- Standard libraries.
-----------------------------------------------------------------------------
import System.IO.Unsafe
import Prelude hiding (lookup)
import Data.Map
import Data.Maybe
import qualified Data.List as List
import qualified Data.Vec as Vec
import qualified Data.Array as Array
import Data.Number.PartialOrd
import qualified Control.Monad as Control
import Control.DeepSeq

-----------------------------------------------------------------------------
-- Local libraries.
-----------------------------------------------------------------------------
import Arm.CPU
import Arm.Memory
import Arm.Pipeline
import Arm.Loader
import Arm.Register
import Arm.RegisterName
import Analyzer.ValueAbstraction
import Analyzer.Label
import Analyzer.Certificate
import Analyzer.Lattice
import Analyzer.Container
import Analyzer.Semantics
import Analyzer.ScreenPrinter
import Analyzer.Serializer (sameEvidence)




-- | One chaotic fixpoint iteration
chaotic
   :: (Show a, Eq a, Cost a, Ord a, Transition r, Show (Core a)) => r
   -> Invs (CPU a)
   -> ACC
   -> (CPU a)
   -> IO (Invs (CPU a))

chaotic rel cert Supplier cpu
   =  do
      cpu' <- read_ cert (sink rel)

      let cpu'' = join cpu' cpu

      ret <- if cpu' == bottom
         then store cert rel cpu
         else if cpu'' /= cpu'
              then do
                   cert' <- store cert rel cpu''
                   return $ unsafePerformIO (stabilize rel cpu' cpu'' cert' False)

         else return $ unsafePerformIO (stabilize rel cpu' cpu'' cert True)

      return ret


chaotic rel cert Consumer cpu
   =  do
      Control.unless (member (ipoint (sink rel)) cert) $
        ioError (userError "certificate is missing a destination invariant")
      cpu' <- read_ cert (sink rel)
      -- Normalize calling contexts and control flags as the supplier does, but
      -- never repair supplied evidence by joining the computed successor into it.
      tentative <- store cert rel cpu
      successor <- read_ tentative (sink rel)
      if cpuCoveredBy successor cpu'
        then stabilizeNode cert rel successor
        else ioError (userError ("certificate is not a post-fixpoint at " ++ show (sink rel)))

-- A conservative structural inclusion check for the legacy local checker.
-- Existing Eq CPU/PState/Coord deliberately erase information and cannot be
-- used to establish this obligation. Require identical resource abstractions
-- and retain every distinct timing state. This may reject widened certificates;
-- the public consumer therefore uses the independently regenerated reference
-- evidence in ACC.receiver, not the historical one-pass traversal.
cpuCoveredBy :: Eq a => CPU a -> CPU a -> Bool
cpuCoveredBy BottomCPU _ = True
cpuCoveredBy _ BottomCPU = False
cpuCoveredBy candidate bound =
  sameEvidence (memory candidate) (memory bound) &&
  sameEvidence (context candidate) (context bound) &&
  active candidate == active bound &&
  stable candidate == stable bound &&
  parallel candidate == parallel bound &&
  all coveredCore (toList (multi candidate))
  where
    coveredCore (key, core) = case lookup key (multi bound) of
      Nothing -> False
      Just upper -> coreId core == coreId upper &&
        sameEvidence (registers core) (registers upper) &&
        sameEvidence (instrMem core) (instrMem upper) &&
        all (\p -> any (samePipelineState p) (pipeline upper)) (pipeline core)

samePipelineState :: Eq a => PState a -> PState a -> Bool
samePipelineState a b =
  simtime a == simtime b && nextpc a == nextpc b && cpsr a == cpsr b &&
  sameEvidence (regfile a) (regfile b) && sameEvidence (mem a) (mem b) &&
  sameEvidence (shared a) (shared b) && sameEvidence (targets a) (targets b) &&
  final a == final b && stableP a == stableP b && parallelP a == parallelP b &&
  busytime a == busytime b && busyPeriods a == busyPeriods b && nextIssue a == nextIssue b &&
  let Coord xs = coords a
      Coord ys = coords b
      sameTask x y = property x == property y && stage x == stage y &&
                     sameEvidence (task x) (task y)
  in and (zipWith sameTask (Vec.toList xs) (Vec.toList ys))

stabilize
   :: (Show a, Eq a, Cost a, Ord a, Transition r) => r
   -> CPU a
   -> CPU a
   -> Invs (CPU a)
   -> Bool
   -> IO (Invs (CPU a))

stabilize rel cpu' cpu'' cert False
  = do
    cert' <- stabilizeValue cpu'' cpu' cert rel
    cert'' <- stabilizeLoop rel cpu' cpu'' cert'
    return cert''

stabilize rel cpu' cpu'' cert True
  = do
    cert' <- stabilizeValue cpu'' cpu' cert rel
    cert'' <- stabilizeNode cert' rel cpu''
    return cert''


stabilizeLoop
   :: (Show a, Eq a, Cost a, Transition r) => r
   -> CPU a
   -> CPU a
   -> Invs (CPU a)
   -> IO (Invs (CPU a))

stabilizeLoop rel cpu' cpu'' cert
  = if (heads . source) rel
       then  do
             let  core' = multi cpu' ! snd (active cpu')
                  core'' = multi cpu'' ! snd (active cpu'')  -- after join
                  regs' = registers core'
                  regs'' = registers core''
             case (getReg regs' CPSR, getReg regs'' CPSR) of
                  (CtrVal c', CtrVal c'') -> do
                      let existing = toList $ back c'
                          new = toList $ back c''
                          f (aa, va) (ab,vb)
                                = let x = case (va `le` vb) of
                                               Just y -> y
                                               Nothing -> error $ "stabilizeLoop error: " ++ show (va,vb)
                                  in aa == ab && x
                          m = zipWith f new existing
                      if  and m -- back c' == back c''
                          then  return (adjust (\n -> n { stableLoop = True }) (ipoint (sink rel)) cert)
                          else  return (adjust (\n -> n { stableLoop = False }) (ipoint (sink rel)) cert)
                  _ -> return cert
       else return cert


-- | Assign the fixpoint reached flag
stabilizeNode
  :: (Transition r) => (Invs (CPU a))
  -> r
  -> CPU a
  -> IO (Invs (CPU a))

stabilizeNode cert rel cpu@CPU {context = ctxs}
   =  do
      let after = sink rel
      let f n@Node {contexts}
            = let ctxs'  = unsafePerformIO $ ifNewCContext contexts rel ctxs
                  ctxs'' = unsafePerformIO $ ifDeleteCContext contexts rel ctxs'
              in n { stableFixpoint = True,  contexts = ctxs'' ,
                     stableValue = [DataStable, MemStable, PipelineStable]   }
      return (adjust f (ipoint after) cert)


-- | Assign the value analysis stabilization flag
stabilizeValue
   :: (Show a, Eq a, Cost a, Ord a, Transition r) =>
   CPU a
   -> CPU a
   -> Invs (CPU a)
   -> r
   -> IO (Invs (CPU a))

stabilizeValue a b cert rel
   =  do
      let after = sink rel
      let coreA = multi a ! snd (active a)
          coreB = multi b ! snd (active b)
      let r = (registers coreA ) <= (registers coreB)
          im = (instrMem coreA ) <= (instrMem coreB)
          dm = datam (memory a) <= datam  (memory b)
          p = fromJust $ (pipeline coreA) `le` (pipeline coreB)

      let fixed elems n = n { stableValue = elems }

      case (p, im, r && dm) of
           (False, False, False) -> return cert
           (False, False, True) -> return $ adjust (fixed [DataStable]) (ipoint after) cert
           (False, True, False) -> return $ adjust (fixed [MemStable]) (ipoint after) cert
           (False, True, True) -> return $ adjust (fixed [MemStable, DataStable]) (ipoint after) cert
           (True, False, False) -> return $ adjust (fixed [PipelineStable]) (ipoint after) cert
           (True, False, True) -> return $ adjust (fixed [DataStable, PipelineStable]) (ipoint after) cert
           (True, True, False) -> return $ adjust (fixed [MemStable, PipelineStable]) (ipoint after) cert
           (True, True, True) -> return $ adjust (fixed [MemStable, PipelineStable, DataStable]) (ipoint after) cert





