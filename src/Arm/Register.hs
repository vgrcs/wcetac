-----------------------------------------------------------------------------
--
-- Module      :  Analyzer.Lattice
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
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE FlexibleInstances #-}

module Arm.Register ( Interval, Std, Registers (..), Stubs (..), stackSize,
         cpsrSetByName, cpsrGetByName, setRegStub, getRegStub, fromValue,
         getControlLT, setControlLT, clearControlLT,
         getControlEQ, setControlEQ, clearControlEQ,
         getControlGT, setControlGT, clearControlGT,
         getControlB, setControlB, clearControlB,
         getControlC, setControlC, clearControlC,
         getControlI, setControlI, clearControlI,
         getControlLO, setControlLO, clearControlLO,
         getControlHI, setControlHI, clearControlHI,
         above, below, getReg, setReg, setReg',
         cpsrClearByName, showCPSRFlags,
         fromValueToInt32, joinRegisterValue ) where


-----------------------------------------------------------------------------
-- Standard libraries.
-----------------------------------------------------------------------------
import Data.Bits
import Data.Maybe
import Data.Int
import Control.Monad hiding (join)
import Data.Word
import Data.Array
import Data.List
import Data.Char hiding (Control)
import qualified Data.Array as Array
import qualified Data.Map as Map
import Control.Exception
import Data.Number.PartialOrd
import System.IO.Unsafe

-----------------------------------------------------------------------------
-- Local libraries.
-----------------------------------------------------------------------------
import Analyzer.Lattice
import Analyzer.ValueAbstraction
import Arm.RegisterName


-- | The two types of values: intervals or standard simulation values
--type Interval = (Word32, Word32)
type Std = Word32


-- Numeric tags describe the same signed machine-word set.  Bottom is an
-- infeasible guard projection in Value's lattice, but an uninitialized slot
-- in a register file; neither interpretation permits extracting the number 0.
numericInterval :: Value -> Maybe Interval
numericInterval (RegVal i) = Just i
numericInterval (BackVal i) = Just i
numericInterval (PtrVal i) = Just i
numericInterval (PcVal i) = Just i
numericInterval (LrVal i) = Just i
numericInterval (SpVal i) = Just i
numericInterval (ConVal i) = Just i
numericInterval (MemVal (i,_)) = Just i
numericInterval (StdVal s) = Just (s,s)
numericInterval (CharVal s) = Just (s,s)
numericInterval _ = Nothing

validInterval :: Interval -> Bool
validInterval (lo,hi) = toInt32 lo <= toInt32 hi

fromValue :: Value -> Interval
fromValue value = case numericInterval value of
  Just bounds | validInterval bounds -> bounds
  _ -> error $ "VALUE UNKNOWN: expected an initialized numeric word, got " ++ show value

fromValueToInt32 :: Value -> (Integer, Integer)
fromValueToInt32 value = let (a,b) = fromValue value in (toInt32 a, toInt32 b)

-- |
stackSize :: Word32
stackSize = 1024


instance Num Value where
  a + b = numericBinary (+) a b
  a - b = numericBinary (-) a b
  a * b = numericBinary (*) a b
  negate a = numericResult a (negate (fromValue a))
  abs a = numericResult a (abs (fromValue a))
  signum a = numericResult a (signum (fromValue a))
  fromInteger a = RegVal (fromInteger a, fromInteger a)

numericBinary operation a b = numericResult a (operation (fromValue a) (fromValue b))

-- Arithmetic no longer denotes the word loaded from a particular address.
-- Keep exact standard words (notably the architectural PC/SP), otherwise use
-- an ordinary numeric interval without stale memory provenance.
numericResult source bounds@(lo,hi)
  | not (validInterval bounds) = error "VALUE UNKNOWN: invalid arithmetic interval"
  | StdVal _ <- source, lo == hi = StdVal lo
  | otherwise = RegVal bounds


-- |
instance Show Value where
  show (RegVal i) =  "reg=" ++ showInterval i
  show (BackVal i) =  "back=" ++ showInterval i
  show (MemVal (i,a)) =  "mem=" ++ showInterval i ++ "." ++ show a
  show (ConVal i) =  "con=" ++ showInterval i
  show (PtrVal i) =  "ptr=" ++ showInterval i
  show (SpVal i) =  "sp=" ++ showInterval i
  show (PcVal i) =  "pc=" ++ showInterval i
  show (LrVal i) =  "lr=" ++ showInterval i
  show (CtrVal c) =  show c
  show Bottom  =  "_|_"
  show (CharVal v) = "str=[" ++ (wordToString v) ++ "]"
  show (StdVal v) = "std=[" ++ (show (toInt32 v)) ++ "]"


instance Show Control where
  show c =  let  cpsr = control c
                 lt' =  getControlLT cpsr
                 eq' =  getControlEQ cpsr
                 gt' =  getControlGT cpsr
                 lt  = lessthan c
                 eq  = equal c
                 gt  = greaterthan c
                 b   = getControlB cpsr
                 i   = getControlI cpsr
                 c_   = getControlC cpsr
            in ("\nLT=" ++ show (lt', lt) ++ "\nEQ=" ++ show (eq', eq) ++ "\nGT=" ++ show (gt', gt) ++
                "\nB=" ++ show b ++ ", I=" ++ show i ++ ", C=" ++ show c_ ++ "\nBACK=" ++ show (back c) )

wordToString
  :: Word32
  ->  String

wordToString word
  = do
    let c4 = fromIntegral ((word .&. 0xFF000000) `shift` (-24))
    let c3 = fromIntegral ((word .&. 0xFF0000) `shift` (-16))
    let c2 = fromIntegral ((word .&. 0xFF00) `shift` (-8))
    let c1 = fromIntegral (word .&. 0xFF)
    if c1 == 0
         then ""
         else if c2 == 0
                then [chr c1]
                else if c3 == 0
                       then [chr c1, chr c2]
                       else if c4 == 0
                              then [chr c1, chr c2, chr c3]
                              else [chr c1, chr c2, chr c3, chr c4]


instance PartialOrd Control where
  cmp a b = if a == b then Just EQ else Nothing

instance PartialOrd Value where
  cmp Bottom Bottom = Just EQ
  cmp Bottom _  =  Just LT
  cmp _ Bottom  =  Just GT
  CtrVal v1 `cmp` CtrVal v2 = v1 `cmp` v2

  cmp a b = case (numericInterval a, numericInterval b) of
    (Just x, Just y) -> cmp x y
    _ -> Nothing


instance Lattice Control where
  bottom = Control { control = 0,
                     lessthan = Map.empty, equal = Map.empty, greaterthan = Map.empty,
                     back = Map.empty, lower = Map.empty, higher = Map.empty,
                     lowersame = Map.empty, highersame = Map.empty }
  join a b = Control { control = let or = (control a) .|. (control b)
                                     and = (control a) .&. (control b)
                                     i = getControlI and
                                     or' = if i == 0 then clearControlI or else setControlI or
                                 in or',
                       lower = common (lower a) (lower b),
                       lowersame = common (lowersame a) (lowersame b),
                       higher = common (higher a) (higher b),
                       highersame = common (highersame a) (highersame b),
                       lessthan = common (lessthan a) (lessthan b),
                       equal = common (equal a) (equal b),
                       greaterthan = common (greaterthan a) (greaterthan b),
                       back = common (back a) (back b) }
    -- An absent saved projection imposes no restriction on that register.
    -- A union must not import a restriction from just one alternative.
    where common = Map.intersectionWith join

  meet a b = Control { control = let or = (control a) .&. (control b)
                                     and = (control a) .&. (control b)
                                     i = getControlI and
                                     or' = if i == 0 then clearControlI or else setControlI or
                                 in or',
                       lower = meet (lower a) (lower b),
                       lowersame = meet (lowersame a) (lowersame b),
                       higher = meet (higher a) (higher b),
                       highersame = meet (highersame a) (highersame b),
                       lessthan = meet (lessthan a) (lessthan b),
                       equal = meet (equal a) (equal b),
                       greaterthan = meet (greaterthan a) (greaterthan b),
                       back = meet (back a) (back b) }


instance Lattice Value where
  bottom = Bottom
  join Bottom a = a
  join a Bottom = a
  join (CtrVal a) (CtrVal b) = CtrVal (join a b)
  join a b = numericUnion a b

  meet Bottom _ = Bottom
  meet _ Bottom = Bottom
  meet (CtrVal a) (CtrVal b) = CtrVal (meet a b)
  meet a b = let x = fromValue a; y = fromValue b
             in if disjoint x y then Bottom else numericIntersection a b (meet x y)

numericUnion a b = let bounds = join (fromValue a) (fromValue b)
                  in bounds `seq` case (a,b) of
    _ | a == b -> a
    (MemVal (_,xs), MemVal (_,ys)) -> MemVal (bounds, nub (xs ++ ys))
    (ConVal _, ConVal _) -> ConVal bounds
    (BackVal _, BackVal _) -> BackVal bounds
    (PtrVal _, PtrVal _) -> PtrVal bounds
    (PcVal _, PcVal _) -> PcVal bounds
    (LrVal _, LrVal _) -> LrVal bounds
    (SpVal _, SpVal _) -> SpVal bounds
    _ -> RegVal bounds

numericIntersection a b bounds = case (a,b) of
  _ | a == b -> a
  (MemVal (_,xs), MemVal (_,ys)) -> MemVal (bounds, nub (xs ++ ys))
  (MemVal (_,xs), _) -> MemVal (bounds,xs)
  (_, MemVal (_,ys)) -> MemVal (bounds,ys)
  _ -> RegVal bounds

-- Register alternatives have a different Bottom contract from infeasible
-- guard projections: an uninitialized value cannot disappear when another
-- path initializes that register.  This operation is not a sequential write.
joinRegisterValue :: Value -> Value -> Value
joinRegisterValue Bottom Bottom = Bottom
joinRegisterValue Bottom (CtrVal c) = CtrVal (unknownControl c)
joinRegisterValue (CtrVal c) Bottom = CtrVal (unknownControl c)
joinRegisterValue Bottom value = fromValue value `seq` fullWord
joinRegisterValue value Bottom = fromValue value `seq` fullWord
joinRegisterValue a b = join a b

fullWord = RegVal (fromInteger min_value, fromInteger max_value)

-- These are analyzer comparison possibilities, not an arbitrary concrete ARM
-- status register.  B/C are external traversal routing metadata.  Unknown
-- comparison information allows all relations and must not mark a live path I.
unknownControl known = (bottom :: Control)
  { control = foldl setBit routing [31,30,29,25,24] }
  where routing = control known .&. (bit 28 .|. bit 27)



-- | The container Registers indexed by the RegisterName
data Registers
  = Registers (Array.Array RegisterName Value) deriving (Eq)

-- | Order relation over the Register domain
instance Ord Registers where
  compare (Registers a) (Registers b)
    | bounds a /= bounds b = error "VALUE UNKNOWN: different register-file bounds"
    | a == b = EQ
    | all (uncurry included) pairs = LT
    | all (uncurry (flip included)) pairs = GT
    | otherwise = error "VALUE UNKNOWN: incomparable register files"
    where
      pairs = zip (elems a) (elems b)
      included Bottom Bottom = True
      included Bottom _ = False
      included _ Bottom = False
      included x y = le x y == Just True


-- | Generic lattice closure for the Registers container
binaryRegisterOp (Registers a) (Registers b) f
  | bounds a /= bounds b = error "VALUE UNKNOWN: different register-file bounds"
  | otherwise = Registers $ array (bounds a)
      [(register, f (a ! register) (b ! register)) | register <- indices a]


-- | Wrapper Lattice instance for the container Registers
instance Lattice Registers where
   bottom
     =  Registers $ Array.listArray (R0, CPSR) (repeat Bottom)
   join a b
     = binaryRegisterOp a b joinRegisterValue




-- | Lattice for the Stubs
instance Lattice Stubs where
  bottom
    = Map.empty
  join a b
    = Map.unionWith join a b
  meet a b
    = Map.intersectionWith meet a b




-- | Resolve name synonyms between RegisterNames
resolve FP =  R11
resolve SL =  R10
resolve IP =  R12
resolve SP =  R13
resolve LR =  R14
resolve PC =  R15
resolve r  =  r


-- | Get the value of the RegisterName inside the Registers container
getReg
  :: Registers
  -> RegisterName
  -> Value

getReg (Registers regs) regName
    = regs ! (resolve regName)


-- | Get the value of the RegisterName inside the Stubs container
getRegStub
  :: Stubs
  -> RegisterName
  -> Value

getRegStub stub regName
  = if  Map.member (resolve regName) stub
        then  stub Map.! (resolve regName)
        else  error $ "not found in stub's map " ++ show regName


-- | Set the Register value into the position RegisterName inside the Registers container
setReg
  :: Registers
  -> RegisterName
  -> Value
  -> Registers

setReg (Registers regs) regName regVal
  = Registers $ regs // [(resolve regName, regVal)]

setReg' regs (name,value) = setReg regs name value

-- | Set the Register value into the position RegisterName inside the Stubs container
setRegStub
  :: Stubs
  -> RegisterName
  -> Value
  -> Stubs

setRegStub stub regName regVal
  = Map.insert (resolve regName) regVal stub


-- | IO version of the CPSR flags
showCPSRFlags regs
  = do let lt =  cpsrGetLT regs
           eq =  cpsrGetEQ regs
           gt =  cpsrGetGT regs
           b  =  cpsrGetB regs
       putStr ("LT=" ++ show lt ++ " EQ=" ++ show eq ++ " GT=" ++ show gt ++ " B=" ++ show b)


-- | The LT flag is set to the bit 31
cpsrGetLT = cpsrGet 31
cpsrSetLT = cpsrSet 31
cpsrClearLT = cpsrClear 31

getControlLT = getControlBit 31
setControlLT = setControlBit 31
clearControlLT = clearControlBit 31

-- | The EQ flag is set to the bit 30
cpsrGetEQ = cpsrGet 30
cpsrSetEQ = cpsrSet 30
cpsrClearEQ = cpsrClear 30

getControlEQ = getControlBit 30
setControlEQ = setControlBit 30
clearControlEQ = clearControlBit 30

-- | The GT flag is set to the bit 29
cpsrGetGT = cpsrGet 29
cpsrSetGT = cpsrSet 29
cpsrClearGT = cpsrClear 29

getControlGT = getControlBit 29
setControlGT = setControlBit 29
clearControlGT = clearControlBit 29


-- | The B flag is set to the bit 28
cpsrGetB = cpsrGet 28
cpsrSetB = cpsrSet 28
cpsrClearB = cpsrClear 28

getControlB = getControlBit 28
setControlB = setControlBit 28
clearControlB = clearControlBit 28


-- | The C flag is set to the bit 27
cpsrGetC = cpsrGet 27
cpsrSetC = cpsrSet 27
cpsrClearC = cpsrClear 27

getControlC = getControlBit 27
setControlC = setControlBit 27
clearControlC = clearControlBit 27

-- | The I flag is set to the bit 26
cpsrGetI = cpsrGet 26
cpsrSetI = cpsrSet 26
cpsrClearI = cpsrClear 26

getControlI = getControlBit 26
setControlI = setControlBit 26
clearControlI = clearControlBit 26


-- | The LO flag is set to the bit 25
cpsrGetLO = cpsrGet 25
cpsrSetLO = cpsrSet 25
cpsrClearLO = cpsrClear 25

getControlLO = getControlBit 25
setControlLO = setControlBit 25
clearControlLO = clearControlBit 25


-- | The HI flag is set to the bit 24
cpsrGetHI = cpsrGet 24
cpsrSetHI = cpsrSet 24
cpsrClearHI = cpsrClear 24

getControlHI = getControlBit 24
setControlHI = setControlBit 24
clearControlHI = clearControlBit 24

-- | Get the control bit stored in the position Int from the CPSR register
cpsrGet
  :: Int
  -> Registers
  -> Word32

cpsrGet bit regs
  = do let  getBit = \c -> if c `testBit` bit then 1 else 0
       let  r  = getReg regs CPSR
       case r of
            CtrVal c -> getBit $ control c

-- | Get the control bit stored in the position Int directly from the CPSR word
getControlBit
  :: Int
  -> Word32
  -> Word32

getControlBit bit cpsr
  = if cpsr `testBit` bit then 1 else 0


-- | Set the control bit stored in the position Int into the container's CPSR register
cpsrSet
  :: Int
  -> Registers
  -> Registers

cpsrSet bit regs
  = do let r = getReg regs CPSR
       case r of
            CtrVal c ->  let cpsr = control c
                             c' = c {control = cpsr `setBit` bit}
                        in setReg regs CPSR (CtrVal c')

-- | Set the control bit stored in the position Int directly into the CPSR word
setControlBit
  :: Int
  -> Word32
  -> Word32

setControlBit bit cpsr
  = cpsr `setBit` bit


-- | Clear the control bit stored in the position Int from the container's CPSR register
cpsrClear
  :: Int
  -> Registers
  -> Registers

cpsrClear bit regs
  = do let r  = getReg regs CPSR
       case r of
            CtrVal c ->  let cpsr = control c
                             c' = c { control = cpsr `clearBit` bit }
                        in setReg regs CPSR (CtrVal c')

-- | Clear the control bit stored in the position Int directly from the CPSR word
clearControlBit
  :: Int
  -> Word32
  -> Word32

clearControlBit bit cpsr
  = cpsr `clearBit` bit


-- | Get the the interval above the interval provided
above
  :: Value
  -> Value

above (RegVal (l,_))
  = RegVal (l, fromIntegral max_value :: Word32)
above Bottom
  = Bottom

-- | Get the the interval below the interval provided
below
  :: Value
  -> Value

below (RegVal (_,u))
  = RegVal (fromIntegral min_value :: Word32, u)
below Bottom
  = Bottom


-- | Get the state of the control bits associated with to each RegisterName
cpsrGetByName R0 = getControlBit 27
cpsrGetByName R1 = getControlBit 26
cpsrGetByName R2 = getControlBit 25
cpsrGetByName R3 = getControlBit 24
cpsrGetByName R4 = getControlBit 23
cpsrGetByName R5 = getControlBit 22
cpsrGetByName R6 = getControlBit 21
cpsrGetByName R7 = getControlBit 20
cpsrGetByName R8 = getControlBit 19
cpsrGetByName R9 = getControlBit 18
cpsrGetByName R10 = getControlBit 17
cpsrGetByName R11 = getControlBit 16
cpsrGetByName R12 = getControlBit 15
cpsrGetByName R13 = getControlBit 14
cpsrGetByName R14 = getControlBit 13
cpsrGetByName R15 = getControlBit 12
cpsrGetByName CPSR = getControlBit 11

-- | Clear the state of the control bits associated with to each RegisterName
cpsrClearByName R0 = clearControlBit 27
cpsrClearByName R1 = clearControlBit 26
cpsrClearByName R2 = clearControlBit 25
cpsrClearByName R3 = clearControlBit 24
cpsrClearByName R4 = clearControlBit 23
cpsrClearByName R5 = clearControlBit 22
cpsrClearByName R6 = clearControlBit 21
cpsrClearByName R7 = clearControlBit 20
cpsrClearByName R8 = clearControlBit 19
cpsrClearByName R9 = clearControlBit 18
cpsrClearByName R10 = clearControlBit 17
cpsrClearByName R11 = clearControlBit 16
cpsrClearByName R12 = clearControlBit 15
cpsrClearByName R13 = clearControlBit 14
cpsrClearByName R14 = clearControlBit 13
cpsrClearByName R15 = clearControlBit 12
cpsrClearByName CPSR = clearControlBit 11

-- | Set the state of the control bits associated with to each RegisterName
cpsrSetByName R0 = setControlBit 27
cpsrSetByName R1 = setControlBit 26
cpsrSetByName R2 = setControlBit 25
cpsrSetByName R3 = setControlBit 24
cpsrSetByName R4 = setControlBit 23
cpsrSetByName R5 = setControlBit 22
cpsrSetByName R6 = setControlBit 21
cpsrSetByName R7 = setControlBit 20
cpsrSetByName R8 = setControlBit 19
cpsrSetByName R9 = setControlBit 18
cpsrSetByName R10 = setControlBit 17
cpsrSetByName R11 = setControlBit 16
cpsrSetByName R12 = setControlBit 15
cpsrSetByName R13 = setControlBit 14
cpsrSetByName R14 = setControlBit 13
cpsrSetByName R15 = setControlBit 12
cpsrSetByName CPSR = setControlBit 11

-- | Show the contents of the RegisterName flags inside the control word
showRegisterFlags :: Word32 -> String
showRegisterFlags cpsr
  = let r0 = cpsrGetByName R0 cpsr
        r1 = cpsrGetByName R1 cpsr
        r2 = cpsrGetByName R2 cpsr
        r3 = cpsrGetByName R3 cpsr
        r4 = cpsrGetByName R4 cpsr
        r5 = cpsrGetByName R5 cpsr
        r6 = cpsrGetByName R6 cpsr
        r7 = cpsrGetByName R7 cpsr
        r8 = cpsrGetByName R8 cpsr
        r9 = cpsrGetByName R9 cpsr
        r10 = cpsrGetByName R10 cpsr
        r11 = cpsrGetByName R11 cpsr
        r12 = cpsrGetByName R12 cpsr
        r13 = cpsrGetByName R13 cpsr
        r14 = cpsrGetByName R14 cpsr
        r15 = cpsrGetByName R15 cpsr
        c = cpsrGetByName CPSR cpsr
        p = r0:r1:r2:r3:r4:r5:r6:r7:r8:r9:r10:r11:r12:r13:r14:r15:c:[]
        p' = [ x | x <- p, x == 1 ]
    in show p

