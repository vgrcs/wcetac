-- | Numeric word transformers. Intervals denote signed 32-bit words;
-- bitwise operations first overapproximate the possible bits, then take a
-- signed hull. No endpoint monotonicity of AND/OR/XOR is assumed.
module Analyzer.WordSemantics
  ( BitOperation(..), ShiftOperation(..), bitwiseWord, complementWord, clearBitsWord, shiftWord,
    registerShiftWord, multiplyLong ) where

import Data.Bits
import Data.Word
import Data.List (nub)
import Analyzer.ValueAbstraction (Interval, toInt32, machineRange)

data BitOperation = WordAnd | WordOr | WordXor deriving (Eq, Show)
data ShiftOperation = WordLSL | WordLSR | WordASR deriving (Eq, Show)

signedBounds :: Interval -> (Integer,Integer)
signedBounds (lo,hi)
  | toInt32 lo <= toInt32 hi = (toInt32 lo,toInt32 hi)
  | otherwise = error "SEMANTICS UNKNOWN: invalid signed word interval"

unsignedPieces :: Interval -> [(Word32,Word32)]
unsignedPieces interval = case signedBounds interval of
  (lo,hi) | lo < 0 && hi >= 0 -> [(0,fromInteger hi),(fromInteger lo,maxBound)]
          | otherwise -> [(fromInteger lo,fromInteger hi)]

-- Each unsigned interval has a common high-bit prefix. Every lower bit is
-- allowed to vary. A union intersects must-one bits and unions may-one bits.
knownBits :: Interval -> (Word32,Word32)
knownBits interval = foldl1 combine (map piece (unsignedPieces interval))
  where
    piece (lo,hi) =
      let delta = lo `xor` hi
          width = finiteBitSize delta - countLeadingZeros delta
          varying = (1 `shiftL` width) - 1
      in (lo .&. complement varying, hi .|. varying)
    combine (mustA,mayA) (mustB,mayB) = (mustA .&. mustB,mayA .|. mayB)

bitwiseWord :: BitOperation -> Interval -> Interval -> Interval
bitwiseWord operation left right =
  let (mustA,mayA) = knownBits left
      (mustB,mayB) = knownBits right
      (must,may) = case operation of
        WordAnd -> (mustA .&. mustB,mayA .&. mayB)
        WordOr -> (mustA .|. mustB,mayA .|. mayB)
        WordXor -> ((mustA .&. complement mayB) .|. (complement mayA .&. mustB),
                    (mayA .&. complement mustB) .|. (complement mustA .&. mayB))
      -- A possible sign bit makes the minimum negative; a sign bit that is
      -- not required makes the maximum nonnegative.
      lo = if testBit may 31 then setBit must 31 else must
      hi = if testBit must 31 then may else clearBit may 31
  in (lo,hi)

-- On signed two's-complement words, complement is exactly x |-> -1-x.
-- It reverses interval order without wrapping or losing precision.
complementWord :: Interval -> Interval
complementWord input =
  let (lo,hi) = signedBounds input
  in (fromInteger (-1-hi),fromInteger (-1-lo))

-- Compose the exact complement with the existing containing AND transformer;
-- bitwise AND itself is not monotone in numeric interval endpoints.
clearBitsWord :: Interval -> Interval -> Interval
clearBitsWord left right = bitwiseWord WordAnd left (complementWord right)

hull :: [Interval] -> Interval
hull [] = error "SEMANTICS UNKNOWN: empty word result"
hull intervals =
  let bounds = map signedBounds intervals
  in (fromInteger (minimum (map fst bounds)),fromInteger (maximum (map snd bounds)))

-- Counts here are decoded shift amounts, including the low-byte count of a
-- register-controlled shift. The frontend separately validates immediates.
shiftWord :: ShiftOperation -> Interval -> Integer -> Interval
shiftWord operation interval amount
  | amount < 0 || amount > 255 = error "SEMANTICS UNKNOWN: unsupported word shift amount"
  | otherwise = case signedBounds interval of
      (lo,hi) -> case operation of
        WordLSL | amount >= 32 -> (0,0)
                | otherwise -> machineRange (lo * 2^amount) (hi * 2^amount)
        WordASR -> let count = fromInteger (min 31 amount)
                   in (fromInteger (lo `shiftR` count),fromInteger (hi `shiftR` count))
        WordLSR | amount == 0 -> interval
                | amount >= 32 -> (0,0)
                | otherwise -> hull
                    [(lo' `shiftR` fromInteger amount,hi' `shiftR` fromInteger amount)
                    | (lo',hi') <- unsignedPieces interval]

registerShiftWord :: ShiftOperation -> Interval -> Interval -> Interval
registerShiftWord operation interval countInterval =
  let (lo,hi) = signedBounds countInterval
      -- At most 256 distinct low bytes, even for a full-word count interval.
      amounts | hi-lo >= 255 = [0..255]
              | otherwise = nub [value `mod` 256 | value <- [lo..hi]]
  in hull [shiftWord operation interval amount | amount <- amounts]

multiplyLong :: Interval -> Interval -> (Interval,Interval)
multiplyLong left right =
  let (a,b) = signedBounds left
      (c,d) = signedBounds right
      products = [a*c,a*d,b*c,b*d]
      lo = minimum products
      hi = maximum products
      lowWord = machineRange lo hi
      -- The signed 64-bit product cannot overflow. Its high word is signed
      -- floor division by 2^32, which is monotone over the product interval.
      highWord = (fromInteger (lo `div` 4294967296),fromInteger (hi `div` 4294967296))
  in (lowWord,highWord)
