-----------------------------------------------------------------------------
--
-- Module      :  Analyzer.LRU
-- Copyright   :
-- License     :  AllRightsReserved
--
-- Maintainer  :  Vítor Rodrigues
-- Stability   :
-- Portability :
-- Email       :  vitor.gabriel.rodrigues@gmail.com
-- |
--
-----------------------------------------------------------------------------
{-# LANGUAGE CPP #-}
module Analyzer.LRU where

import Arm.Decoder

import qualified Data.Map as Map
import qualified Data.List as List
import Data.Foldable (toList)
import Data.Word
import qualified Data.Sequence as Seq
import Data.List (findIndex)


class LRUCache a where
   bottomLRU :: a
   mergeBoxLRU :: a -> a -> (Int -> Int -> Bool) -> ([Address] -> [Address] -> [Address]) -> a

type Address = Word32
type WordAddress = Address
type ByteAddress = Address

type CacheLine = (Address, OpCode)

type Cache = Seq.Seq [CacheLine]

data Class = Hit Int | Miss deriving (Show)

data OpCode = OpCode Word64
            | BottomW deriving (Eq, Ord)

instance Show OpCode where
         show (OpCode a) =  show a
         show BottomW  = "_|_"


data CacheLevel = L1 | L2 deriving Show
cacheSize L1 = 1024
cacheSize L2 = 0
emptyCache level = Seq.fromList (List.take (cacheSize level) (List.repeat []) )

data L2Box = L2Box Cache deriving (Ord, Eq)
data L1Box = L1Box Cache deriving (Ord, Eq)

instance Show L1Box where
  show (L1Box l) =  show (CacheWrapper l)

instance Show L2Box where
  show (L2Box l) =  show (CacheWrapper l)

instance LRUCache L1Box where
         bottomLRU = (L1Box $ emptyCache L1)
         mergeBoxLRU a b _ _
           = let L1Box ca  = a
                 L1Box cb  = b
                 c' = mergeMustLRU ca cb
             in (L1Box c')

instance LRUCache L2Box where
         bottomLRU = (L2Box $ emptyCache L2)
         mergeBoxLRU a b _ _
            = let L2Box ca = a
                  L2Box cb = b
                  c' = mergeMustLRU ca cb
              in (L2Box c')


mergeLRU
  ::   Cache
      -> Cache
      -> (Int -> Int -> Bool)
      -> ([Address] -> [Address] -> [Address])
      -> IO Cache

-- The legacy parameters are retained for callers, but these boxes represent
-- must caches: joining always intersects residency and takes the older age.
mergeLRU cA cB _ _ = return (mergeMustLRU cA cB)

mergeMustLRU :: Cache -> Cache -> Cache
mergeMustLRU cA cB
  | Seq.length cA /= Seq.length cB = error "cannot join caches of different capacities"
  | otherwise = Map.foldlWithKey' insert empty common
  where
    entries cache = Map.fromList
      [(addr, (age, value)) | (age, line) <- zip [0..] (toList cache), (addr, value) <- line]
    common = Map.intersectionWith (,) (entries cA) (entries cB)
    empty = Seq.replicate (Seq.length cA) []
    insert cache addr ((ageA, valueA), (ageB, valueB))
      -- Different instruction contents cannot justify a known cached value.
      | valueA /= valueB = cache
      | otherwise = Seq.adjust ((addr, valueA) :) (max ageA ageB) cache


data CacheWrapper = CacheWrapper Cache
data CacheLineWrapper = CacheLineWrapper CacheLine

instance Show CacheWrapper where
   show (CacheWrapper c)
     =  let  c' = toList c
             ixs = [0 .. (length c') - 1]
             c'' = zip ixs c'
             c''' = filter (\ (i,set) -> set /= []) c''
             cache = List.map (\(i, set) -> show i ++ " => " ++ showLine set) c'''
             showLine [] = ""
             showLine set = show $ List.map (show . CacheLineWrapper) set
        in  unlines cache


instance Show CacheLineWrapper where
  show (CacheLineWrapper elem)
    =  case elem of
            (a, OpCode op) -> let Just i = Arm.Decoder.decode op
                             in formatStr2 35 ' ' ("[" ++ show (4*a) ++ "] " ++ show i)
            (a, BottomW)  -> "[" ++ show (4*a) ++ "] " ++ "Nothing"


formatStr2 places char str
  = let pad = places - (length str)
        fill = (take pad (repeat char))
    in [' '] ++ str ++ fill

access
  ::  Cache
      -> WordAddress
      -> Class

access cache addr
 = let ix = findIndex (hit addr) (toList cache)
    in case ix of
            Nothing -> Miss
            Just i -> Hit i

hit
  ::  WordAddress
      -> [CacheLine]
      -> Bool

hit addr coll
  =  let  map = Map.fromList coll
          addrs = Map.keys map
     in  List.elem addr addrs


