module SourceLayoutTests (runSourceLayoutTests) where

import Control.Exception (SomeException, displayException, try)
import Control.Monad (forM_, unless)
import Data.Array ((!))
import Data.Bits (shiftL)
import Data.List (isInfixOf)
import Data.Word (Word32)
import Analyzer.Lattice (bottom)
import Analyzer.PipelineModel (WCET)
import Analyzer.ValueAbstraction (toInt32)
import Arm.Assembler
import Arm.CPU
import Arm.Instruction
import Arm.Loader (loadProgram)
import Arm.Memory
import Arm.Operand
import Arm.Program
import Arm.Register (fromValue)
import Arm.RegisterName

check :: String -> Bool -> IO ()
check label yes = unless yes (fail ("source layout regression: " ++ label))

source :: [String] -> String
source rest = unlines ([".text","main:","mov r0, #0"] ++ rest)

assemble :: String -> IO ([(String,(Word32,SectionType))],Program)
assemble text = asmString text >>= either pure fail

unknown :: String -> String -> IO ()
unknown label text = do
  outcome <- try (asmString text) :: IO (Either SomeException (Either ([(String,(Word32,SectionType))],Program) String))
  check label $ case outcome of
    Left err -> "UNKNOWN" `isInfixOf` displayException err
    Right (Right err) -> "UNKNOWN" `isInfixOf` err
    _ -> False

runSourceLayoutTests :: IO ()
runSourceLayoutTests = do
  (symbols,program) <- assemble (source
    [".data","packed:",".byte 1",".short 13090",".byte 68",
     "text:",".ascii \"A\\000\"",".space 2",".comm mem,4,16"])
  check "mixed widths reorder or resize source data"
    (lookup "packed" symbols == Just (4,Pointer 4) && constants program ==
      [(4,Word 0x44332201),(8,Word 65),(16,Word 0)])
  check "program footprint omits initialized data" (memorySize program == 20)
  check "common name mem must obey ordinary layout" (lookup "mem" symbols == Just (16,Pointer 16))
  (_,pointers) <- assemble (source
    ["pool:",".word first, second+4, second-4",".comm first,4,4",".comm second,8,8"])
  check "resolved pointers must hold addresses, not zero"
    (take 3 (constants pointers) == [(4,Word 16),(8,Word 28),(12,Word 20)])
  (_,offsets) <- assemble (source
    [".data",".word main+010, main+0x10, main+0b10"])
  check "relocations disagree with the source numeric notation"
    (constants offsets == [(4,Word 8),(8,Word 16),(12,Word 2)])
  (aligned,_) <- assemble (source
    [".data","before:",".byte 1",".align 4","after:",".word 3"])
  check "section base must satisfy its maximum alignment"
    (lookup "before" aligned == Just (16,Pointer 16) && lookup "after" aligned == Just (32,Pointer 32))
  (_,literal) <- assemble (unlines
    [".text","main:","ldr r0, pool+1","ldr r1, pool-1","pool:",".word 7"])
  check "literal offsets must use bytes, including negative offsets"
    (instructions literal == [Ldr (Reg R0) (Con 9),Ldr (Reg R1) (Con 7)])
  (_,entry) <- assemble (unlines
    [".text","helper:","mov r0, #0","main:",".fnstart",".save {lr}",
     ".pad #4",".setfp fp, sp, #4","mov r1, pc",".fnend"])
  check "metadata changed instruction addresses"
    (origin entry == 4 && length (instructions entry) == 2)
  -- For every partial width, compare the interval hull with independently
  -- assembled completions of the missing high bytes. No implicit ASCII NUL.
  forM_ [1..4] $ \count -> do
    (_,partial) <- assemble (source [".data",".ascii \"" ++ take count "ABCD" ++ "\""])
    cpu <- loadProgram partial (bottom :: CPU WCET)
    let DataMem memoryWords = datam (memory cpu)
        (lo,hi) = fromValue (memoryWords ! 1)
        fixed = sum [fromIntegral n `shiftL` (8*i) | (i,n) <- zip [0..] (take count [65,66,67,68])] :: Word32
        free = sum [255 `shiftL` (8*i) | i <- [count..3]] :: Word32
    check "partial initialized bytes did not retain unspecified storage"
      (lo == (if count == 4 then fixed else fixed+0x80000000) &&
       hi == (if count == 4 then fixed else fixed+free-0x80000000))
    forM_ [0,1,127,128,255] $ \fill -> do
      let completion = fixed + sum [fill `shiftL` (8*i) | i <- [count..3]]
      check "partial-word concretization excludes a source byte completion"
        (toInt32 lo <= toInt32 completion && toInt32 completion <= toInt32 hi)
  forM_
    [ ("unresolved pointer", source [".data",".word missing"])
    , ("duplicate label", source ["main:","mov r1, #1"])
    , ("duplicate common", source [".comm x,4,4",".comm x,4,4"])
    , ("interleaved text pool", source ["pool:",".word 2","mov r1, #1"])
    , ("text alignment gap", source [".align 3","mov r1, #1"])
    , ("unknown directive", source [".org 100"])
    , ("oversized byte", source [".data",".byte 256"])
    , ("oversized space", source [".data",".space 4294967296"])
    , ("negative size", source [".data",".space -1"])
    , ("symbol arithmetic", source [".data",".word main*2"])
    , ("branch into pool", unlines [".text","main:","b pool","pool:",".word 0"])
    , ("common alignment", source [".comm x,4,3"])
    ] $ uncurry unknown
  putStrLn "Source layout checks passed (byte order, widths, escapes, partial-word containment, alignment, relocation, metadata and unsupported layouts)."
