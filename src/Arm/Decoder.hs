----------------------------------------------------------------------
-- FILE:              Decoder.hs
-- DATE:              03/05/2001
-- PROJECT:           HARM (was VARM (Virtual ARM)), for CSE240 Spring 2001
-- LANGUAGE PLATFORM: HUGS
-- OS PLATFORM:       RedHat Linux 6.2
-- AUTHOR:            Jeffrey A. Meunier
-- EMAIL:             jeffm@cse.uconn.edu
-- MAINTAINER:        Alex Mason
-- EMAIL:             axman6@gmail.com
----------------------------------------------------------------------



module Arm.Decoder
  ( decode, splitWord )
where



----------------------------------------------------------------------
-- Standard libraries.
----------------------------------------------------------------------
import Data.Bits hiding (And)
import Data.Int
import Data.Maybe
import Debug.Trace
import Data.Word



----------------------------------------------------------------------
-- Local libraries.
----------------------------------------------------------------------
import Arm.Instruction
import Arm.Operand
import Arm.RegisterName



----------------------------------------------------------------------
-- Decode a word into an instruction.
----------------------------------------------------------------------
decode
  :: Word64
  -> Maybe Instruction

decode word
  = let bits = splitWord word
        bit x = splitWord word (x, x)
        destReg = nthReg (bits (15, 12))
        firstOp = nthReg (bits (19, 16))
        op2 = case (bit 35, bit 34, bit 33, bit 32, bit 25) of
                (0,0,0,0,0)  -- register
                  -> Just (Reg (nthReg (bits (3, 0))))
                (0,0,0,0,1)  -- (16 truncated to 11) 8-bit immediate
                  -> let c = fromIntegral (bits (11, 0))
                    in Just (Con c)
                (0,0,0,1,0)
                  -> let r = nthReg (bits (3, 0))
                         off = bits (9, 4)
                    in Just (ArithShiftL r (fromIntegral off))
                (0,0,1,1,0)
                  -> let r = nthReg (bits (3, 0))
                         off = bits (9, 4)
                    in Just (ArithShiftR r (fromIntegral off))
                (0,1,0,1,0)
                  -> let r = nthReg (bits (3, 0))
                         off = bits (9, 4)
                    in Just (BinShiftL r (fromIntegral off))
                (0,1,1,1,0)
                  -> let r = nthReg (bits (3, 0))
                         off = bits (9, 4)
                    in Just (BinShiftR r (fromIntegral off))
                (1,0,0,1,0)
                  -> let r1 = nthReg (bits (3, 0))
                         r2 = nthReg (bits (7, 4))
                    in Just (ArithRegShiftL r1 r2)
                (1,0,1,1,0)
                  -> let r1 = nthReg (bits (3, 0))
                         r2 = nthReg (bits (7, 4))
                    in Just (ArithRegShiftR r1 r2)
                _ -> Nothing

    in case bits (27, 24) of
         0xF -> let s = fromIntegral (bits (23, 0))
               --in Just (Swi (Con (convertWordToInt s)))
               in Just (Swi (Con s))
         _   -> case bits (27, 25) of
                  0x4 -> decodeMReg word firstOp -- multiple register transfer
                  0x5 -> decodeBranch word
                  0x6 -> decodeConst word
                  _   -> case (bits (27, 26)) of
                           0x0 -> decodeMulOrDp word destReg firstOp op2
                           0x1 -> decodeDataTrans word destReg
                           _ -> Nothing


----------------------------------------
decodeConst word
  = let bits = splitWord word
        key = (bits (13, 9), bits (22, 14))
        cycles = Con (fromIntegral (bits (8, 0)))
        constructors =
          [ ((1, 1), Printf), ((1, 2), PThreadCreate), ((1, 3), PThreadExit)
          , ((1, 4), Exit), ((1, 5), PthreadMutexLock), ((1, 6), PthreadCondWait)
          , ((1, 7), PthreadMutexUnlock), ((1, 8), PthreadMutexDestroy)
          , ((1, 9), PthreadCondSignal), ((1, 10), PthreadMutexattrInit)
          , ((1, 11), PthreadMutexattrSetpshared), ((1, 12), PthreadMutexInit)
          , ((1, 13), PthreadMutexattrDestroy)
          , ((2, 1), ShmOpen), ((2, 2), ShmUnlink), ((2, 3), Ftruncate)
          , ((2, 4), Mmap), ((2, 5), Munmap)
          , ((3, 1), Fork), ((3, 2), Waitpid), ((3, 3), Generic)
          ]
    in fmap ($ cycles) (lookup key constructors)

----------------------------------------
decodeMulOrDp word destReg firstOp op2
  = let bits = splitWord word
        bit x = splitWord word (x, x)
    in case (bits (27, 21), bits (35, 32), bit 7, bit 4) of
         (0, 0, 1, 1)
           -> let rm = nthReg (bits (3, 0)) --snd
                  rd = nthReg (bits (19, 16)) --fst
                  rs = nthReg (bits (11, 8)) --
              in Just (Mul (Reg rd) (Reg rm) (Reg rs))
         (0, 0, 1, 0)
           -> let rm = nthReg (bits (3, 0)) --snd
                  rd = nthReg (bits (19, 16)) --fst
                  rs = nthReg (bits (11, 8))
              in Just (SMul (Reg rd) (Reg rm) (Reg rs) (Reg destReg))
         _ -> op2 >>= \operand -> decodeDataProc (bits (24, 21)) destReg firstOp operand word


convertWordToInt :: Word32 -> Int32
convertWordToInt w
  = let w' = fromIntegral w
    in if w' > 32767
          then w' - 65536
          else w'
             -- if  offset > 8388607 -- this is 2^23 - 1
             --        then offset - 16777216 -- this is  2^24
             --        else offset

----------------------------------------
decodeBranch word
  = let link = splitWord word (24, 24)
        offset = fromIntegral (splitWord word (23, 0))
        offset' = if offset > 32767
                    then offset - 65536
                    else offset
             -- if  offset > 8388607 -- this is 2^23 - 1
             --        then offset - 16777216 -- this is  2^24
             --        else offset




            -- if offset > 32767
            --         then offset - 65536
            --         else offset



        cond = splitWord word (31, 28)
    in case link of
         0x0
           -> case cond of
                0x6 -> Just (Beq (Rel offset'))
                0x1 -> Just (Bne (Rel offset'))
                0x9 -> Just (Bls (Rel offset'))
                0xA -> Just (Bge (Rel offset'))
                0xB -> Just (Blt (Rel offset'))
                0xC -> Just (Bgt (Rel offset'))
                0xD -> Just (Ble (Rel offset'))
                0xE -> Just (B (Rel offset'))
                _   -> Nothing
         0x1
           -> case cond of
                0xE -> Just (Bl (Rel offset'))
                _   -> Nothing

----------------------------------------
decodeDataProc opcode destReg firstOp op2 word
  = let bits = splitWord word
        bit x = splitWord word (x, x)
    in case opcode of
       0x08 -> Just (And (Reg destReg) (Reg firstOp) op2)
       0x01 -> Just (Eor (Reg destReg) (Reg firstOp) op2)
       0x02 -> Just (Sub (Reg destReg) (Reg firstOp) op2)
       0x03 -> Just (Rsb (Reg destReg) (Reg firstOp) op2)
       0x04 -> Just (Add (Reg destReg) (Reg firstOp) op2)
       0x0A -> Just (Cmp (Reg destReg) op2)
       0x0C -> Just (Orr (Reg destReg) (Reg firstOp) op2)
       0x0D -> case (bits (31,28)) of
                    (0x0) -> Just (Mov (Reg destReg) op2)
                    (0xB) -> Just (Movlt (Reg destReg) op2)
                    (0x1) -> Just (Movne (Reg destReg) op2)
                    (0x6) -> Just (Moveq (Reg destReg) op2)
                    (0x9) -> Just (Movls (Reg destReg) op2)
                    (0x8) -> Just (Movhi (Reg destReg) op2)
                    (0xA) -> Just (Movge (Reg destReg) op2)
                    _ -> Nothing
       0x05 -> Just (Mvn (Reg destReg) op2)
       0x06 -> Just (Adr (Reg destReg) op2)
       0x0E -> Just (Bic (Reg destReg) (Reg firstOp) op2)
       _    -> Nothing

----------------------------------------
decodeMReg word firstOp
  = let bits = splitWord word
        bit x = splitWord word (x, x)
        instr = case (bit 39, bit 20) of
                     (0x0, 0x0) -> Just Ldmfd
                     (0x0, 0x1) -> Just Stmfd
                     (0x1, 0x1) -> Just Stmia
                     _ -> Nothing
        rn = case (bit 21) of
               0x0 -> Reg firstOp
               0x1 -> (Aut (Reg firstOp))
        regList 0 _ = []
        regList n regNum
          | odd n  = (nthReg regNum) : (regList (n `div` 2) (regNum + 1))
          | even n = regList (n `div` 2) (regNum + 1)
        regs = regList (fromIntegral (bits (15, 0))) 0
    in fmap (\constructor -> constructor rn (Mrg regs)) instr


----------------------------------------
decodeDataTrans word destReg
  = let bits = splitWord word
        bit x = splitWord word (x, x)
        instr = case (bit 25, bit 22, bit 20) of
                  (0, 0, 0) -> Ldrb
                  (0, 0, 1) -> Strb
                  (0, 1, 0) -> Ldr
                  (0, 1, 1) -> Str
                  (1, 0, 0) -> Ldrh
                  (1, 0, 1) -> Strh
                  (1, 1, 0) -> Ldrsh
                  (1, 1, 1) -> Strsh
        baseReg = nthReg (bits (19, 16))
        offset = bits (11, 0)
        neg = bit 36
        addrMode = (bit 23, bit 21, bit 24)
        op2 = case addrMode of
                (0,0,0) -> if offset == 0
                             then Just (Ind baseReg)
                             else if neg == 0x00
                                     then Just (Bas baseReg (fromIntegral offset))
                                     else Just (Bas baseReg (-(fromIntegral offset)))
                (0,0,1) -> let addr = (bits (11, 0))
                          in Just (Con (fromIntegral addr))
                (0,1,0) -> if neg == 0x00
                             then Just (Aut (Bas baseReg (fromIntegral offset)))
                             else Just (Aut (Bas baseReg (-(fromIntegral offset))))
                (0,1,1) -> if neg == 0x00
                             then Just (Pos (Ind baseReg) (fromIntegral offset))
                             else Just (Pos (Ind baseReg) (-(fromIntegral offset)))
                (1,0,0) -> let offset_ = bits (7, 0)
                               shiftReg = nthReg (bits (11, 8))
                          in if bit 37 == 0x00
                                then
                                Just $ BasShift baseReg  (ArithShiftL shiftReg (fromIntegral offset_))
                                else Just $ BasShift baseReg  (ArithShiftR shiftReg (fromIntegral offset_))
                (1,0,1) -> let shiftReg = nthReg (bits (11, 8))
                          in Just $ BasShift baseReg (Reg shiftReg)
                (1,1,1) -> let offset_ = bits (7, 0)
                               shiftReg = nthReg (bits (11, 8))
                          in if bit 37 == 0x00
                                then Just $ BasShift baseReg  (BinShiftL shiftReg (fromIntegral offset_))
                                else Just $ BasShift baseReg  (BinShiftR shiftReg (fromIntegral offset_))
                _ -> Nothing

     in op2 >>= (\op2' -> Just (instr (Reg destReg) op2'))

----------------------------------------------------------------------
-- Split a word into fields.
----------------------------------------------------------------------
splitWord
  :: Word64
  -> (Int, Int)
  -> Word64

splitWord word (hi, lo)
  = let mask = (2 ^ (hi - lo + 1) - 1) `shiftL` lo
    in (word .&. mask) `shiftR` lo



----------------------------------------------------------------------
-- eof
----------------------------------------------------------------------
