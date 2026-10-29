module SourceParserTests (runSourceParserTests) where

import Control.Monad (forM_, unless)
import Data.Char (chr)

import Arm.Instruction
import Arm.Operand
import Arm.ParseLib (int, nat, papply)
import Arm.Parser
import Arm.Program
import Arm.RegisterName

check :: String -> Bool -> IO ()
check label condition = unless condition (fail ("source parser regression: " ++ label))

parseAll :: String -> Maybe [ParseElement]
parseAll source = case papply pProgram source of
  [(elements,"")] -> Just elements
  _ -> Nothing

instructionsOf :: [ParseElement] -> [Instruction]
instructionsOf elements = [instruction | Instruction instruction <- elements]

testStatements :: IO ()
testStatements = do
  let source = unlines
        ["@ Arbitrary compiler comment, including punctuation: @ ; # \""
        ,".text", ".global main", "main: mov r0, #1 @ first instruction"
        ,".save {r4, lr}", ".pad #8", ".setfp fp, sp, #4"
        ,"add r0, r0, #2; mov pc, lr @ second statement on the same line"
        ,".size main, .-main"]
  case parseAll source of
    Just elements -> do
      check "comments or unwind metadata occupy instruction addresses"
        (instructionsOf elements ==
          [Mov (Reg R0) (Con 1), Add (Reg R0) (Reg R0) (Con 2), Mov (Reg PC) (Reg LR)])
      check "unwind metadata was discarded before layout admission"
        ([name | DotProp name _ <- elements, name `elem` [".save",".pad",".setfp"]]
          == [".save",".pad",".setfp"])
      check "flat source order lost the entry symbol"
        ([name | Symbol name <- elements] == ["main"])
    Nothing -> fail "ordinary compiler comments or metadata did not parse"
  check "EOF after an instruction requires a fictitious trailing newline"
    (case parseAll "main: mov r0, #1" of
      Just elements -> instructionsOf elements == [Mov (Reg R0) (Con 1)]
      _ -> False)
  check "CRLF or trailing horizontal whitespace changes parsing"
    (case parseAll "main:\r\n\tmov pc, lr\r\n \t" of
      Just elements -> instructionsOf elements == [Mov (Reg PC) (Reg LR)]
      _ -> False)
  check "bare directive gained a fabricated argument"
    (case parseAll ".text\n" of Just [DotProp ".text" []] -> True; _ -> False)
  forM_ ["mov r0, r1, r2, r3", "mov r0, #1 garbage", "mov\nr0, #1"
        ,"main: mov r0, #1; unrecognized r0", ".word 1,"
        ,"mov r0, #0b", "mov r0, #0x", "mov r0, #09", "mov r0, #4294967296"
        ,"mov r0, #-2147483649"
        ,"stmia r0, {r3-r1, r4}"] $ \invalid ->
    check ("source text silently truncated or altered: " ++ invalid)
      (case parseAll (invalid ++ "\n") of Nothing -> True; _ -> False)

testLiterals :: IO ()
testLiterals = do
  let bytes = "a\n\r\t\b\f\\\"" ++ [chr 65,chr 66,chr 0] ++ "@;"
  check "quoted escapes or comment markers changed emitted bytes"
    (case parseAll ".ascii \"a\\n\\r\\t\\b\\f\\\\\\\"\\101\\x42\\0@;\"\n" of
      Just [DotProp ".ascii" [String actual]] -> actual == bytes
      _ -> False)
  forM_ [".ascii \"bad\\q\"", ".ascii \"\\400\"", ".ascii \"\\x100\""
        ,".ascii \"\\a\"", ".ascii \"\\v\""
        ,".ascii \"\233\"", ".byte '\233'"
        ,".ascii \"unterminated", ".ascii \"one\ntwo\"", ".byte '\\q'"
        ,".ascii unquoted", ".asciz unquoted", ".word \"symbol\""] $ \invalid ->
    check ("invalid byte string accepted: " ++ invalid)
      (case parseAll (invalid ++ "\n") of Nothing -> True; _ -> False)
  check "GNU numeric string escapes changed their byte values"
    (case parseAll ".ascii \"\\008\\009\\089\\099\\X41\"\n" of
      Just [DotProp ".ascii" [String actual]] -> map fromEnum actual == [8,9,73,81,65]
      _ -> False)
  check "non-ASCII bytes cannot be supplied by explicit escapes"
    (case parseAll ".ascii \"\\351\\xff\"\n" of
      Just [DotProp ".ascii" [String actual]] -> map fromEnum actual == [233,255]
      _ -> False)
  check "numeric input overflowed before layout validation"
    (case parseAll ".word 18446744073709551616, -18446744073709551616, 0xff, 0b101\n" of
      Just [DotProp ".word" values] -> values ==
        [Int 18446744073709551616, Int (-18446744073709551616), Word 255, Word 5]
      _ -> False)
  check "word operand signed notation changed"
    (case parseAll "mov r0, #-1\n" of
      Just elements -> instructionsOf elements == [Mov (Reg R0) (Con 0xffffffff)]
      _ -> False)
  check "leading-zero literal changed from octal to decimal"
    (case parseAll ".word 010\nmov r0, #010\n" of
      Just [DotProp ".word" [Word 8], Instruction (Mov (Reg R0) (Con 8))] -> True
      _ -> False)
  check "arbitrary-precision integer parser overflowed a host Int"
    (papply int "18446744073709551616" == [(18446744073709551616,"")])
  check "bounded natural parser wrapped a register index"
    (null (papply nat "18446744073709551616"))
  check "source register name wrapped to an unrelated constructor"
    (null (papply pReg "r18446744073709551616"))
  check "offset or shift count narrowed to a host integer or word"
    (case parseAll (unlines
      ["ldr r0, [r1, #18446744073709551616]"
      ,"ldr r0, [r1], #-18446744073709551616"
      ,"mov r0, r1, lsl #18446744073709551616"]) of
      Just [Instruction (Ldr (Reg R0) (Bas R1 18446744073709551616)),
            Instruction (Ldr (Reg R0) (Pos (Ind R1) (-18446744073709551616))),
            Instruction (Mov (Reg R0) (BinShiftL R1 18446744073709551616))] -> True
      _ -> False)

testSymbols :: IO ()
testSymbols = do
  check "dotted source symbols or offset operands changed"
    (case parseAll "helper.part:\nb helper.part\nldr r0, .LC0+4\nldr r1, table-4\n" of
      Just [Symbol "helper.part",Newline,Instruction (B (Lab "helper.part")),
            Instruction (Ldr (Reg R0) (LabRel ".LC0" 4)),
            Instruction (Ldr (Reg R1) (LabRel "table" (-4)))] -> True
      _ -> False)
  check "aliased register range lost endpoints"
    (papply pMrg "{ sl - pc }" == [(Mrg [R10,R11,R12,R13,R14,R15],"")])
  check "symbol names were truncated at a register prefix"
    (case parseAll "b r1\nbl sp\nldr r0, sp_data\n" of
      Just [Instruction (B (Lab "r1")), Instruction (Bl (Lab "sp")),
            Instruction (Ldr (Reg R0) (Lab "sp_data"))] -> True
      _ -> False)
  check "symbol offset literals changed radix"
    (case parseAll "ldr r0, table+010\nldr r1, table-0b100\n.word table+010, table-0b100\n" of
      Just [Instruction (Ldr (Reg R0) (LabRel "table" 8)),
            Instruction (Ldr (Reg R1) (LabRel "table" (-4))),
            DotProp ".word" [String "table+010",String "table-0b100"]] -> True
      _ -> False)

runSourceParserTests :: IO ()
runSourceParserTests = testStatements >> testLiterals >> testSymbols
