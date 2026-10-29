----------------------------------------------------------------------
-- FILE:              Parser.hs
-- DESCRIPTION:       Parser for ARM assembly programs.
-- DATE:              04/01/2001
-- PROJECT:           HARM (was VARM (Virtual ARM)), for CSE240 Spring 2001
-- LANGUAGE PLATFORM: Hugs
-- OS PLATFORM:       RedHat Linux 6.2
-- AUTHOR:            Jeffrey A. Meunier
-- EMAIL:             jeffm@cse.uconn.edu
-- MAINTAINER:        Alex Mason
-- EMAIL:             axman6@gmail.com
----------------------------------------------------------------------



module Arm.Parser
where



----------------------------------------------------------------------
-- Standard libraries.
----------------------------------------------------------------------
import Arm.ParseLib
import Data.Word
import Data.Char
import Control.Monad



----------------------------------------------------------------------
-- Local libraries.
----------------------------------------------------------------------
import Arm.Instruction
import Arm.Operand
import Arm.Program
import Arm.RegisterName



----------------------------------------------------------------------
-- Type aliases.
----------------------------------------------------------------------
type Symbol = String

format places char str
  = let pad = places - (length str)
        fill = (take (pad `div` 2) (repeat  char))
        str' = fill ++ str ++ fill
    in if length str' `mod` 2 == 0 then str' else str'  ++ [' ']

----------------------------------------------------------------------
-- Parse element data type.
----------------------------------------------------------------------
data ParseElement
  = Data        String Constant
  | Prop        [ParseElement]
  | Instruction Instruction
  | Symbol      Symbol -- ParseElement
  | Comment
  | Newline
  | PropSection  [ParseElement]
  | DotProp      String [Constant]
  | CodeSection  ParseElement [ParseElement]
  --deriving (Show)

instance Show ParseElement where
  show (PropSection  xs) = "\n" ++ (format 100 '=' "Begin Prop section") ++ "\n" ++
                            show xs ++ "\n" ++
                           (format 100 '=' "End Prop section") ++ "\n"
  show (DotProp s cs) = "<<dot prop>> " ++ s ++ " " ++ show cs ++ "\n"
  show (Instruction i) = show i ++ "\n"
  show (Data op1 op2) = "<<data>> " ++  show op1 ++ " = " ++ show op2
  show (CodeSection elem xs) = "\n" ++ (format 100 '=' "Begin Code section") ++ "\n" ++
                                show elem ++ "\n" ++ show xs ++ "\n" ++
                               (format 100 '=' "End Code section") ++ "\n"
  show Newline = "\n"
  show (Prop xs) = "<<prop>> " ++ show xs ++ "\n"
  show (Symbol s) = "<<symbol>> " ++ s
  show Comment = "comment"




----------------------------------------------------------------------
-- This parses any number of spaces or tabs.  (``spaces'' parses at
-- least 1 space, and includes all white space characters including \n)
----------------------------------------------------------------------
spaces'
  = many (char ' ' +++ char '\t')



----------------------------------------------------------------------
-- Parse a comma which separates two values.  It can have any number
-- of spaces surrounding it.
----------------------------------------------------------------------
csep
   = do spaces'
        char ','
        spaces'
        return ()

sep c
  = do spaces'
       char c
       spaces'
       return ()



----------------------------------------------------------------------
-- Parse a 32-bit decimal word.
----------------------------------------------------------------------
-- Parse in mathematical integers first; word-valued instruction operands
-- admit exactly the unsigned word range and its signed notation.
pUnsigned :: Integer -> (Char -> Bool) -> Parser Integer
pUnsigned radix predicate = do
  ds <- many1 (sat predicate)
  return (foldl (\n d -> radix*n + toInteger (digitToInt d)) 0 ds)

pNaturalInteger :: Parser Integer
pNaturalInteger =
  (do string "0x" +++ string "0X"; pUnsigned 16 isHexDigit)
  +++ (do string "0b" +++ string "0B"; pUnsigned 2 (`elem` "01"))
  +++ (do char '0'
          ds <- many (sat (`elem` ['0'..'7']))
          return (foldl (\n d -> 8*n + toInteger (digitToInt d)) 0 ds))
  +++ pUnsigned 10 (`elem` ['0'..'9'])

pSignedInteger :: Parser Integer
pSignedInteger = (char '-' >> fmap negate pNaturalInteger)
  +++ (char '+' >> pNaturalInteger) +++ pNaturalInteger

wordOperand :: Integer -> Parser Word32
wordOperand n
  | n >= negate (2^31) && n <= toInteger (maxBound :: Word32) = return (fromInteger n)
  | otherwise = mzero

pWord :: Parser Word32
pWord = pUnsigned 10 (`elem` ['0'..'9']) >>= wordOperand

pIntNeg :: Parser Constant
pIntNeg = char '-' >> fmap (Int . negate) pNaturalInteger

pWordNeg :: Parser Word32
pWordNeg = char '-' >> pNaturalInteger >>= wordOperand . negate

hexDigit :: Parser Char
hexDigit = sat isHexDigit

hexValue :: Char -> Word32
hexValue = fromIntegral . digitToInt

pHex' :: Parser Word32
pHex' = pUnsigned 16 isHexDigit >>= wordOperand

pHex :: Parser Word32
pHex = (string "0x" +++ string "0X") >> pHex'

pBinary :: Parser Word32
pBinary = (string "0b" +++ string "0B") >> pUnsigned 2 (`elem` "01") >>= wordOperand

pIntegral :: Parser Word32
pIntegral = pSignedInteger >>= wordOperand



----------------------------------------------------------------------
-- Parse a newline.
----------------------------------------------------------------------
pNl
  = do spaces'
       optional (char '\r')  -- Windows puts a \r before the \n
       char '\n'
       return Newline


----------------------------------------------------------------------
-- Operand parsers.
----------------------------------------------------------------------

-- auto-indexed
pAut :: Parser Operand
pAut
  = do { b <- pBas; char '!'; return (Aut b) }
    +++ do { b <- pReg; char '!'; return (Aut b) }

-- base + offset
pBas :: Parser Operand
pBas
  = (do { char '['; spaces'; (Reg r) <- pReg; csep;  rs <- pRegShift; spaces'; char ']'; return (BasShift r rs) })
    +++
    (do { char '['; spaces'; (Reg r1) <- pReg; csep;  r2 <- pReg; spaces'; char ']'; return (BasShift r1 r2) })
    +++
    (do { char '['; spaces'; (Reg r) <- pReg; csep;  Rel c <- pRel2; spaces'; char ']'; return (Bas r c) })


-- constant
pCon :: Parser Operand
pCon
  = (do char '#' >> pIntegral >>= \w -> return (Con w))

-- relative offset
pRel2
   = (do { char '#'; i <- pSignedInteger; return (Rel i) })

-- indirect
pInd :: Parser Operand
pInd
  = do { char '['; spaces'; Reg r <- pReg; spaces'; char ']'; return (Ind r) }

-- multiple register
pMrg
  = do char '{'
       spaces'
       regs <- pMrg'
       regs' <- many (do { spaces'; char ','; spaces'; pMrg' })
       spaces'
       char '}'
       return (Mrg (foldl (++) [] (regs : regs')))
  where
    pMrg'
      = pRegRange
        +++ (do Reg r <- pReg
                return [canonicalRegister r])
    pRegRange
      = do Reg r1 <- pReg
           spaces'
           char '-'
           spaces'
           Reg r2 <- pReg
           guard (canonicalRegister r1 <= canonicalRegister r2)
           return (enumFromTo (canonicalRegister r1) (canonicalRegister r2))

-- post-indexed
pPos :: Parser Operand
pPos
  = --do { char '['; spaces'; Reg r <- pReg; spaces'; char ']'; csep; Con c <- pCon; return (Pos (Ind r) c) }
    do { char '['; spaces'; Reg r <- pReg; spaces'; char ']'; csep; Rel c <- pRel2; return (Pos (Ind r) c) }

-- register
pReg :: Parser Operand
pReg = do
  operand <- pRegisterName
  notFollowedBy (sat (\c -> isAscii c && (isAlphaNum c || c `elem` "_.$")))
  return operand

pRegisterName
  = (do char 'r'
        i <- nat
        if or [i < 0, i > 15]
           then mzero
           else return (Reg (nthReg (fromIntegral i))))
    +++ (do string "sp"
            return (Reg SP))
    +++ (do string "ip"
            return (Reg IP))
    +++ (do string "fp"
            return (Reg FP))
    +++ (do string "lr"
            return (Reg LR))
    +++ (do string "pc"
            return (Reg PC))
    +++ (do string "sl"
            return (Reg SL))

-- relative offset
pRel
   = (do { i <- pSignedInteger; return (Rel i) })

-- parse an operand
pOperand :: Parser Operand
pOperand
  = pAut +++ pBas +++ pCon +++ pPos +++ pInd +++ pRegShift
    +++ pReg +++ pRel +++ pMrg +++ pBranchLabel2


pRegShift :: Parser Operand
pRegShift
  = (do Reg r <- pReg
        csep
        string "asl"
        spaces'
        Rel c <- pRel2
        return (ArithShiftL r c))
    +++
    (do Reg r <- pReg
        csep
        string "asr"
        spaces'
        Rel c <- pRel2
        return (ArithShiftR r c))
    +++
    (do Reg r <- pReg
        csep
        string "lsr"
        spaces'
        Rel c <- pRel2
        return (BinShiftR r c))
    +++
    (do Reg r <- pReg
        csep
        string "lsl"
        spaces'
        Rel c <- pRel2
        return (BinShiftL r c))
    +++
    (do Reg r1 <- pReg
        csep
        string "asl"
        spaces'
        Reg r2 <- pReg
        return (ArithRegShiftL r1 r2))
    +++
    (do Reg r1 <- pReg
        csep
        string "asr"
        spaces'
        Reg r2 <- pReg
        return (ArithRegShiftR r1 r2))


----------------------------------------------------------------------
-- Parse two operands.
----------------------------------------------------------------------
p2Ops
  = do { op1 <- pOperand; csep; op2 <- pOperand; return (op1, op2) }



----------------------------------------------------------------------
-- Parse three operands.
----------------------------------------------------------------------
p3Ops
  = do { op1 <- pOperand; csep; op2 <- pOperand; csep; op3 <- pOperand; return (op1, op2, op3) }

----------------------------------------------------------------------
-- Parse four operands.
----------------------------------------------------------------------
p4Ops
  = do { op1 <- pOperand; csep; op2 <- pOperand; csep; op3 <- pOperand; csep; op4 <- pOperand; return (op1, op2, op3, op4) }

----------------------------------------------------------------------
-- Instruction parsers.
----------------------------------------------------------------------
pAdd   = ops3 "add"   Add
pAnd   = ops3 "and"   And
pB     = branchOp "b"     B
pAdr   = ops2 "adr"   Adr
pBeq   = branchOp "beq"   Beq
pBgt   = branchOp "bgt"   Bgt
pBic   = ops3 "bic"   Bic
pBcc   = branchOp "bcc"   Bcc
pBl    = branchOp "bl"    Bl
pBx    = ops1 "bx"    Bx
pBlt   = branchOp "blt"   Blt
pBne   = branchOp "bne"   Bne
pBge   = branchOp "bge"   Bge
pBle   = branchOp "ble"   Ble
pBls   = branchOp "bls"   Bls
pBhi   = branchOp "bhi"   Bhi
pCmp   = ops2 "cmp"   Cmp
pEor   = ops3 "eor"   Eor
pLdmia = ops2 "ldmia" Ldmia
pLdmfd = ops2 "ldmfd" Ldmfd
pLdrls = ops2 "ldrls" Ldrls
pLdrsh = ops2 "ldrsh" Ldrsh
pMvn   = ops2 "mvn"   Mvn
pMul   = ops3 "mul"   Mul
pSMul  = ops4 "smull" SMul
pOrr   = ops3 "orr"   Orr
pStmfd = ops2 "stmfd" Stmfd
pStmia = ops2 "stmia" Stmia
pStrb  = ops2 "strb"  Strb
pSub   = ops3 "sub"   Sub
pRsb   = ops3 "rsb"   Rsb
pSwi   = ops1 "swi"   Swi
pSave  = do
  string ".save"
  horizontalSpace
  operand <- pOperand
  return (DotProp ".save" [String (show operand)])
pSetFP = do
  string ".setfp"
  horizontalSpace
  (a,b,c) <- p3Ops
  return (DotProp ".setfp" (map (String . show) [a,b,c]))
pPad = do
  string ".pad"
  horizontalSpace
  operand <- pOperand
  return (DotProp ".pad" [String (show operand)])

pLdrb = ops2 "ldrb" Ldrb
pStrh = ops2 "strh" Strh
pLdrh = ops2 "ldrh" Ldrh
pLdr = ops2 "ldr" Ldr
pStr = ops2 "str" Str
pMov = ops2 "mov" Mov +++ ops2 "movlt" Movlt +++ ops2 "movne" Movne
  +++ ops2 "moveq" Moveq +++ ops2 "movls" Movls +++ ops2 "movhi" Movhi
  +++ ops2 "movge" Movge +++ ops2 "movcs" Movcs +++ ops2 "movcc" Movcc

----------------------------------------------------------------------
-- Instruction meta-parsers.
----------------------------------------------------------------------
-- Preserve the source instruction and target. Library names are ordinary
-- symbols: their bodies must be supplied and analyzed through normal calls.
-- A fixed-cost pseudo-instruction cannot stand in for their value effects.
ops1 name instr
  = do
    string name
    horizontalSpace
    op1 <- pOperand
    return (Instruction (instr op1))

-- Direct branches have symbol/relative operands; a symbol named r1 or sp
-- must not be reinterpreted as a register operand.
branchOp name instr = do
  string name
  horizontalSpace
  operand <- pRel +++ pBranchLabel2
  return (Instruction (instr operand))

-- instruction with two operands
ops2 name instr
  = do { string name; horizontalSpace; (op1, op2) <- p2Ops; return (Instruction (instr op1 op2)) }

-- instruction with three operands
ops3 name instr
  = do { string name; horizontalSpace; (op1, op2, op3) <- p3Ops; return (Instruction (instr op1 op2 op3)) }

-- instruction with three operands
ops4 name instr
  = do { string name; horizontalSpace; (op1, op2, op3,op4) <- p4Ops; return (Instruction (instr op1 op2 op3 op4)) }


----------------------------------------------------------------------
-- Parse an instruction.
----------------------------------------------------------------------
pInstr
  = pAdd +++ pAnd +++ pB +++ pBeq   +++ pBgt   +++ pBic   +++ pBl   +++ pBlt +++ pBge +++ pBle
         +++ pBcc +++ pBx
         +++ pBne +++ pCmp +++ pEor   +++ pLdmia +++ pLdr   +++ pLdrb +++ pMov +++ pMvn +++ pBls
         +++ pMul +++ pOrr +++ pStr   +++ pStrb  +++ pSub  +++ pSwi +++ pBhi
         +++ pLdmfd +++ pStmfd +++ pStmia +++ pRsb +++ pAdr +++ pSMul  +++ pStrh +++
         pLdrh +++ pLdrsh +++ pLdrls




----------------------------------------------------------------------
-- Parse a label.
----------------------------------------------------------------------
pSourceSymbol :: Parser String
pSourceSymbol = do
  first <- sat (\c -> isAscii c && (isAlpha c || c `elem` "_.$"))
  rest <- many (sat (\c -> isAscii c && (isAlphaNum c || c `elem` "_.$")))
  return (first:rest)

pLabel = do name <- pSourceSymbol; char ':'; return (Symbol name)

pBranchLabel2 = do
  name <- pSourceSymbol
  (do char '+'; offset <- pSignedInteger; return (LabRel name offset))
    +++ (do char '-'; offset <- pNaturalInteger; return (LabRel name (-offset)))
    +++ return (Lab name)

pLabel' = pSourceSymbol



----------------------------------------------------------------------
-- Parse a comment.
----------------------------------------------------------------------
pComment
  = do { char ';'; many (sat (\x -> x /= '\n')); return Comment }



----------------------------------------------------------------------
-- Return a parsed token in the list monad (optionally ``[]'')
----------------------------------------------------------------------
optional p
  = (do x <- p
        return [x])
    +++ return []


----------------------------------------------------------------------
-- Parse various constants for the data segment.
----------------------------------------------------------------------
pInt = fmap Int pSignedInteger

-- The source language uses ASCII text and explicit byte escapes. Reading a
-- UTF-8 source character and emitting its Unicode value as one byte would
-- change its bytes. Unknown and out-of-range escapes are unsupported too.
pEscapedByte :: Parser Char
pEscapedByte = do
  char '\\'
  (do c <- sat (`elem` "bfnrt\\\"'")
      return (case c of
        'b' -> '\b'; 'f' -> '\f'; 'n' -> '\n'
        'r' -> '\r'; 't' -> '\t'; _ -> c))
    +++ (do char 'x' +++ char 'X'
            value <- pUnsigned 16 isHexDigit
            if value <= 255 then return (chr (fromInteger value)) else mzero)
    -- GNU as consumes decimal digits even in these base-eight escapes:
    -- \008 is a single backspace byte, not NUL followed by the digit 8.
    +++ (do first <- sat (`elem` ['0'..'9'])
            rest <- atMost 2 (sat (`elem` ['0'..'9']))
            let value = foldl (\n d -> 8*n + digitToInt d) 0 (first:rest)
            if value <= 255 then return (chr value) else mzero)
  where
    atMost 0 _ = return []
    atMost n parser = (do c <- parser; cs <- atMost (n-1) parser; return (c:cs))
      +++ return []

pQuotedByte quote = pEscapedByte +++ sat
  (\c -> c /= quote && c /= '\\' && c /= '\n' && c /= '\r' && ord c <= 127)

pChar = do
  char '\''
  value <- pQuotedByte '\''
  char '\''
  return (Int (toInteger (ord value)))

pString = do
  char '"'
  bytes <- many (pQuotedByte '"')
  char '"'
  return (String bytes)

pArray = do
  string "array"
  horizontalSpace
  n <- pNaturalInteger
  guard (n <= toInteger (maxBound :: Word32))
  horizontalSpace
  value <- pData
  return (Array (fromInteger n) value)

-- Bare directive expressions are preserved for the layout resolver to admit
-- or diagnose. They are never converted to a fabricated zero initializer.
pData = pString +++ pBareData

pBareData = pChar +++ pArray
  +++ (do n <- pSignedInteger
          return (if n >= 0 && n <= toInteger (maxBound :: Word32)
                    then Word (fromInteger n) else Int n))
  +++ (do expression <- many1 (sat (\c -> not (isSpace c) && c `notElem` ",;@\"'"))
          return (String expression))

pDataList = pData `sepby` csep

pGenericList p sep
  = (do c <- p
        sep
        cs <- pGenericList p sep
        return (c : cs))
    +++ (do c <- p
            return [c])


----------------------------------------------------------------------
-- Parse a line of the constant segment in a text file.
----------------------------------------------------------------------

pPropLines
  = (do spaces'
        char '@'
        spaces'
        Prop p <- pPropLine
        return p
        char '\n'
        Prop ps <- pPropLines
        return (Prop (p ++ ps)) )
    +++ (do spaces'
            char '@'
            spaces'
            p <- pPropLine
            return p)

pPropLine
  = (do spaces'
        l <- pProp
        csep
        spaces'
        ls <- pPropLine
        return (Prop (l:ls:[])))
    +++  (do l <- pProp
             return (Prop [l]))

pProp
  = do label <- (do l <- many1 prop
                    spaces'
                    char '='
                    return l)
                 +++
                 (do l <- string "Function supports interworking."
                     return l)
                 +++
                 (do l <- string "link register save eliminated."
                     return l)
       spaces'
       p <- pData
       return (Data ("@ " ++ label) p)


----------------------------------------------------------------------
-- Parse a section.
----------------------------------------------------------------------

pSection
  = (do --char '.'
        l <- pLabel
        pNl
        is <- pGenericList (spaces' >> pInstr) pNl
        pNl
        dotProps <- pHeader
        return (CodeSection (l) (is ++ dotProps:[])))
    +++
    (do l <- pLabel
        pNl
        atProps <- pPropLines
        pNl
        is <- pGenericList (spaces' >> pInstr) pNl
        pNl
        dotProps <- pHeader
        return (CodeSection l (atProps:[] ++ is ++ dotProps:[])))
    +++
    (do l <- pLabel
        pNl
        atProps <- pPropLines
        pNl
        is <- pGenericList (spaces' >> pInstr) pNl
        return (CodeSection l (atProps:[] ++ is)))
    +++

    (do --char '.'
        l <- pLabel
        pNl
        is <- pGenericList (spaces' >> pInstr) pNl
        return (CodeSection l is))
    +++
    (do l <- pLabel
        pNl
        dotProps <- pHeader
        return (CodeSection l (dotProps:[])))
    +++
    (do --char '.'
        l <- pLabel
        return (CodeSection (l) []))




----------------------------------------------------------------------
-- Parse the header.
----------------------------------------------------------------------

pHeader = do h <- pGenericList pHeaderLine pNl
             return (PropSection h)

pHeaderLine
  = do spaces'
       label <- pHeaderProp
       spaces'
       cs    <- if label `elem` [".ascii", ".asciz", ".string"]
                  then pString `sepby1` csep
                  else if label `elem` [".word", ".long", ".short", ".hword", ".byte"]
                    then pBareData `sepby1` csep
                    else pDataList
       return (DotProp label cs)

{-pHeaderProp
  = do char '.'
       l <- pLabel'
       return ("." ++ l)-}

pHeaderProp = do
  char '.'
  name <- many1 (sat (\c -> isAscii c && (isAlphaNum c || c == '_')))
  return ('.':name)

----------------------------------------------------------------------
-- Parse a single program file element.
----------------------------------------------------------------------
horizontalSpace :: Parser ()
horizontalSpace = many1 (char ' ' +++ char '\t') >> return ()

-- Statements, not heuristic sections, determine source order. A label may
-- precede a statement on the same line. ARM-style @ comments and semicolon
-- statement separators are recognized only outside quoted strings.
pSourceComment :: Parser ParseElement
pSourceComment = char '@' >> many (sat (/= '\n')) >> return Comment

pStatementEnd :: Parser ()
pStatementEnd = do
  spaces'
  (char ';' >> return ()) +++ (pSourceComment >> return ())
    +++ (pNl >> return ()) +++ eof

pProgElem = do
  spaces'
  pNl +++ pSourceComment +++ pLabel
    +++ (do element <- pSave +++ pSetFP +++ pPad +++ pHeaderLine +++ pInstr
            pStatementEnd
            return element)

pProgram :: Parser [ParseElement]
pProgram = do
  elements <- many pProgElem
  spaces'
  return elements



----------------------------------------------------------------------
-- eof
----------------------------------------------------------------------
