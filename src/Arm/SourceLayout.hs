-- Checked source layout for the declared split instruction/data machine.
-- All offset calculations precede conversion to bounded machine addresses.
module Arm.SourceLayout (assembleElements) where

import Control.Monad (foldM, unless, when)
import Data.Bits (shiftR, (.&.))
import Data.Char (isAlphaNum, ord)
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Word (Word32, Word8)

import Arm.Instruction (Instruction(..))
import Arm.Memory (stackSize)
import Arm.Operand
import Arm.Parser (ParseElement(..), pNaturalInteger)
import Arm.ParseLib (papply)
import Arm.Program

data Layout = Layout
  { section :: String
  , positions :: Map.Map String Integer
  , alignments :: Map.Map String Integer
  , sectionOrder :: [String]
  , labels :: Map.Map String (String,Integer)
  , names :: Set.Set String
  , codeSize :: Integer
  , code :: [(Integer,Instruction)]
  , cells :: [(String,Integer,Cell)]
  , commons :: [(String,Integer,Integer)]
  }
data Cell = Bytes [Word8] | Relocation Constant

initialLayout :: Layout
initialLayout = Layout ".text" (Map.singleton ".text" 0)
  (Map.singleton ".text" 4) [".text"] Map.empty Set.empty 0 [] [] []

sourceError :: String -> Either String a
sourceError = Left . ("SOURCE UNKNOWN: " ++)

controlError :: String -> Either String a
controlError = Left . ("CONTROL FLOW UNKNOWN: " ++)

-- This bound is the declared data image, not an allocation/convergence budget.
imageLimit :: Integer
imageLimit = 4 * (toInteger stackSize + 1)

at :: Layout -> Integer
at s = Map.findWithDefault 0 (section s) (positions s)

alignUp :: Integer -> Integer -> Integer
alignUp n a = ((n+a-1) `div` a)*a

move :: Integer -> Layout -> Either String Layout
move n s = do
  let end = at s + n
      limit = if section s == ".text" then 4*4097 else imageLimit
  unless (n >= 0 && end <= limit) $ sourceError "section exceeds modeled address space"
  pure s { positions = Map.insert (section s) end (positions s) }

emit :: Integer -> Cell -> Layout -> Either String Layout
emit n value s = do
  when (section s == ".bss") $ case value of
    Bytes bytes | all (==0) bytes -> pure ()
    _ -> sourceError "nonzero or symbolic initializer in .bss"
  next <- move n s
  pure next { cells = (section s,at s,value) : cells s }

switch :: String -> Layout -> Either String Layout
switch name s
  | name `elem` [".text",".data",".bss",".rodata"] =
      pure s { section = name,
               positions = Map.insertWith (flip const) name 0 (positions s),
               alignments = Map.insertWith max name 1 (alignments s),
               sectionOrder = if Map.member name (positions s) then sectionOrder s
                              else sectionOrder s ++ [name] }
  | name == ".note.GNU-stack" = pure s {section = name}
  | otherwise = sourceError ("unsupported section " ++ name)

freshName :: String -> Layout -> Either String Layout
freshName name s = do
  when (Set.member name (names s)) $ sourceError ("duplicate symbol " ++ name)
  pure s {names = Set.insert name (names s)}

number :: Constant -> Either String Integer
number (Word w) = Right (toInteger w)
number (Int i) = Right i
number _ = sourceError "expected an integer directive argument"

byteValues :: Int -> Constant -> Either String [Word8]
byteValues width c = do
  n <- number c
  let bits = 8*width
  unless (n >= negate (2^(bits-1)) && n < 2^bits) $
    sourceError "initializer does not fit its declared width"
  pure [fromInteger ((n `shiftR` (8*i)) .&. 255) | i <- [0..width-1]]

flatten :: [ParseElement] -> [ParseElement]
flatten = concatMap flat
  where
    flat (CodeSection label body) = flatten (label:body)
    flat (PropSection body) = flatten body
    flat (Prop body) = flatten body
    flat x = [x]

layoutOne :: Layout -> ParseElement -> Either String Layout
layoutOne s element = case element of
  Symbol name -> do
    when (section s == ".note.GNU-stack") $ sourceError "label in nonprogram section"
    next <- freshName name s
    pure next {labels = Map.insert name (section s,at s) (labels s)}
  Instruction ins -> do
    unless (section s == ".text") $ sourceError "instruction outside .text"
    unless (at s == codeSize s) $
      sourceError "data or alignment creates a gap in the dense instruction image"
    case ins of
      Ann1 _ -> sourceError "annotation reached instruction layout"
      Ann2 _ _ -> sourceError "annotation reached instruction layout"
      Ann3 _ _ _ -> sourceError "annotation reached instruction layout"
      _ -> pure ()
    next <- move 4 s
    pure next { codeSize = codeSize s + 4, code = (at s,ins) : code s }
  DotProp directive args -> directiveLayout s directive args
  Comment -> pure s
  Newline -> pure s
  _ -> sourceError "unsupported source element"

directiveLayout :: Layout -> String -> [Constant] -> Either String Layout
directiveLayout s directive args
  | directive `elem` [".text",".data",".bss"] =
      if null args then switch directive s else sourceError "unsupported subsection"
  | directive == ".section" = case args of
      String name : _ -> switch name s
      _ -> sourceError "missing section name"
  | directive `elem` [".file",".global",".globl",".type",".size",".ident",
                     ".local",".weak",".arch",".fpu",".eabi_attribute",
                     ".fnstart",".fnend",".cantunwind",".personality",
                     ".save",".pad",".setfp"] = pure s
  | section s == ".note.GNU-stack" = sourceError "contents in nonprogram section"
  | directive `elem` [".align",".p2align",".balign"] = do
      (alignment,fill) <- case args of
        [a] -> (,) <$> alignmentValue a <*> pure 0
        [a,b] -> (,) <$> alignmentValue a <*> fillByte b
        _ -> sourceError "unsupported alignment arguments"
      let padding = alignUp (at s) alignment - at s
          marked = s {alignments = Map.insertWith max (section s) alignment (alignments s)}
      when (section s == ".text" && padding /= 0) $
        sourceError "text alignment would insert noninstruction bytes"
      emit padding (Bytes (replicate (fromInteger padding) fill)) marked
  | directive `elem` [".space",".zero"] = do
      (size,fill) <- case args of
        [n] -> (,) <$> sizeValue n <*> pure 0
        [n,b] -> (,) <$> sizeValue n <*> fillByte b
        _ -> sourceError "unsupported storage reservation"
      emit size (Bytes (replicate (fromInteger size) fill)) s
  | directive `elem` [".byte",".short",".word"] = do
      when (null args) $ sourceError "empty numeric initializer"
      foldM store s args
  | directive `elem` [".ascii",".asciz"] = do
      when (null args) $ sourceError "empty string initializer"
      foldM storeString s args
  | directive == ".comm" = case args of
      [String name,size,alignment] -> do
        n <- sizeValue size
        a <- number alignment
        unless (a > 0 && a <= imageLimit && powerOfTwo a) $
          sourceError "common alignment must be a positive power of two"
        next <- freshName name s
        pure next {commons = (name,n,a) : commons s}
      _ -> sourceError "common storage requires name, size and byte alignment"
  | otherwise = sourceError ("unsupported directive " ++ directive)
  where
    sizeValue c = do
      n <- number c
      unless (n >= 0 && n <= imageLimit) $ sourceError "invalid storage size"
      pure n
    alignmentValue c = do
      n <- number c
      let exponent = directive /= ".balign"
      unless (n >= 0 && n <= (if exponent then 14 else imageLimit)) $
        sourceError "invalid alignment"
      let a = if exponent then 2^n else n
      unless (a > 0 && powerOfTwo a) $ sourceError "alignment must be a positive power of two"
      pure a
    fillByte c = do
      n <- number c
      unless (n >= 0 && n <= 255) $ sourceError "invalid fill byte"
      pure (fromInteger n)
    store acc c
      | directive == ".word", String _ <- c = emit 4 (Relocation c) acc
      | otherwise = do
          let width = if directive == ".byte" then 1 else if directive == ".short" then 2 else 4
          bytes <- byteValues width c
          emit (toInteger width) (Bytes bytes) acc
    storeString acc (String value) = do
      unless (all ((<=255) . ord) value) $ sourceError "non-byte string character"
      let bytes = map (fromIntegral . ord) value ++ [0 | directive == ".asciz"]
      emit (toInteger (length bytes)) (Bytes bytes) acc
    storeString _ _ = sourceError "expected a quoted string initializer"
    powerOfTwo a = a .&. (a-1) == 0

-- The selected linker layout is part of the source model: text at zero,
-- remaining sections in declaration order, then common blocks. Each section
-- base obeys its maximum alignment, including alignments after its first label.
placeSections :: Layout -> Either String (Map.Map String Integer,Integer)
placeSections s = foldM place (Map.singleton ".text" 0,textSize) others
  where
    textSize = Map.findWithDefault 0 ".text" (positions s)
    others = filter (/= ".text") (sectionOrder s)
    place (bases,end) name = do
      let base = alignUp end (alignments s Map.! name)
          end' = base + positions s Map.! name
      unless (end' <= imageLimit) $ sourceError "data sections exceed modeled memory"
      pure (Map.insert name base bases,end')

expression :: Map.Map String Integer -> String -> Either String Integer
expression symbols text = do
  let (name,suffix) = span (\c -> isAlphaNum c || c `elem` "._$") text
  base <- maybe (sourceError ("unresolved symbol " ++ name)) Right (Map.lookup name symbols)
  offset <- case suffix of
    "" -> Right 0
    '+' : digits -> parseOffset digits
    '-' : digits -> negate <$> parseOffset digits
    _ -> sourceError ("unsupported symbol expression " ++ text)
  let result = base+offset
  unless (result >= 0 && result <= toInteger (maxBound :: Word32)) $
    sourceError "symbol address overflows the address domain"
  pure result
  where
    parseOffset digits = case papply pNaturalInteger digits of
      [(n,"")] -> Right n
      _ -> sourceError ("unsupported symbol offset " ++ text)

resolveInstruction :: Map.Map String Integer -> Set.Set Integer -> Set.Set String -> (Integer,Instruction)
                   -> Either String Instruction
resolveInstruction symbols codeAddresses codeNames (address,ins) = case ins of
  B x -> branch B x
  Bl x -> branch Bl x
  Beq x -> branch Beq x
  Bne x -> branch Bne x
  Bgt x -> branch Bgt x
  Blt x -> branch Blt x
  Bge x -> branch Bge x
  Ble x -> branch Ble x
  Bls x -> branch Bls x
  Bhi x -> branch Bhi x
  Bcc x -> branch Bcc x
  Blo x -> branch Blo x
  Bhs x -> branch Bhs x
  Bx _ -> controlError ("unsupported branch exchange at " ++ show address)
  Ldr r (Lab label) -> Ldr r . Con . fromInteger <$> expression symbols label
  Ldr r (LabRel label offset) -> do
    base <- expression symbols label
    let target = base+offset
    unless (target >= 0 && target <= toInteger (maxBound :: Word32)) $
      sourceError "literal address overflows the address domain"
    pure (Ldr r (Con (fromInteger target)))
  _ -> Right ins
  where
    branch constructor (Lab name) = do
      unless (Set.member name codeNames) $
        controlError ("unresolved branch/call target or non-code symbol " ++ show name)
      target <- maybe (controlError ("unresolved branch/call target " ++ show name)) Right
                      (Map.lookup name symbols)
      pure (constructor (Rel (fromInteger (target-address))))
    branch constructor (Rel offset) = do
      unless (Set.member (address+toInteger offset) codeAddresses) $
        controlError "relative branch target is outside the instruction image"
      pure (constructor (Rel offset))
    branch _ _ = controlError "unsupported branch operand"

assembleElements :: [ParseElement] -> Either String ([(String,(Word32,SectionType))],Program)
assembleElements elements = do
  laid <- foldM layoutOne initialLayout (flatten elements)
  (bases,end) <- placeSections laid
  let declared = Map.map (\(sec,offset) -> bases Map.! sec + offset) (labels laid)
      ins = reverse (code laid)
      codeAddresses = Set.fromList (map fst ins)
      codeNames = Map.keysSet (Map.filter (\(sec,offset) -> sec == ".text" && Set.member offset codeAddresses) (labels laid))
  (symbols,imageEnd,commonCells) <- foldM allocateCommon (declared,end,[]) (reverse (commons laid))
  resolved <- mapM (resolveInstruction symbols codeAddresses codeNames) ins
  bytes <- foldM (materialize bases symbols) Map.empty (reverse (cells laid))
  bytes' <- foldM addBytes bytes commonCells
  let words = Map.foldlWithKey' addByte Map.empty bytes'
      packed = [(fromInteger address, if lo == hi then Word lo else WordInterval lo hi) |
                (address,parts) <- Map.toAscList words,
                let lo = pack 0 128 parts, let hi = pack 255 127 parts]
      table = [(name,(fromInteger address,if Set.member name codeNames then Code else Pointer (fromInteger address))) |
               (name,address) <- Map.toAscList symbols]
  start <- case Map.lookup "main" symbols of
    Nothing -> sourceError "missing main entry symbol"
    Just address | Set.member "main" codeNames -> Right address
    _ -> sourceError "main is not an instruction symbol"
  pure (sortOn (fst . snd) table, Program (fromInteger (alignUp imageEnd 4)) (fromInteger start) [] resolved packed)
  where
    allocateCommon (symbols,end,blocks) (name,size,alignment) = do
      let base = alignUp end alignment
      unless (base+size <= imageLimit) $ sourceError "common blocks exceed modeled memory"
      pure (Map.insert name base symbols,base+size,(base,replicate (fromInteger size) 0) : blocks)
    materialize bases symbols image (sec,offset,cell) = do
      bytes <- case cell of
        Bytes values -> Right values
        Relocation (String name) -> do
          word <- expression symbols name
          byteValues 4 (Int word)
        _ -> sourceError "malformed relocation"
      addBytes image (bases Map.! sec + offset,bytes)
    addBytes image (base,bytes) = do
      unless (null bytes || (base >= 0 && base+toInteger (length bytes) <= imageLimit)) $
        sourceError "initializer exceeds modeled data memory"
      foldM (\m (address,value) ->
        if Map.member address m then sourceError "overlapping initialized bytes"
        else Right (Map.insert address value m)) image (zip [base..] bytes)
    addByte words address value = Map.insertWith Map.union (4*(address `div` 4))
                                  (Map.singleton (fromInteger (address `mod` 4)) value) words
    -- Signed extrema: if bit 31 is unspecified, the least completion has
    -- high byte 128 and the greatest has 127. Known bytes are never changed.
    pack fallback signByte parts = fromInteger (sum
      [toInteger (Map.findWithDefault (if i == 3 then signByte else fallback) i parts) * 256^i | i <- [0..3]])
