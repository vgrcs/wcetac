-- The source boundary uses one checked layout pass and one relocation pass.
module Arm.Assembler (AsmResult(..), asmString, asmFile) where

import Data.Word (Word32)
import Arm.ParseLib (papply)
import Arm.Parser (pProgram)
import Arm.Program
import Arm.SourceLayout (assembleElements)

data AsmResult = Res Program | Err String deriving Show

-- Retain the historical public result convention: Left is successful assembly.
-- Semantic admission failures are explicit Unknown diagnostics for both routes.
asmString :: String -> IO (Either ([(String,(Word32,SectionType))],Program) String)
asmString source = case papply pProgram source of
  ((elements,"") : _) -> case assembleElements elements of
    Left problem -> ioError (userError problem)
    Right result -> pure (Left result)
  ((_,remaining) : _) -> pure (Right ("SOURCE UNKNOWN: cannot parse " ++ take 120 remaining))
  [] -> pure (Right "SOURCE UNKNOWN: no complete source parse")

asmFile :: String -> IO (Either ([(String,(Word32,SectionType))],Program) String)
asmFile path = readFile path >>= asmString
