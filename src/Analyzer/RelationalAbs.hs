-----------------------------------------------------------------------------
--
-- Module      :  Analyzer.RelationalAbs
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
{-# LANGUAGE FlexibleContexts #-}
module Analyzer.RelationalAbs ( abstractProgram, validateProgramRelations,
                                TraceState (..), ProcedureControl (..),
                                filterSameSourceOrSink

) where

-----------------------------------------------------------------------------
-- Standard libraries.
-----------------------------------------------------------------------------
import Control.Monad.State hiding (put)
import Control.Monad (unless)
import Data.Word
import Data.List
import qualified Data.Map.Strict as Map

-----------------------------------------------------------------------------
-- Local libraries.
-----------------------------------------------------------------------------
import Arm.CPU
import Arm.Instruction
import Analyzer.Semantics
import Analyzer.Label
import Analyzer.Lattice
import Analyzer.MOP hiding (insideLoop)
import Arm.RegisterName
import qualified Arm.Program as Program
import qualified Arm.Operand as Op
import Arm.Operand hiding (Rel)



data ProcElem = BlCall Proc
               deriving (Show, Eq)

fromElem (BlCall p) = p

data ProcedureControl  =  Call    [ProcElem]
                       |  Return  [ProcElem]
                       deriving (Show)

type SymbolTable = [(String, Word32)]

data TraceState = TraceState  { proc :: Proc,
                                control :: ProcedureControl,
                                table :: SymbolTable,
                                call :: Bool  }

defaultPostBl = BlCall mainProc
mainProc = Proc { procId = 1 , section = "main", procName = "main" }

instance Initialize TraceState where
  initial = TraceState {proc = initial, control = Call ([defaultPostBl]) , table = [], call = False}


abstractProgram
  :: [Instruction]
  -> Integer
  -> TransSys (St a)
  -> StateT TraceState IO (TransSys (St a))

abstractProgram [] end  (TransSys l)
  = return (TransSys (sortOn (ppoint . source)
      [r | r <- l, ppoint (source r) >= 0]))

abstractProgram (i:is) end (TransSys l)
  =  do
     -- Occurrences are positions in the loaded instruction image. A previous
     -- branch target, duplicate guard edge or return must not renumber them.
     p <- gets proc
     let point = end - toInteger (length (i:is))
         label n = NodeL (Identifier n p Nothing)
         r = Rel (setLabel initial (label point), Exec Nop,
                  setLabel initial (label (point-1)))

     labels <- processInstrunction end l r (i:is)

     let  make l (after, at)
           = let  triple = Rel (setLabel initial after, Exec i, setLabel initial at )
             in (l ++ triple:[])

     let l' = foldl make l labels

     abstractProgram is end  (TransSys l')


processStep
  :: (Stateable a) => [Rel a]
  -> Rel a
  -> Instruction
  -> StateT TraceState IO [(Label, Label)]

processStep l r i
  = do
    p@Proc { procId = id, procName = name } <- gets proc
    lTab <- gets table
    afterCall <- gets call

    let (after, at) = ppoints r
        at' = ppoint at
        l' = filterSameSourceOrSink l
        pc = fromInteger ((at' + 1) * 4) :: Word32

    (_,sec) <- destination lTab pc
    p' <- case i of
               Mov (Reg destination) (Reg operand)
                 | canonicalRegister destination == R12 && canonicalRegister operand == R13 ->
                     return Proc { procId = id, section = sec, procName = sec }
               _ -> return Proc { procId =  id, section = sec, procName = name }

    let source = Identifier { labelId = at' + 1, procedure = p' , ilvpos = Nothing}
        sink = Identifier { labelId = at' + 2, procedure = p' , ilvpos = Nothing}

    case i of
         Mov (Reg destination) (Reg operand)
           | canonicalRegister destination == R12 && canonicalRegister operand == R13 -> do
             modify (\ state@TraceState {} -> state {proc = succ p', call = False} )
             return [(NodeL sink, RootL source)]
         _ -> if afterCall
                then do
                     modify (\ state@TraceState {} -> state {call = False} )
                     return [(NodeL sink, HookL source)]
                else return [(NodeL sink, NodeL source)]



processInstrunction
  :: (Stateable a) =>  Integer
  ->  [Rel a]
  ->  Rel a
  -> [Instruction]
  -> StateT TraceState IO [(Label, Label)]

processInstrunction _ l r (Bl (Op.Rel offset):is)
  = do
    p@Proc { procId = id, procName = name } <- gets proc
    lTab <- gets table

    let (after, at) = ppoints r
        l' = filterSameSourceOrSink l
        drop = 1 + length l - length l'
        pc = fromInteger (((ppoint at) + 1) * 4 + offset) :: Word32

    let dest = case symbolAt lTab pc of
                            Just (d,s) -> Just $ Proc { procId = d, section = s, procName = name }
                            Nothing -> error ("CONTROL FLOW UNKNOWN: missing procedure " ++ show pc ++ ",offset " ++ show offset
                                       ++  "\n" ++ show lTab ++ "\n" ++ show (TransSys l))
    (state', rel) <- processBl dest at after offset drop
    modify (\ state@TraceState {} -> state {control = state', call = True} )
    return [rel]


processInstrunction end _ r (Ldmfd a (Mrg regs) : is)
  | any (`elem` [PC,R15]) regs
  = do
    let (after, at) = ppoints r
    (_, state', rel) <- processLdmfd at after end
    modify (\ state@TraceState {} -> state {control = state'} )
    return rel

processInstrunction end _ r (PThreadExit _ : is)
  =  do
     let (after, at) = ppoints r
     (_, _, rel) <- processLdmfd at after end
     return rel


processInstrunction _ l r (B (Op.Rel offset) : is)
  =  do
     let (after, at) = ppoints r
     processB l offset at after

processInstrunction _ l r (Bne (Op.Rel offset) : is )
  =  do
     let (after, at) = ppoints r
     processCondBranch l is offset at after

processInstrunction _ l r (Beq (Op.Rel offset) : is)
  =  do
     let (after, at) = ppoints r
     processCondBranch l is offset at after

processInstrunction _ l r (Bgt (Op.Rel offset) : is)
  =  do
     let (after, at) = ppoints r
     processCondBranch l is offset at after

processInstrunction _ l r (Blt (Op.Rel offset) : is)
  =  do
     let (after, at) = ppoints r
     processCondBranch l is offset at after

processInstrunction _ l r (Bge (Op.Rel offset) : is)
  =  do
     let (after, at) = ppoints r
     processCondBranch l is offset at after

processInstrunction _ l r (Ble (Op.Rel offset) : is)
  =  do
     let (after, at) = ppoints r
     processCondBranch l is offset at after

processInstrunction _ l r (Bls (Op.Rel offset) : is)
  =  do
     let (after, at) = ppoints r
     processCondBranch l is offset at after

processInstrunction _ l r (Bhi (Op.Rel offset) : is) =
  let (after,at) = ppoints r in processCondBranch l is offset at after
processInstrunction _ l r (Blo (Op.Rel offset) : is) =
  let (after,at) = ppoints r in processCondBranch l is offset at after
processInstrunction _ l r (Bhs (Op.Rel offset) : is) =
  let (after,at) = ppoints r in processCondBranch l is offset at after
processInstrunction _ l r (Bcc (Op.Rel offset) : is) =
  let (after,at) = ppoints r in processCondBranch l is offset at after

processInstrunction _ l r (i : is)
  = processStep l r i


processBl
  :: Maybe Proc
  -> Label
  -> Label
  -> Integer
  -> Int
  -> StateT TraceState IO (ProcedureControl, (Label, Label))

processBl Nothing at after offset drop
  = let at' = ppoint at
        source = succ at
        sink = case at of
                    NodeL l -> NodeL l { labelId = succ (succ at') }
                    HookL l -> NodeL l { labelId = succ (succ at') }
                    _ -> error (show (at, after))
    in return (Call [], (sink, source))


processBl (Just p') at after offset drop
  = do
    control <- gets control
    afterCall <- gets call

    let (label, hook) = case after of
                             NodeL l -> (l, procedure l)
                             CallL l -> (l, procedure l)

        at' = ppoint at
        after' = (ppoint at) + (offset `div` 4)
        source = if afterCall
                    then HookL label { labelId =  at'+ 1, procedure = hook}
                    else NodeL label { labelId =  at'+ 1}
        rel = (CallL label { labelId =  after'+1, procedure = p'}, source)

    case control of
         Call bls
          -> do
             let new = bls ++ (BlCall p' ):[]
             return (Call new, rel)

         Return bls
          -> do
             let new = bls ++ (BlCall p'):[]
             return (Call new, rel)

processLdmfd
  :: Label
  -> Label
  -> Integer
  -> StateT TraceState IO (Proc, ProcedureControl, [(Label, Label)])

processLdmfd at (NodeL label@Identifier { procedure = p }) _ = do
  ctr <- gets control
  let destination = ExitL Identifier { labelId = -1, procedure = p, ilvpos = Nothing }
  -- Every syntactic return is retained. The dynamic caller stack, not the
  -- order in which procedure bodies appear in the source, selects its target.
  return (p, ctr, [(destination, NodeL label { labelId = ppoint at + 1 })])


processB
  :: (Stateable a) =>
  [Rel a] -> Integer -> Label -> Label
  -> StateT TraceState IO [(Label, Label)]

processB l offset at (NodeL after)
  = do
    afterCall <- gets call
    p@Proc { procId = id, procName = name } <- gets proc
    modify (\ state@TraceState {} -> state {call = False} )
    if offset > 0
       then let after' = (ppoint at) + (offset `div` 4)
                sink = NodeL after { labelId = after'+1 }
                source = if afterCall
                            then HookL after {labelId = (ppoint at)+1,  procedure = p }
                            else NodeL after {labelId = (ppoint at)+1  }
            in return [(sink, source)]
       else branchWithNegOffset l offset at (NodeL after)

processB l offset at (CallL after)
  = do
    afterCall <- gets call
    p@Proc { procId = id, procName = name } <- gets proc
    modify (\ state@TraceState {} -> state {call = False} )
    if offset > 0
       then let after' = (ppoint at) + (offset `div` 4)
                sink = if afterCall
                          then CallL after { labelId = after'+1, procedure = p }
                          else CallL after { labelId = after'+1 }
                source = if afterCall
                            then  HookL after {labelId = (ppoint at)+1, procedure = p }
                            else  NodeL after {labelId = (ppoint at)+1  }
            in return [(sink, source)]
       else branchWithNegOffset l offset at (NodeL after)

processB l offset at after
  = error $ "processB " ++ show after



branchWithNegOffset
  :: (Stateable a) =>
     [Rel a] -> Integer -> Label -> Label
     -> StateT TraceState IO [(Label, Label)]

branchWithNegOffset l offset at ( NodeL lafter@Identifier { labelId =  af } )
  =  let destination = ppoint at + 1 + offset `div` 4
         sink = NodeL lafter { labelId = destination }
         source = Head lafter { labelId = (ppoint at)+1 }
     in return [(sink,  source)]

branchWithNegOffset l offset at ( CallL lafter@Identifier { labelId =  af } )
  =  let destination = ppoint at + 1 + offset `div` 4
         sink = CallL lafter { labelId = destination }
         source = Head lafter { labelId = (ppoint at)+1 }
     in return [(sink, source)]



branchWithPosOffset
  :: Labeled a =>
  [Instruction] -> Integer -> a -> Label
  -> StateT TraceState IO [(Label, Label)]

branchWithPosOffset is offset at (NodeL label@Identifier { labelId = af })
  = let after' = ppoint at + 1 + (offset `div` 4)
        sink  = NodeL  label { labelId = after' }
        source = Head label { labelId = (ppoint at)+1 }
    in return ((sink, source):[])


processCondBranch
  :: (Stateable a) => [Rel a]
  -> [Instruction]
  -> Integer
  -> Label
  -> Label
  -> StateT TraceState IO [(Label, Label)]

processCondBranch l is offset at after
  = do
    lTab <- gets table
    let l' = filterSameSourceOrSink l
        drop = fromIntegral (1 + length l - length l') :: Word32
        pc = fromIntegral ((length l') - 1) * 4 :: Word32
        NodeL label@Identifier { procedure = p } = after

    jump <- if offset > 0
               then branchWithPosOffset is offset at after
               else branchWithNegOffset l' offset at after

    let skip = (NodeL label { labelId = (ppoint at)+2 } ,
                NodeL label { labelId = (ppoint at)+1 } )

    return (jump ++ skip:[])

destination
  :: SymbolTable
  ->  Word32
  ->  StateT TraceState IO (Int, String)

destination lTab pc
  = case [address | (_,address) <- lTab, address <= pc] of
      [] -> error ("SOURCE CFG UNKNOWN: no code label at or before " ++ show pc)
      addresses -> case symbolAt lTab (maximum addresses) of
        Just named -> return named
        Nothing -> error "SOURCE CFG UNKNOWN: inconsistent code symbol table"

-- Symbol-table storage order is not a source property. Co-located labels
-- denote the same address; prefer the named entry/procedure over local aliases
-- consistently when constructing the legacy procedure annotations.
symbolAt :: SymbolTable -> Word32 -> Maybe (Int,String)
symbolAt symbols address = case sortOn priority
  [(index,name) | (index,(name,location)) <- zip [0..] symbols, location == address] of
    first:_ -> Just first
    [] -> Nothing
  where
    priority (_,name) = (if name == "main" then 0 :: Int
                        else if "." `isPrefixOf` name then 2 else 1,name)


filterSameSourceOrSink
  :: Stateable a => [Rel a]
  -> [Rel a]

filterSameSourceOrSink l
  = let f accum (Rel (s2,i,s1))
          = case accum of
                 [] -> (Rel (s2,i,s1)):[]
                 xs -> let  (Rel (s2',i', s1')) = last xs
                            sameSource = ppoint (getLabel s1) == ppoint (getLabel s1')
                            sameSink   = ppoint (getLabel s2) == ppoint (getLabel s2') &&  i==i'
                       in  if sameSource || sameSink
                              then  accum
                              else  accum ++ (Rel (s2,i, s1)):[]
    in foldl f [] l



blockSize
  :: Stateable a => [Rel a]
   -> Integer
   -> Label
   -> Integer

blockSize l after' after
  = let f r = let at' = source r
              in if (ppoint at') >= after' && (ppoint at') <= (ppoint after)
                    then True
                    else False
        l'=  map source [ r | r <- l, f r ]
        a = length l'
        b = length $ nub l'
     in toInteger (a - b)


-- | Independently reconstruct each instruction occurrence's syntactic control
-- obligations from the loaded image. This check does not use the relation
-- builder's mutable procedure bookkeeping, Eq Rel, or its sorting convention.
-- It precedes value analysis: an allegedly infeasible invariant cannot excuse
-- a missing branch alternative or an instruction removed by the frontend.
validateProgramRelations :: Program.Program -> [Rel (St a)] -> Either String ()
validateProgramRelations program relations = do
  require (not (null image)) "empty instruction image"
  require (all (\r -> let p = ppoint (source r) in p >= 0 && p < size) relations)
    "relation source is outside the instruction image"
  mapM_ checkOccurrence (zip [0..] image)
  where
    image = Program.instructions program
    size = toInteger (length image)
    byPoint = Map.fromListWith (++) [(ppoint (source r),[r]) | r <- relations]
    require yes reason = unless yes (Left ("SOURCE CFG UNKNOWN: " ++ reason))
    target point offset = do
      require (offset `mod` 4 == 0) "unaligned direct branch offset"
      let destination = point + offset `div` 4
      require (destination >= 0 && destination < size)
        "direct branch target is outside the instruction image"
      return destination
    direct instruction = case instruction of
      B operand -> Just (False,operand)
      Bl operand -> Just (False,operand)
      Beq operand -> Just (True,operand)
      Bne operand -> Just (True,operand)
      Bgt operand -> Just (True,operand)
      Blt operand -> Just (True,operand)
      Bge operand -> Just (True,operand)
      Ble operand -> Just (True,operand)
      Bls operand -> Just (True,operand)
      Bhi operand -> Just (True,operand)
      Blo operand -> Just (True,operand)
      Bhs operand -> Just (True,operand)
      Bcc operand -> Just (True,operand)
      _ -> Nothing
    checkOccurrence (point,instruction) = do
      expected <- case direct instruction of
        Just (conditional,Op.Rel offset) -> do
          destination <- target point offset
          let kind = case instruction of Bl _ -> 2; _ -> 0
          return $ if conditional then [(destination,1),(point+1,0)]
                   else [(destination,kind)]
        Just _ -> Left "SOURCE CFG UNKNOWN: unresolved direct control operand"
        Nothing -> case instruction of
          Bx _ -> Left "SOURCE CFG UNKNOWN: indirect branch needs a target-set contract"
          Ldmfd _ (Mrg registers) | R15 `elem` registers -> return [(-1,3)]
          Ann1 _ -> Left "SOURCE CFG UNKNOWN: metadata occurred in the instruction image"
          Ann2 _ _ -> Left "SOURCE CFG UNKNOWN: metadata occurred in the instruction image"
          Ann3 _ _ _ -> Left "SOURCE CFG UNKNOWN: metadata occurred in the instruction image"
          _ -> return [(point+1,0)]
      let actual = Map.findWithDefault [] point byPoint
          shape relation = (ppoint (sink relation),
            if exit (sink relation) then 3 else if bl (sink relation) then 2
            else if heads (source relation) && isConditional instruction then 1 else 0)
      require (all ((== Exec instruction) . expr) actual)
        ("instruction identity differs at byte address " ++ show (point*4))
      require (sort (map shape actual) == sort expected)
        ("missing or changed successor at byte address " ++ show (point*4) ++
         "; expected " ++ show expected ++ ", supplied " ++ show (map shape actual))
    isConditional instruction = case direct instruction of
      Just (conditional,_) -> conditional
      Nothing -> False

