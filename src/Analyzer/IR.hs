-----------------------------------------------------------------------------
--
-- Module      :  Analyzer.IR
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

module Analyzer.IR ( CFG (..), labels , prefixBefore, cut, cut2, headG, tailG, normalize, toList,
       transform, insertInterleave, enumerate, colorfyG, TransformState(..)

) where


-----------------------------------------------------------------------------
-- Standard libraries.
-----------------------------------------------------------------------------
import Data.List
import Data.Maybe
import qualified Data.Map as Map
import Control.Monad (when)
import Control.Monad.Reader hiding (lift,join)
import Control.Monad.State hiding (lift,join)

-----------------------------------------------------------------------------
-- Local libraries.
-----------------------------------------------------------------------------
import Analyzer.Semantics
import Analyzer.Label
import Analyzer.Certificate
import Analyzer.Operators
import Arm.Instruction

data CFG a = Seq (CFG a) (CFG a)
           | Rec (CFG a) (CFG a)
           | Iter (CFG a) (CFG a)
           | Leaf (Rel a)
           | Leaf2 (Rel a)
           | End (Rel a)
           | LeafInLv (Rel a) (CFG a)
           | Choice (Rel a) (CFG a) (CFG a)
           | Conc (Rel a) (CFG a) (CFG a)
           | InLv (CFG a) (CFG a) (CFG a)
           | EmptyGraph
           deriving (Eq)


instance Stateable a => Show (Rel a) where
  show (r) = show (expr r) ++ " {" ++ show (ppoints r) ++ "} "

instance Stateable a => Show (CFG a) where
  show (Seq a b) =  " (" ++ show a ++ " * " ++ show b ++ ") "
  show (Rec a b) =  " (" ++ show a ++ " + " ++ show b ++ ") "
  show (Iter a b) =  " (" ++ show a ++ " $ " ++ show b ++ ") "
  show (Leaf a)  = let s = source a
                   in if root s
                         then "\nPROCEDURE= " ++  show ((procName . parent . source) a) ++ "\n" ++ show (expr a)
                         else if hook s
                                 then "\nHOOK= " ++ show ((procName . parent . source) a) ++ "\n" ++ show (expr a)
                                 else if bl (sink a)
                                         then "\nCALL " ++ show ((section . parent . sink
                                         ) a) ++ " = " ++ show a -- (expr a)
                                         else show a -- (expr a)
  show (Leaf2 a)  = let s = source a
                    in if root s
                         then "\nPROCEDURE= " ++  show ((procName . parent . source) a) ++ "\n" ++ show (expr a)
                         else if hook s
                                 then "\nHOOK= " ++ show ((procName . parent . source) a) ++ "\n" ++ show (expr a)
                                 else if bl (sink a)
                                         then "\nCALL " ++ show ((section . parent . sink
                                         ) a) ++ " = " ++ show a --(expr a)
                                         else show a -- (expr a)
  show (End a) = "# " ++ show a ++ " #"
  show (Choice r a b) =  " ( alt " ++ show r ++ " * " ++ show a ++ " / " ++ show b ++ " * wide) "
  show (Conc r a b) = " ( conc " ++ show r ++ " * " ++ show a ++ " <=> " ++ show b ++ ") "
  show (InLv r a b) = " [ inlv <<" ++ show r ++ ">> \n" ++ show a ++ "\n <||> \n" ++ show b ++ "] "
  show (LeafInLv r c) = "\nTRACE OF\n" ++ show (expr r) ++ "\nINSIDE\n" ++ show c
  show EmptyGraph = " id "


toList
  :: (Stateable a) => CFG a
  -> [Rel a]

toList cfg
  = (sort . nub)  (toList_ [] cfg)
    where toList_ r EmptyGraph = r
          toList_ r (Leaf a)  = sort $ nub (a:r)
          toList_ r (Leaf2 a)  = sort $ nub (a:r)
          toList_ r (LeafInLv a graphB)  = sort $ nub (a:r) ++ toList_ [] graphB
          toList_ r (Rec (Leaf b) graph) = toList_ [] graph ++ b:r
          toList_ r (Iter (Leaf b) graph) = toList_ [] graph ++ b:r
          toList_ r (Choice c graphA graphB) = toList_  (toList_ (c:r) graphB) graphA
          toList_ r (Seq graphA graphB) = toList_ (toList_ r graphB) graphA
          toList_ r (Conc c graphA graphB) = toList_  (toList_ (c:r) graphB) graphA

headG
  :: Stateable a => CFG a
  -> CFG a
headG (Leaf a)
   = (Leaf a)
headG (Seq EmptyGraph graph)
   = headG graph
headG (Seq graph EmptyGraph)
   = headG graph
headG (Seq graph (Leaf a) )
   = headG graph
headG (Seq graphA graphB )
   = headG graphA


headG_
  :: Stateable a => CFG a
  -> (Maybe (Rel a), CFG a)
headG_ (Leaf a)
   = (Just a, EmptyGraph)
headG_ (Seq EmptyGraph graph)
   = headG_ graph
headG_ (Seq graph EmptyGraph)
   = headG_ graph
headG_ (Seq (Leaf a) graph)
   = (Just a, graph)
headG_ (Seq a b)
   = let (r,g) = headG_ a
     in (r, Seq g b)

headG_ (Iter head body )
   = (Nothing, Iter head body)
headG_ (Rec head body )
   = (Nothing, Rec head body)
headG_ (Conc c head body )
   = (Nothing, Conc c head body)
headG_ (Choice c right left )
   = (Nothing, Choice c right left)
headG_ other = error ("headG_ " ++ show other)




tailG
  :: (Stateable a) => CFG a
  ->  (CFG a, Maybe (Rel a))

tailG (Leaf a)
   = (EmptyGraph, Just a)

tailG (Seq EmptyGraph (Leaf a))
   = (EmptyGraph, Just a)

tailG (Seq (Leaf a) (Leaf b))
   = (Seq (Leaf a) EmptyGraph, Just b)

tailG (Seq graph (Leaf b))
   = (graph, Just b)

tailG (Rec head body )
   = (Rec head body, Nothing)

tailG (Seq graphA graphB)
   = let (cfg, a) = tailG graphB
     in (Seq graphA cfg, a)

tailG EmptyGraph = (EmptyGraph, Nothing)

tailG other = error ("tailG: " ++ show other)



labels accum (Leaf a)
  = accum ++ (source a):[]
labels accum (Seq EmptyGraph (Leaf a))
  = accum ++ (source a):[]
labels accum (Seq (Leaf a) EmptyGraph)
  = accum ++ (source a):[]
labels accum (Seq (Leaf a) (Leaf b))
  = accum ++ (source a):[] ++ (source b):[]
labels accum (Seq graph (Leaf b))
  = (labels accum graph) ++ (source b):[]
labels accum (Choice c graphA graphB)
  = labels (labels (accum ++ (source c):[]) graphA) graphB
labels accum (Rec (Leaf b) graph)
  = labels (accum ++ (source b):[]) graph
labels accum (Iter (Leaf b) graph)
  = labels (accum ++ (source b):[]) graph
labels accum (Seq graphA graphB)
  = labels (labels accum graphA) graphB
labels accum EmptyGraph
  = accum
labels accum other
  = error $ "labels " ++ show other


-- | Factor a continuation only when every completing path reaches its exact
-- entry. Divergent paths remain in any preserved loop prefix. A shared reachable
-- label alone is insufficient: it may occur in just one branch. No numerical
-- ordering of instruction addresses is used here.
--
-- The Boolean records whether every completed finite prefix reaches the boundary.
-- Nothing records a partial boundary (or an unsupported constructor), so Seq
-- cannot accidentally continue past a boundary encountered on only one arm.
prefixBefore :: Stateable a => Label -> CFG a -> Maybe (CFG a)
prefixBefore boundary graph = do
  (prefix, reached) <- split graph
  if reached then Just (normalize prefix) else Nothing
  where
    split EmptyGraph = Just (EmptyGraph, False)
    split leaf@(Leaf edge)
      | source edge == boundary = Just (EmptyGraph, True)
      | otherwise = Just (leaf, False)
    split (Seq first second) = do
      (prefix, reached) <- split first
      if reached then Just (prefix, True) else do
        (suffix, reached') <- split second
        Just (Seq prefix suffix, reached')
    split (Choice guard taken skipped)
      | source guard == boundary = Just (EmptyGraph, True)
      | otherwise = do
          (taken', reachedTaken) <- split taken
          (skipped', reachedSkipped) <- split skipped
          if reachedTaken == reachedSkipped
            then Just (Choice guard taken' skipped', reachedTaken)
            else Nothing
    -- Preserve a loop in its entirety unless factoring at its entry. A point
    -- inside the body need not occur on every execution, and removing the loop
    -- head would change the iteration language.
    split loop@(Rec (Leaf guard) body)
      | source guard == boundary = Just (EmptyGraph, True)
      | boundary `elem` labels [] body = Nothing
      | otherwise = Just (loop, False)
    split _ = Nothing

cut :: Stateable a => Bool -> Label -> CFG a -> IO (CFG a)
cut dbg boundary graph = case prefixBefore boundary graph of
  Just prefix -> do
    when dbg (putStrLn ("CUT AT= " ++ show boundary))
    return prefix
  Nothing -> ioError (userError
    "CONTROL FLOW UNKNOWN: no common continuation at the requested cut")



insertInterleave
  :: Stateable a => Label
  -> CFG a
  -> CFG a
  -> IO (CFG a)

insertInterleave label (Leaf a) interleave
  = do
    if sink a == label
       then return $ Seq (Leaf a) interleave
       else return (Leaf a)

insertInterleave label (Seq a b) interleave
  = do
    a' <- insertInterleave label a interleave
    b' <- insertInterleave label b interleave
    return $ Seq a' b'

insertInterleave label (Rec l graph) interleave
   =  do
      graph' <- insertInterleave label graph interleave
      return $ Rec l graph'

insertInterleave label (Choice c a b) interleave
  = do
    a' <- insertInterleave label a interleave
    b' <- insertInterleave label b interleave
    return $ (Choice c a' b')

insertInterleave label EmptyGraph interleave
  = return EmptyGraph

insertInterleave label (Leaf2 a) interleave
  = return (Leaf2 a)

cut2
  :: Stateable a => Label
  -> CFG a
  -> IO (CFG a)

cut2 label (Leaf a)
  = do
    if source a /= label
       then return EmptyGraph
       else return (Leaf a)

cut2 label (Seq graph EmptyGraph)
  = cut2 label graph

cut2 label (Seq graph (Leaf b))
  = do
    g <- cut2 label (Leaf b)
    case g of
         EmptyGraph  -> cut2 label graph
         _   ->  return $ Seq graph (Leaf b)

cut2 label (Seq graph (Rec (Leaf b) body))
  = do
    g <- cut2 label body
    case (g, g == body) of
         (EmptyGraph, _) -> cut2 label graph
         (_, False)  ->  return $ Seq graph (Seq (Leaf b) g)
         (_, True)   ->  return $ Seq graph (Rec (Leaf b) body)


cut2 label EmptyGraph
  = return EmptyGraph

cut2 label (Seq a b)
  = error $ "cut2 " ++ show a ++ "\n\n" ++ show b


enumerate EmptyGraph c
  = (EmptyGraph, c)

enumerate (Leaf (Rel (b, e, a))) c
  = ((Leaf (Rel (setILvPos b (c+1), e, setILvPos a c))), c+1)

enumerate (Leaf2 (Rel (b, e, a))) c
  = ((Leaf2 (Rel (setILvPos b (c+1), e, setILvPos a c))), c+1)

enumerate (Seq a b) c
  = let (a',c') = (enumerate a c)
        (b',c'') = (enumerate b c')
    in ((Seq a' b'), c'')

enumerate other _
 = error $ "enumerate " ++ show other



normalize (Seq EmptyGraph a) = a

normalize (Seq a EmptyGraph) = a

normalize (Leaf a) = Leaf a

normalize (End a) = End a

normalize (Leaf2 a) = Leaf2 a

normalize (LeafInLv a b) = LeafInLv a b

normalize (Seq (Seq a b) c)
   = let a' = normalize a
         b' = normalize b
         c' = normalize c
     in normalize (Seq a' (Seq b' c'))

normalize (Seq a b)
   = Seq (normalize a) (normalize b)

normalize (Rec l graph)
   = Rec l (normalize graph)

normalize (Iter l graph)
   = Iter l (normalize graph)

normalize (Choice c a b)
   = Choice c (normalize a) (normalize b)

normalize (Conc c a b)
   = Conc c (normalize a) (normalize b)

normalize EmptyGraph
   = EmptyGraph

normalize other
   = error $ "normalize " ++ (show other)

sinkNodes
  :: (Show a, Stateable a) =>
     (a, a, a, a) -> Map.Map (Integer, Integer) Loop -> Bool

sinkNodes (a, b, c, d) edges
  = let  id = ppoint . getLabel
         filter (k1,k2) _ = (k1 == id a) || (k2 == id b) || (k2 == id c) || (k2 == id d)
         l:ls = Map.elems $ Map.filterWithKey filter edges
    in all (== l) ls

branchInstr (Beq _) = True
branchInstr (Bne _) = True
branchInstr (Bgt _) = True
branchInstr (Bge _) = True
branchInstr (Ble _) = True
branchInstr (Blt _) = True
branchInstr (Blo _) = True
branchInstr (Bls _) = True
branchInstr (Bhi _) = True
branchInstr (Bhs _) = True
branchInstr (B _) = True
branchInstr (Bl _) = True
branchInstr (Bx _) = True
branchInstr (Bcc _) = True
branchInstr instruction = mayWriteProgramCounter instruction


data TransformState =  TransformState { count :: EdgeCount, traceT :: Bool }

transform
  :: (Show a, Stateable a)
  =>  CFG a -> StateT TransformState IO (CFG a)

transform (Seq (Leaf a) EmptyGraph)
  = return (Leaf a)

transform (Seq (Leaf rb) graph)
  = do
    let top = headG_ graph
    case  top of
          (Nothing, graph') -> do
                               graph'' <- transform graph'
                               return $ (Seq (Leaf rb) graph'' )
          (Just ra, graph') -> do
                               loops <- gets count
                               let Rel (sinkA, ia, sourceA) = ra
                                   Rel (sinkB, ib, sourceB) = rb
                                   id = ppoint . getLabel
                                   branchRa = any branchInstr (toListExpr ia)
                                   branchRb = any branchInstr (toListExpr ib)
                                   -- A reduction contracts adjacent straight-line
                                   -- transformers. Equal execution counts alone
                                   -- do not establish either adjacency or a
                                   -- consecutive sequence of instruction addresses.
                                   adjacent = ipoint (sink rb) == ipoint (source ra)
                                     && ppoint (source rb) + toInteger (length (toListExpr ib))
                                          == ppoint (source ra)

                                   sameA = let c = Map.elems $
                                                   Map.filterWithKey (\(k1,k2) _ -> (id sourceA) == k1) loops
                                           in case c of
                                                   (cA:countA) -> if all (== cA) countA then Just cA else Nothing
                                                   [] -> Nothing
                                   sameB = let c = Map.elems $
                                                   Map.filterWithKey (\(k1,k2) _ -> (id sourceB) == k1) loops
                                           in case c of
                                                   (cB:countB) -> if all (== cB) countB then Just cB else Nothing
                                                   [] -> Nothing



                               if adjacent && sameA == sameB
                                  && not ( (hook (source ra)) || (bl (sink ra)) || branchRa ||
                                           (bl (sink rb)) || branchRb || (exit (sink rb)) )
                                  then do
                                       let i = appendExpr ib ia
                                           r = Rel (sinkA, i , sourceB)
                                       transform (Seq (Leaf r) graph')

                                 else do
                                      graph'' <- transform graph
                                      return (Seq (Leaf rb) graph'')

transform (Rec (Leaf b) graph)
  = do
    graph'<- transform graph
    return $ Rec (Leaf b) graph'

transform (Iter (Leaf b) graph)
  = do
    graph'<- transform graph
    return $ Iter (Leaf b) graph'

transform (Choice c graphA graphB)
  = do
    graphA' <- transform graphA
    graphB' <- transform graphB
    return $ Choice c graphA' graphB'

transform (Conc c graphA graphB)
  = do
    graphA' <- transform graphA
    graphB' <- transform graphB
    return $ Conc c graphA' graphB'

transform (Seq graphA graphB)
  = do
    graphA' <- transform graphA
    graphB' <- transform graphB
    return $ Seq graphA' graphB'

transform EmptyGraph = return EmptyGraph
transform (Leaf a)  = return (Leaf a)



colorfyG (Leaf a) = Leaf2 (colorfy InterleavedC a)
colorfyG (Seq a b)
   = Seq (colorfyG a) (colorfyG b)
colorfyG (Rec l graph)
   = Rec l (colorfyG graph)
colorfyG (Iter l graph)
   = Iter l (colorfyG graph)
colorfyG (Choice c a b)
   = Choice c (colorfyG a) (colorfyG b)
colorfyG EmptyGraph
   = EmptyGraph
