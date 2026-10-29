
-----------------------------------------------------------------------------
--
-- Module      :  Analyzer.MOP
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
{-# LANGUAGE NamedFieldPuns  #-}
{-# LANGUAGE FlexibleContexts #-}
module Analyzer.MOP ( MOPState (..), mop, mopStartLabel, validateCFGRelations

) where


-----------------------------------------------------------------------------
-- Standard libraries.
-----------------------------------------------------------------------------
import Control.Monad.State
import Control.Monad (foldM, unless)
import Data.List
import qualified Data.IntMap.Strict as IntMap
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Prelude hiding (seq)

-----------------------------------------------------------------------------
-- Local libraries.
-----------------------------------------------------------------------------
import Analyzer.Semantics hiding (lift)
import Analyzer.Lattice
import Analyzer.Label
import Analyzer.IR
import Arm.Instruction (Instruction (..), mayWriteProgramCounter)

-- The structured graph is admitted by a separate finite control check. Its
-- transitions must cover the original occurrence graph in every explicit
-- calling context. No instruction semantics, loop unfolding or invariant
-- feasibility participates in this source correspondence check.
data SourceFlow a = SourceEnd | SourceStep (Rel a) Int | SourceFork Int Int
type SourceBuild a = StateT (Int, IntMap.IntMap (SourceFlow a)) (Either String)

validateCFGRelations :: Stateable a => [Rel a] -> Label -> CFG a -> Either String ()
validateCFGRelations relations entry graph = do
  (first,(_,program)) <- runStateT (build graph 0)
    (1,IntMap.singleton 0 SourceEnd)
  visit program Map.empty [(first,ppoint entry,[])]
  where
    unknown reason = Left ("SOURCE CFG UNKNOWN: " ++ reason)
    require yes reason = unless yes (unknown reason)
    originals = Map.fromListWith (++) [(ppoint (source r),[r]) | r <- relations]
    sameEdge a b = expr a == expr b &&
      ppoint (source a) == ppoint (source b) &&
      ppoint (sink a) == ppoint (sink b) &&
      heads (source a) == heads (source b) &&
      bl (sink a) == bl (sink b) && exit (sink a) == exit (sink b)

    reserve :: SourceBuild a Int
    reserve = do (n,table) <- get; put (n+1,table); return n
    define n flow = modify (\(next,table) -> (next,IntMap.insert n flow table))
    emit flow = do n <- reserve; define n flow; return n
    build EmptyGraph next = return next
    build (Leaf r) next = case expr r of
      Exec _ -> emit (SourceStep r next)
      _ -> do
        occurrences <- lift (expandGrouped r)
        foldM (\continuation occurrence -> emit (SourceStep occurrence continuation))
          next (reverse occurrences)
    build (Seq first second) next = build second next >>= build first
    build (Choice guard yes no) next = do
      left <- build (Seq (Leaf guard) yes) next
      right <- build no next
      emit (SourceFork left right)
    build (Rec (Leaf guard) body) next = do
      loop <- reserve
      bodyEntry <- build body loop
      guardEntry <- emit (SourceStep guard bodyEntry)
      define loop (SourceFork guardEntry next)
      return loop
    build _ _ = lift (unknown "unsupported recursive or concurrent CFG shape")

    -- Reduction may group straight-line instructions, but the source image
    -- remains authoritative for every constituent occurrence and boundary.
    -- Check the entire block before expanding it for the local control proof.
    expandGrouped relation = do
      instructions <- linear (expr relation)
      require (not (null instructions)) "empty grouped source relation"
      let start = ppoint (source relation)
      require (ppoint (sink relation) == start + toInteger (length instructions) &&
               not (bl (sink relation) || exit (sink relation)))
        "grouped relation changes its source continuation"
      mapM occurrence (zip [start..] instructions)
      where
        linear (Exec instruction) = return [instruction]
        linear (Cons instruction rest) = (instruction:) <$> linear rest
        linear _ = unknown "nonsequential grouped source expression"
        occurrence (point,instruction) = case Map.findWithDefault [] point originals of
          [original] -> do
            require (expr original == Exec instruction)
              "grouped relation changes an instruction occurrence"
            require (ppoint (sink original) == point+1 &&
                     not (heads (source original) || bl (sink original) || exit (sink original)) &&
                     not (directControl instruction))
              "grouped relation crosses a control boundary"
            return original
          _ -> unknown "grouped relation omits a source branch alternative"
    directControl instruction = case instruction of
      B _ -> True; Bl _ -> True; Bx _ -> True
      Beq _ -> True; Bne _ -> True; Bgt _ -> True; Blt _ -> True
      Bge _ -> True; Ble _ -> True; Bls _ -> True; Bhi _ -> True
      Blo _ -> True; Bhs _ -> True; Bcc _ -> True
      _ -> mayWriteProgramCounter instruction

    -- Stop at the next real instruction. The admitted scalar ISA has at most
    -- two syntactic outcomes at a point; more epsilon alternatives cannot
    -- justify omission of one of those outcomes.
    firstSteps program = go Set.empty
      where
        go visited location = do
          require (Set.notMember location visited) "control-only cycle"
          case IntMap.lookup location program of
            Nothing -> unknown "missing structured control node"
            Just SourceEnd -> return [Nothing]
            Just (SourceStep relation next) -> return [Just (relation,next)]
            Just (SourceFork yes no) -> do
              let seen = Set.insert location visited
              left <- go seen yes
              right <- go seen no
              require (length left + length right <= 2)
                "structured choice has no matching source branch"
              return (left ++ right)

    visit _ _ [] = return ()
    visit program checked ((location,point,stack):pending) =
      case Map.lookup location checked of
        Just previous -> do
          require (previous == (point,stack))
            "structured continuation combines different program points or calling contexts"
          visit program checked pending
        Nothing -> do
          next <- firstSteps program location
          let seen = Map.insert location (point,stack) checked
          case next of
            [Nothing] -> do
              require (point == -1 && null stack)
                "source execution falls through or loses a calling continuation"
              visit program seen pending
            _ -> do
              require (all present next) "terminal alternative omits a source transition"
              let outgoing = [pair | Just pair <- next]
                  expected = Map.findWithDefault [] point originals
              require (not (null expected) && length expected == length outgoing &&
                       all (\r -> length [() | (actual,_) <- outgoing, sameEdge r actual] == 1)
                           expected)
                ("structured successors do not cover source occurrence " ++ show point)
              let advance (relation,destination)
                    | bl (sink relation) =
                        (destination,ppoint (sink relation),(point+1):stack)
                    | exit (sink relation) = case stack of
                        returnPoint:outer -> (destination,returnPoint,outer)
                        [] -> (destination,-1,[])
                    | otherwise = (destination,ppoint (sink relation),stack)
              visit program seen (map advance outgoing ++ pending)
    present Nothing = False
    present (Just _) = True



type Id = Label

data MOPState a = MOPState { relational :: [Rel a],
                             startLabel :: Id, stopLabel :: Id, lastLabel :: Id,
                             loops :: [Id], insideLoop :: Bool,
                             calls :: [Id],
                             debug :: Bool,
                             threads :: [(Label, CFG a)],
                             noConc :: Bool,
                             expansionFuel :: Maybe Int }

instance Show (MOPState a) where
  show s = "startLabel= " ++ show (startLabel s) ++ "\n"  ++
           "stopLabel= " ++ show (stopLabel s) ++ "\n" ++
           "loops= " ++ show (loops s) ++ "\n" ++
           "insideLoop= " ++ show (insideLoop s) ++ "\n"

mopStartLabel
  :: Stateable a =>
     [Rel a] -> Label

mopStartLabel rel
  = let f r = case source r of
                   RootL l@Identifier { procedure } ->
                     case (section procedure, procName procedure) of
                          ("main","main") -> True
                          _ -> False
                   _ -> False
        index = case findIndex f rel of
                     Just i -> i
                     Nothing -> 0
        Rel (_,_,l) = rel !! index
    in getLabel l



instance Initialize (MOPState a) where
  initial = MOPState { relational = [], startLabel = initial, stopLabel = Empty, lastLabel = Empty,
                       loops = [], insideLoop = False, calls = [], debug = False, threads = [],
                       noConc = True, expansionFuel = Nothing }



seq :: CFG a -> CFG a -> (CFG a)
seq graph new = (Seq graph new)

rec :: CFG a -> CFG a  -> (CFG a)
rec test body =  (Rec test body)

iter :: CFG a -> CFG a  -> (CFG a)
iter ldmfd body =  (Iter ldmfd body)

mop
   :: (Show a,  Stateable a) =>
   CFG a -> StateT (MOPState a) IO (CFG a)

mop s
   = do
     -- Graph construction precedes value analysis and may otherwise expand an
     -- unsupported recursive call or unconditional cycle forever. This is an
     -- admission budget for syntax expansion, never an execution-count bound.
     -- Every recursive arm consumes the same state-threaded budget; restoring
     -- a continuation must not replenish it.
     remaining <- gets expansionFuel
     case remaining of
       Nothing -> return ()
       Just n | n > 0 -> modify (\state -> state {expansionFuel = Just (n-1)})
              | otherwise -> liftIO $ ioError (userError
                  "CONTROL FLOW UNKNOWN: CFG construction budget exhausted")
     state <- get
     start <- gets startLabel
     stop <- gets stopLabel
     cs <- gets calls
     last <- gets lastLabel
     dbg <- gets debug
     c <- control
     case dbg of
          True ->  liftIO $ putStrLn ("\n" ++ show state ++ "\n" ++ show c ++ "\n" )
          False -> return ()

     case  c  of
           Break -> return s
           Halt ->  return s
           Step i1 ->  sequential i1 s
           Branch is -> multiple is s >>= mop

sequential
  :: (Show a, Stateable a) =>
      Int -> CFG a -> StateT (MOPState a)  IO (CFG a)

sequential i1 s
   = do
     rec <- gets insideLoop
     rel <- gets relational
     start <- gets startLabel
     stop <- gets stopLabel
     cs <- gets calls
     last <- gets lastLabel

     let  r = rel !! i1
          after' = sink r
          s' = s `seq` (Leaf r)
          isRec = if rec then rec
                         else if   (ppoint after') > 0
                              then (ppoint start) > (ppoint after')
                              else False

     -- Graph construction precedes value analysis, so reachability is not
     -- established here. Do not unfold an unconditional self-edge forever
     -- or turn it into a terminal node. Establishing a finite bound for a
     -- program containing this shape requires a reachability argument.
     case expr r of
       Exec (B _) | ppoint (source r) == ppoint (sink r) ->
         liftIO $ ioError (userError
           "LOOP BOUND UNKNOWN: unconditional self-loop requires a reachability argument before a finite bound can be established")
       _ -> return ()

     if (ppoint after') > (ppoint last)
        then modify (\ state@MOPState {} -> state { startLabel = after', lastLabel = after', insideLoop = isRec } )
        else modify (\ state@MOPState {} -> state { startLabel = after', insideLoop = isRec } )

     if (ppoint after') == (ppoint stop)
        then return s'
        else  case after' of
                   CallL x ->
                         do
                         let start' = succ start
                         modify (\ state@MOPState {} -> state {calls = cs ++ start':[] } )
                         s'' <- mop s'
                         case parent start' == parent (CallL x) of
                              False -> do
                                      modify (\ state@MOPState {} -> state {startLabel = start' } )
                                      mop s''
                              True -> return s''

                   _  -> mop s'

threadState rel
  = initial {  relational = rel, startLabel = initial, stopLabel = mopStartLabel rel }


multiple :: (Show a,  Stateable a) =>
            (Int,Int) -> CFG a -> StateT (MOPState a)  IO (CFG a)

multiple (i1,i2) state
   = do
     rel <- gets relational
     let r = rel !! i1
         s = rel !! i2
         (b1, head) = ppoints r

     case head of
          -- A branch to its own address is a loop with an empty body. The
          -- recursive constructor already handles start == stop; classifying
          -- it as a forward choice would discard the repeated continuation.
          Head _ -> if  (ppoint b1) <= (ppoint  head)
                        then recursive (i1,i2) state
                        else parallel (i1,i2) state
          _ -> onepass (i1,i2) state


onepass :: (Show a,  Stateable a) =>
             (Int,Int) ->  CFG a -> StateT (MOPState a) IO (CFG a)

onepass (i1,i2) arg
  = do
    state <- get
    cs <- gets calls
    let rel = relational state
    let r = rel !! i1
        s = rel !! i2
        (_,head) = ppoints r
        (site2:site1:_) = reverse cs
        start = site2
        stop = head

    modify (\ state@MOPState {} -> state {startLabel = start, stopLabel = stop } )
    inner <- mop EmptyGraph

    let loop =  (Leaf r) `seq` inner

    modify (\ state@MOPState {} -> state {startLabel = Empty, stopLabel = Empty} )
    return $ arg `seq` ((Leaf s) `iter` inner) `seq` (Leaf r)


recursive :: (Show a,  Stateable a) =>
             (Int,Int) ->  CFG a -> StateT (MOPState a) IO (CFG a)

recursive (i1,i2) arg
   = do
     state <- get
     prevStop <- gets stopLabel
     lps <- gets loops
     let rel = relational state
     let r = rel !! i1
         s = rel !! i2
         (b1,head) = ppoints r
         (b2,head_) = ppoints s
         start = b1
         stop = head
         start' = b2

     modify (\ state@MOPState {} -> state {startLabel = start, stopLabel = stop, loops = lps ++ stop:[]} )

     inner <- mop EmptyGraph
     let body = (Leaf r) `rec` inner

     let lps' = delete head lps
         stop' = case lps' of
                     [] -> Empty
                     xs -> Data.List.last lps'

     modify (\ state@MOPState {} -> state {startLabel = start', stopLabel = stop', loops = lps'} )

     return $ arg `seq` body `seq` (Leaf s)


parallel :: (Show a,  Stateable a) =>
            (Int,Int) ->  CFG a -> StateT (MOPState a) IO (CFG a)

parallel (i1,i2) arg
   = do
     state <- get
     prevStop <- gets stopLabel
     let rel = relational state
     let r = rel !! i1
         s = rel !! i2
         (b1, head) = ppoints r
         (b2, fork)   = ppoints s
         startLft = b1
         startRht = b2
         stop = head

     lps <- gets loops
     let  break = if  not (null lps) && b1 > last lps
                      then True
                      else False

     modify (\ state@MOPState {} -> state {startLabel = startLft, stopLabel = stop, debug = False } )
     lft <- mop EmptyGraph

     inside <- gets insideLoop

     modify (\ state@MOPState {} -> state {startLabel = startRht, stopLabel = stop, debug = False } )
     rht <- mop EmptyGraph
     modify (\ state@MOPState {} -> state { debug = False } )

     if not inside
        then do

             let lft_labels = labels [] lft
                 rht_labels = labels [] rht
                 -- Reachability in both suffixes does not make a label a
                 -- common continuation. Factor only an exact boundary reached
                 -- on every completing path of each arm. The ordinary forward
                 -- case keeps complete arms if factoring is unavailable;
                 -- existing loop-exit handling below is unchanged.
                 continuations =
                   [(j, leftPrefix, rightPrefix) |
                     j <- nub (intersect lft_labels rht_labels),
                     Just leftPrefix <- [prefixBefore j lft],
                     Just rightPrefix <- [prefixBefore j rht]]
             case continuations of
                  (j,lft',rht'):_ -> do

                         let lft'' = Seq (Leaf r) lft'
                             rht'' = Seq (Leaf s) rht'

                         modify (\ state@MOPState {} -> state {lastLabel = j } )
                         modify (\ state@MOPState {lastLabel} -> state {startLabel = lastLabel, stopLabel = prevStop} )

                         if (noConc state) --TODO
                            then if not break
                                    then return $ arg `seq` (Choice r lft'  rht'')
                                    else return $ arg `seq` (Choice r EmptyGraph  rht'')

                            else return $ arg `seq` (Conc r lft'  rht'')
                  [] -> do
                       let lft' = Seq (Leaf r) lft
                           rht' = Seq (Leaf s) rht

                       if   (noConc state)
                            then if break
                                   then return $ arg `seq` (Choice r EmptyGraph rht')
                                   else return $ arg `seq` (Choice r lft rht')
                            else return $ arg `seq` (Conc r lft rht')


        else do
             modify (\ state@MOPState {} -> state { stopLabel = prevStop } )
             return $ arg `seq` ((Leaf r) `rec` lft `seq` (Leaf s) `seq` rht)



data Control = CallStep Int | Step Int | Branch (Int, Int) | Halt | Break deriving Show


control
  :: Stateable a => StateT (MOPState a) IO Control
control
  =  do
     rel <- gets relational
     start <- gets startLabel
     stop <- gets stopLabel
     lps <- gets loops
     let lps' = map ppoint lps
     let  fetch l r  =  if ppoint l == (ppoint . source) r then True else False
          fetch_ l r =  case (pos l, (pos . source) r) of
                             (Just a, Just b) -> error $ "control 1 " ++  (show (a,b))
                             _ -> False
          ix = findIndices (fetch start) rel
          ix_ = findIndices (fetch_ start) rel
     if  (ppoint start) == (ppoint stop)
         then return Break
         else
         case  ix of
               [] -> return Halt
               [i] -> return (Step i)
               --(i1:i2:[]) -> case elem start lps of
               (i1:i2:[]) -> case elem (ppoint start) lps' of
                                  False -> do
                                          --liftIO $ putStrLn $ "loop found " ++ show (start, lps)
                                          return (Branch (i1,i2))
                                  True -> do
                                         --liftIO $ putStrLn $ "NO loop found " ++ show (ppoint start, lps')
                                         --return (Step i2)
                                         return Halt
               other -> error $ "control 2 " ++ show other





