module CFGCompositionTests (runCFGCompositionTests) where

import Control.Exception (SomeException, displayException, try)
import Control.Monad (forM_, unless)
import Control.Monad.State (evalStateT)
import Data.List (isInfixOf, sortOn)
import qualified Data.Map as Map
import qualified Data.Set as Set
import System.Timeout (timeout)
import qualified Analyzer.IR as IR
import Analyzer.Label
import Analyzer.Lattice (Initialize (initial))
import qualified Analyzer.MOP as MOP
import Analyzer.Semantics
import Arm.Instruction
import qualified Arm.Operand as Operand
import Arm.RegisterName (RegisterName (R0))

-- These fixtures describe acyclic, single-procedure relation graphs directly.
-- The oracle follows their edges; it does not use MOP, cut, labels or toList.
-- Guards are nondeterministic here: graph restructuring must preserve both
-- syntactic alternatives independently of subsequent abstract feasibility.
type Relation = Rel (St ())
type Event = (Integer, Integer, String)
type Trace = [Event]

node :: Integer -> Label
node point = NodeL (Identifier point (Proc 1 "main" "main") Nothing)

relation :: Bool -> Integer -> Integer -> Instruction -> Relation
relation taken from to instruction = Rel
  (state (node to), Exec instruction, state start)
  where
    start = if taken then Head (identifier (node from)) else node from
    state label = St label Map.empty Map.empty (0,0)

step :: Integer -> Integer -> Relation
step from to = relation False from to
  (Mov (Operand.Reg R0) (Operand.Con (fromInteger from)))

jump :: Integer -> Integer -> Relation
jump from to = relation False from to (B (Operand.Rel ((to-from)*4)))

guard :: Integer -> Integer -> Integer -> [Relation]
guard from taken skipped =
  [relation True from taken instruction, relation False from skipped instruction]
  where instruction = Beq (Operand.Rel ((taken-from)*4))

-- A grouped straight-line relation expands to its original instruction
-- occurrences. The final instruction retains the relation's exit endpoint.
events :: Relation -> Trace
events edge =
  [(start + offset, if offset == count-1 then end else start + offset + 1,
    show instruction) |
    (offset,instruction) <- zip [0..] instructions]
  where
    start = ppoint (source edge)
    end = ppoint (sink edge)
    instructions = toListExpr (expr edge)
    count = toInteger (length instructions)

rawTraces :: [Relation] -> Integer -> [Trace]
rawTraces relations = walk Set.empty
  where
    walk visited point
      | Set.member point visited = error "CFG trace fixture unexpectedly contains a cycle"
      | otherwise = case [edge | edge <- relations, ppoint (source edge) == point] of
          [] -> [[]]
          outgoing -> [events edge ++ suffix | edge <- outgoing,
            suffix <- walk (Set.insert point visited) (ppoint (sink edge))]

structuredTraces :: IR.CFG (St ()) -> [Trace]
structuredTraces IR.EmptyGraph = [[]]
structuredTraces (IR.Leaf edge) = [events edge]
structuredTraces (IR.Seq first second) =
  [prefix ++ suffix | prefix <- structuredTraces first, suffix <- structuredTraces second]
structuredTraces (IR.Choice edge taken skipped) =
  map (events edge ++) (structuredTraces taken) ++ structuredTraces skipped
structuredTraces unexpected = error
  ("acyclic CFG trace fixture acquired an unsupported constructor: " ++ show unexpected)

check :: String -> Bool -> IO ()
check description condition = unless condition (fail description)

checkTraces :: String -> [Relation] -> Integer -> IR.CFG (St ()) -> IO ()
checkTraces name relations entry graph = do
  let expected = Set.fromList (rawTraces relations entry)
      actual = Set.fromList (structuredTraces graph)
      exits = Set.fromList [ppoint (sink edge) | edge <- relations,
        all ((/= ppoint (sink edge)) . ppoint . source) relations]
      connected trace = case trace of
        [] -> False
        (start,_,_):_ -> start == entry &&
          and [end == next | ((_,end,_),(next,_,_)) <- zip trace (drop 1 trace)] &&
          Set.member (let (_,end,_) = last trace in end) exits
  check (name ++ ": structured path has a disconnected guard or continuation")
    (all connected (Set.toList actual))
  check (name ++ ": graph composition changed instruction/guard/endpoint traces\n" ++
         "missing: " ++ show (Set.toList (expected Set.\\ actual)) ++ "\n" ++
         "extra: " ++ show (Set.toList (actual Set.\\ expected)))
    (actual == expected)

diamond :: Integer -> [Relation]
diamond start = guard start (start+3) (start+1) ++
  [step (start+1) (start+2), jump (start+2) (start+4), step (start+3) (start+4)]

fixtures :: [(String, Int, [Relation])]
fixtures =
  [("straight-line", 1, [step 0 1, step 1 2, step 2 3])] ++
  [(show count ++ " consecutive diamonds", 2^count,
    concatMap diamond [0,4..4*(count-1)] ++ [step (4*count) (4*count+1)]) |
    count <- [1..4]] ++
  [ ("nested fall-through diamond", 3,
      guard 0 6 1 ++ guard 1 4 2 ++
      [step 2 3, jump 3 5, step 4 5, jump 5 7, step 6 7, step 7 8])
  , ("nested taken diamond", 3,
      guard 0 3 1 ++ [step 1 2, jump 2 8] ++ guard 3 6 4 ++
      [step 4 5, jump 5 7, step 6 7, step 7 8, step 8 9])
  , ("nested choice before another diamond", 6,
      guard 0 6 1 ++ guard 1 4 2 ++
      [step 2 3, jump 3 5, step 4 5, jump 5 7, step 6 7, step 7 8] ++
      diamond 8 ++ [step 12 13])
  , ("unequal arms", 2,
      guard 0 5 1 ++
      [step 1 2, step 2 3, step 3 4, jump 4 6, step 5 6, step 6 7])
  , ("empty taken arm", 2,
      guard 0 3 1 ++ [step 1 2, step 2 3, step 3 4])
  , ("empty fall-through body", 2,
      guard 0 2 1 ++ [jump 1 3, step 2 3, step 3 4])
  , ("distinct terminal endpoints", 2,
      guard 0 3 1 ++ [step 1 2, step 3 4])
  , ("nested terminal alternatives", 3,
      guard 0 5 1 ++ guard 1 3 2 ++ [jump 2 4, step 3 4, step 5 6])
  , ("partially shared suffix with early terminal", 3,
      guard 0 5 1 ++ guard 1 3 2 ++
      [jump 2 8, step 3 4, step 4 5, step 5 6, jump 6 9])
  , ("later mandatory continuation", 3,
      guard 0 4 1 ++ guard 1 5 2 ++ [jump 2 4, step 4 5, step 5 6])
  ]

testGraphTraces :: IO ()
testGraphTraces = forM_ fixtures $ \(name,pathCount,unsorted) -> do
  let relations = sortOn (ppoint . source) unsorted
      entry = minimum (map (ppoint . source) relations)
      expected = rawTraces relations entry
  check (name ++ ": malformed oracle fixture")
    (length expected == pathCount && all (not . null) expected)
  built <- timeout 3000000 $ evalStateT (MOP.mop IR.EmptyGraph)
    (initial { MOP.relational = relations, MOP.startLabel = node entry,
               MOP.noConc = True, MOP.debug = False })
  graph <- maybe (fail (name ++ ": CFG construction timed out"))
    (pure . IR.normalize) built
  checkTraces (name ++ " (unreduced)") relations entry graph
  reduced <- evalStateT (IR.transform graph) (IR.TransformState Map.empty False)
  checkTraces (name ++ " (reduced)") relations entry reduced

sequenceGraph :: [IR.CFG a] -> IR.CFG a
sequenceGraph = foldr IR.Seq IR.EmptyGraph

diamondGraph :: Integer -> IR.CFG (St ())
diamondGraph start = case guard start (start+3) (start+1) of
  [taken,skipped] -> IR.Choice taken (IR.Leaf (step (start+3) (start+4)))
    (sequenceGraph (map IR.Leaf
      [skipped,step (start+1) (start+2),jump (start+2) (start+4)]))
  _ -> error "diamond fixture requires two guard alternatives"

expectPrefix :: String -> Integer -> IR.CFG (St ()) -> [Trace] -> IO ()
expectPrefix name boundary graph expected = case IR.prefixBefore (node boundary) graph of
  Nothing -> fail (name ++ ": mandatory continuation was not factored")
  Just prefix -> check (name ++ ": prefix lost or retained an instruction occurrence")
    (Set.fromList (structuredTraces prefix) == Set.fromList expected)

testPrefixBoundaries :: IO ()
testPrefixBoundaries = do
  let before = jump 50 20
      between = jump 24 30
      graph = sequenceGraph
        [IR.Leaf before, diamondGraph 20, IR.Leaf between, diamondGraph 30,
         IR.Leaf (step 34 35)]
  -- A cut at a Choice entry must remove that guard and every later guard,
  -- preserving exactly the already traversed instruction prefix.
  expectPrefix "cut before later choices" 20 graph [events before]
  expectPrefix "cut after whole choice" 30 graph
    [events before ++ path ++ events between | path <- structuredTraces (diamondGraph 20)]

  -- The prefix operator is a graph operation, independent of numeric label
  -- order. This fixture is only passed to that helper: MOP separately assigns
  -- backward edges their loop interpretation.
  let unordered = sequenceGraph (map IR.Leaf [jump 10 2, jump 2 7, step 7 8])
  expectPrefix "nonmonotonic label numbering" 7 unordered
    [events (jump 10 2) ++ events (jump 2 7)]

  let [taken,skipped] = guard 0 3 1
      partial = IR.Choice taken
        (sequenceGraph (map IR.Leaf [step 3 4,step 4 5]))
        (sequenceGraph (map IR.Leaf [skipped,jump 1 6]))
      mandatory = IR.Choice taken
        (sequenceGraph (map IR.Leaf [step 3 4,step 4 5]))
        (sequenceGraph (map IR.Leaf [skipped,jump 1 4,step 4 5]))
  expectPrefix "boundary inside every choice arm" 4 mandatory
    [events taken ++ events (step 3 4), events skipped ++ events (jump 1 4)]
  check "boundary in just one arm was treated as a common continuation"
    (IR.prefixBefore (node 4) partial == Nothing)
  check "missing boundary was treated as a completed prefix"
    (IR.prefixBefore (node 99) mandatory == Nothing)
  result <- try (IR.cut False (node 4) partial) :: IO (Either SomeException (IR.CFG (St ())))
  check "cut did not report an unavailable common continuation explicitly"
    (case result of
      Left exception -> "CONTROL FLOW UNKNOWN" `isInfixOf` displayException exception
      Right _ -> False)

-- A bounded language observation protects the recursive constructor during
-- prefix extraction. It checks zero, one and two iterations; it is a witness
-- for preserving the whole Rec node, not a claim of unbounded loop soundness.
boundedTraces :: Int -> IR.CFG (St ()) -> [Trace]
boundedTraces _ IR.EmptyGraph = [[]]
boundedTraces _ (IR.Leaf edge) = [events edge]
boundedTraces limit (IR.Seq first second) =
  [prefix ++ suffix | prefix <- boundedTraces limit first, suffix <- boundedTraces limit second]
boundedTraces limit (IR.Choice edge taken skipped) =
  map (events edge ++) (boundedTraces limit taken) ++ boundedTraces limit skipped
boundedTraces limit (IR.Rec (IR.Leaf edge) body) =
  concat [iterations count | count <- [0..limit]]
  where
    iterations 0 = [[]]
    iterations count = [events edge ++ bodyTrace ++ rest |
      bodyTrace <- boundedTraces limit body, rest <- iterations (count-1)]
boundedTraces _ unexpected = error
  ("unsupported bounded prefix fixture: " ++ show unexpected)

testLoopPrefixBoundaries :: IO ()
testLoopPrefixBoundaries = do
  let [taken,skipped] = guard 5 2 6
      prefix = jump 9 5
      body = sequenceGraph (map IR.Leaf [step 2 3,jump 3 5])
      loop = IR.Rec (IR.Leaf taken) body
      graph = sequenceGraph [IR.Leaf prefix,loop,IR.Leaf skipped,IR.Leaf (step 6 7)]
      iteration = events taken ++ events (step 2 3) ++ events (jump 3 5)
      expected = [events prefix ++ concat (replicate count iteration) ++ events skipped |
        count <- [0..2]]
  expectPrefix "cut at loop entry" 5 graph [events prefix]
  check "cut inside loop discarded its head or excluded the zero-iteration alternative"
    (IR.prefixBefore (node 2) graph == Nothing)
  case IR.prefixBefore (node 6) graph of
    Nothing -> fail "continuation after whole loop was not factored"
    Just kept -> check "cut after loop changed its bounded instruction language"
      (Set.fromList (boundedTraces 2 kept) == Set.fromList expected)

runCFGCompositionTests :: IO ()
runCFGCompositionTests = do
  testGraphTraces
  testPrefixBoundaries
  testLoopPrefixBoundaries
