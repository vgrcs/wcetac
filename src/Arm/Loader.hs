----------------------------------------------------------------------
-- FILE:              Loader.hs
-- DATE:              03/07/2001
-- PROJECT:           HARM (was VARM (Virtual ARM)), for CSE240 Spring 2001
-- LANGUAGE PLATFORM: HUGS
-- OS PLATFORM:       RedHat Linux 6.2
-- AUTHOR:            Jeffrey A. Meunier
-- EMAIL:             jeffm@cse.uconn.edu
-- MAINTAINER:        Alex Mason
-- EMAIL:             axman6@gmail.com
----------------------------------------------------------------------



module Arm.Loader
where



----------------------------------------------------------------------
-- Standard libraries.
----------------------------------------------------------------------
import Data.Bits
import Data.Word
import Data.Char
import Data.List
import qualified Data.Vec as Vec
import Data.Array
import Control.Monad (unless, when)
import qualified Data.Map as Map
import System.IO.Unsafe

----------------------------------------------------------------------
-- Local libraries.
----------------------------------------------------------------------
import Analyzer.LRU
import Arm.Encoder
import Arm.Format
import Arm.Instruction
import Arm.Memory
import Arm.Program
import Arm.Register
import Arm.RegisterName
import Arm.Pipeline
import Analyzer.Lattice
import Analyzer.PipelineModel
import Analyzer.ValueAbstraction
import Arm.CPU

----------------------------------------------------------------------
-- Load a program into a CPU.
----------------------------------------------------------------------
loadProgram
  :: (Cost a) => Program
  -> (CPU a)
  -> IO (CPU a)

loadProgram _ BottomCPU = initializationUnknown "cannot load an unreachable CPU"
loadProgram program cpu
  = let mem    = memory cpu
        main   = multi cpu Map.! 0
        regs   = registers main
        org    = origin program
        instrs = instructions program
        consts = constants program
    in do unless (Map.member 0 (multi cpu)) $
            initializationUnknown "missing entry core"
          unless (org `mod` 4 == 0 &&
                  (if null instrs then org == 0 else toInteger org < 4 * toInteger (length instrs))) $
            initializationUnknown "entry address is not in the instruction image"
          regs''' <- either initializationUnknown return (entryRegisters program regs)
          -- | load the instruction in the local instruction memory
          image <- loadInstructions (instrMem main) 0 instrs
          -- Loading establishes a new cold instruction image. Cached words
          -- from a previous program cannot supply the new program's fetches.
          let mem' = image {mustL1 = bottomLRU, mustL2 = bottomLRU}
          -- | load the constants in the shared memory
          loadedMemory <- loadConstants mem consts
          mem'' <- either initializationUnknown return (canonicalSharedMemory loadedMemory)

          let defTask = initial { taskRegisters = regs''', taskMemory = mem', taskShared = mem'' }
              defAbsTask = initial { task = Ready defTask }

              defaultState = PState { simtime = 0, busytime = 0, nextpc = org, cpsr = 0,
                                      regfile = regs''', mem = mem', shared = mem'',
                                      coords = Coord (defAbsTask Vec.:. defAbsTask Vec.:. defAbsTask Vec.:.()),
                                      targets = [], final = True, stableP = False, parallelP = False,
                                      busyPeriods = (0,0), nextIssue = 0 }

              pipe'  =  [defaultState]
              main' = main { registers = regs''', pipeline = pipe', instrMem = mem' }
              cores = Map.insert 0 main' (multi cpu) -- the initial state one core

          return (cpu { multi = cores, memory = mem''})

initializationUnknown :: String -> IO a
initializationUnknown message = ioError (userError ("INITIALIZATION UNKNOWN: " ++ message))

-- The entry convention is separate from the abstract-domain bottom. Explicit
-- bindings must agree with fixed PC/SP roles, and a numeric binding cannot
-- fabricate the calculated comparison environments stored at CPSR.
entryRegisters :: Program -> Registers -> Either String Registers
entryRegisters program prior = do
  initial <- canonicalRegisters prior
  mapM_ checkBinding (regInit program)
  let loaded = loadRegisters initial (regInit program)
      withReturn = case getReg loaded R14 of
        Bottom -> setReg loaded R14 (StdVal 0)
        _ -> loaded
  canonicalRegisters (setReg (setReg withReturn R15 (StdVal (origin program)))
                            R13 (StdVal stackSize))
  where
    checkBinding (name,word)
      | canonicalRegister name == CPSR = Left "numeric CPSR initialization has no comparison abstraction"
      | canonicalRegister name == R15 && word /= origin program = Left "PC initializer conflicts with the entry address"
      | canonicalRegister name == R13 && word /= stackSize = Left "SP initializer conflicts with the entry stack convention"
      | otherwise = Right ()

-- |
instance Initialize Task where
  initial = Task { taskInstr = Nop, taskCpsr = 0, taskNextPc = 0,
                   taskRegisters = bottom, taskMemory = bottom, taskShared = bottom,
                   taskOccurrence = Nothing }

-- |
instance (Cost a) => Initialize (AbsTaskState a) where
  initial = AbsTaskState { property = start 1 1, stage = FI, task = Ready initial }


-- | Reset the pipeline upon a change in the assigned CPU
resetPipeline
  :: (Cost a) => Word32
  -> (Int, Int)
  -> Memory
  -> SharedMemory
  -> Registers
  -> (Pipeline a)

resetPipeline nextpc (c,t) mem sm regs
  = let regs' = setReg regs R15 (StdVal nextpc)
        defTask = Task { taskInstr = Nop, taskCpsr = 0, taskNextPc = 0,
                         taskRegisters = regs', taskMemory = mem, taskShared = sm,
                         taskOccurrence = Nothing }
        defAbsTask = AbsTaskState { property = start c t, stage = FI,task = Ready defTask }
        initialState = PState { simtime = t, busytime = 0,
                                nextpc = nextpc, cpsr = 0, regfile = regs',
                                mem = mem, shared = sm,
                                coords = Coord (defAbsTask Vec.:. defAbsTask Vec.:. defAbsTask Vec.:.()),
                                targets = [], final = True, stableP = False, parallelP = False,
                                busyPeriods = (0,0), nextIssue = 0 }
    in [initialState]


----------------------------------------------------------------------
-- Load register pre-load values.
----------------------------------------------------------------------
loadRegisters
  :: Registers
  -> [(RegisterName, Word32)]
  -> Registers

loadRegisters regs []
  = regs

loadRegisters regs ((regName, val) : rest)
  = do let regs' = setReg regs regName (RegVal (val, val))
       loadRegisters regs' rest



----------------------------------------------------------------------
-- Load a list of instructions into memory.
----------------------------------------------------------------------
loadInstructions
  :: Memory
  -> Address
  -> [Instruction]
  -- -> [TypedInstruction]
  -> IO Memory

loadInstructions mem _ []
  = return mem

loadInstructions mem addr (ins: inss)
  = do unless (inRange (bounds (must mem)) addr) $
         initializationUnknown "instruction image exceeds modeled memory"
       let opcode = encode ins
       let load m a op
             =  let must' = (must m) // [(addr, (OpCode opcode))]
                in m { must  = must'}

       let mem' = load mem addr opcode

       when (addr == maxBound && not (null inss)) $
         initializationUnknown "instruction address would wrap"
       loadInstructions mem' (addr + 1) inss



----------------------------------------------------------------------
-- Load a list of constant tuples into memory.
----------------------------------------------------------------------
loadConstants
  :: SharedMemory
  -> [ (Address, Constant) ]
  -> IO SharedMemory

loadConstants mem []
  =  return mem

loadConstants mem ((addr, const) : consts)
  = do mem' <- loadConstant mem addr const
       loadConstants mem' consts



----------------------------------------------------------------------
-- Load an arbitrary constant into memory.
----------------------------------------------------------------------
loadConstant
  :: SharedMemory
  -> Address
  -> Constant
  -> IO SharedMemory

loadConstant mem addr constant = do
  bytes <- either initializationUnknown return (constantBytes constant)
  let DataMem cells = datam mem
      (lo,hi) = bounds cells
      start = toInteger addr
  unless (bytes == 0 || (addr `mod` 4 == 0 && start >= 4 * toInteger lo &&
                         start + bytes <= 4 * (toInteger hi + 1))) $
    initializationUnknown "constant image exceeds modeled word memory"
  loadConstantRaw mem addr constant

-- Compute image footprints over mathematical integers before any Word32
-- address arithmetic. Even an oversized nested array must not wrap to fit.
constantBytes :: Constant -> Either String Integer
constantBytes constant = case constant of
  Array count value -> (toInteger count *) <$> constantBytes value
  Int _ -> Right 4
  Word _ -> Right 4
  WordInterval lo hi -> if toInt32 lo <= toInt32 hi then Right 4 else Left "reversed initializer interval"
  List values -> sum <$> mapM constantBytes values
  String bytes -> do
    unless (all ((<= 255) . ord) bytes) $
      Left "string initializer contains a non-byte character"
    Right (4 * (toInteger (length bytes) `div` 4 + 1))
  Pair _ (Word _) -> Right 4
  Pair _ _ -> Left "unresolved constant pair"

loadConstantRaw mem addr (Array count value)
  = loadArray mem addr count value

loadConstantRaw mem addr (Int i)
  = do writeMemWord mem addr (ConVal (fromInteger i))

loadConstantRaw mem addr (List l)
  = loadList mem addr l

loadConstantRaw mem addr (String s)
  = loadString mem addr (s ++ [chr 0])

loadConstantRaw mem addr (Word w)
  = writeMemWord mem addr (ConVal (w,w))

loadConstantRaw mem addr (WordInterval lo hi)
  = writeMemWord mem addr (ConVal (lo,hi))

loadConstantRaw mem addr (Pair pointer (Word w))
  = writeMemWord mem addr (RegVal (fromIntegral w, fromIntegral w))

loadConstantRaw _ _ (Pair _ _)
  = initializationUnknown "unresolved constant pair"

----------------------------------------------------------------------
-- Load an array of constants into memory.
----------------------------------------------------------------------
loadArray
  :: SharedMemory
  -> Address
  -> Word32
  -> Constant
  -> IO SharedMemory

loadArray mem addr count const
  = do bytes <- either initializationUnknown return (constantBytes const)
       -- Empty nested initializers perform no writes, however large count is.
       let store memory _ 0 = return memory
           store memory at remaining = do
             written <- loadConstant memory at const
             store written (at + fromInteger bytes) (remaining - 1)
       if bytes == 0 then return mem else store mem addr count



----------------------------------------------------------------------
-- Load a list of constants into memory.
----------------------------------------------------------------------
loadList
  :: SharedMemory
  -> Address
  -> [Constant]
  -> IO SharedMemory

loadList mem addr []
  = return mem

loadList mem addr (const : consts)
  = do mem' <- loadConstant mem addr const
       bytes <- either initializationUnknown return (constantBytes const)
       let addr' = fromInteger bytes + addr
       loadList mem' addr' consts



----------------------------------------------------------------------
-- Load a string into memory; null terminate the string.
----------------------------------------------------------------------
loadString
  :: SharedMemory
  -> Address
  -> String
  -> IO SharedMemory

loadString mem addr bytes = do
  unless (all ((<= 255) . ord) bytes) $
    initializationUnknown "string initializer contains a non-byte character"
  store mem addr bytes
  where
    store memory _ [] = return memory
    store memory address remaining = do
      let (chunk,rest) = splitAt 4 remaining
          word = sum [fromIntegral (ord byte) `shiftL` (8 * index) |
                      (index,byte) <- zip [0..] chunk] :: Word32
      written <- writeMemWord memory address (CharVal word)
      when (not (null rest) && address > maxBound - 4) $
        initializationUnknown "string address would wrap"
      store written (address + 4) rest



----------------------------------------------------------------------
-- Fetch a string from memory.
----------------------------------------------------------------------
fetchString
  :: SharedMemory
  -> Address
  -> IO String

fetchString mem addr
  = do (val, mem') <- readMemWord mem addr
       let word = case val of
                       --RegVal (w1,w2) -> w1
                       CharVal w -> w
                       other -> error ("fetch string " ++ show other)
       let c4 = fromIntegral ((word .&. 0xFF000000) `shift` (-24))
       let c3 = fromIntegral ((word .&. 0xFF0000) `shift` (-16))
       let c2 = fromIntegral ((word .&. 0xFF00) `shift` (-8))
       let c1 = fromIntegral (word .&. 0xFF)
       if c1 == 0
         then return ""
         else if c2 == 0
                then return [chr c1]
                else if c3 == 0
                       then return [chr c1, chr c2]
                       else if c4 == 0
                              then return [chr c1, chr c2, chr c3]
                              else do s <- fetchString mem (addr + 4)
                                      return ([chr c1, chr c2, chr c3, chr c4] ++ s)

wordToString
  :: Word32
  ->  String

wordToString word
  = do
    let c4 = fromIntegral ((word .&. 0xFF000000) `shift` (-24))
    let c3 = fromIntegral ((word .&. 0xFF0000) `shift` (-16))
    let c2 = fromIntegral ((word .&. 0xFF00) `shift` (-8))
    let c1 = fromIntegral (word .&. 0xFF)
    if c1 == 0
         then ""
         else if c2 == 0
                then [chr c1]
                else if c3 == 0
                       then [chr c1, chr c2]
                       else if c4 == 0
                              then [chr c1, chr c2, chr c3]
                              else [chr c1, chr c2, chr c3, chr c4]

----------------------------------------------------------------------
-- eof
----------------------------------------------------------------------
