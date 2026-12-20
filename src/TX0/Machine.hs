{-# LANGUAGE DerivingStrategies #-}

-- | The TX-0 with the 1956 4-instruction order code: four orders, an
-- accumulator, a memory buffer, a live register and 65536 words of
-- memory. A plain function from a machine to the next one, and the
-- accumulator across each time pulse (8 pulses per 6 us cycle) on the way.
--
-- There are no in-out devices here. An in-out order takes its two cycles
-- and changes nothing, and the toggle switches (TAC, TBR) are all zero.
-- The real machine waited for its device, which a listener heard as a
-- gap; this one does not.
--
-- The order code, timing and operate sequence follow Lincoln Laboratory
-- Memo 6M-4789-1, MIT Memo M-5001-1, RLE Technical Report 627 and the
-- simh TX-0 simulator (tx0_cpu.c, 1956 mode).
module TX0.Machine
  ( Machine (..)
  , Program (..)
  , Order (..)
  , MbrSource (..)
  , ShiftOp (..)
  , OprFlags (..)
  , Instr (..)
  , Status (..)
  , StepResult (..)
  , pulsesPerCycle
  , orderOf
  , decode
  , boot
  , readMem
  , step
  , run
  ) where

import Data.Bits (shiftR, (.&.))
import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IntMap
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NonEmpty
import Data.Word (Word32)
import TX0.Word

-- | A memory image and the address of its first instruction. A register
-- the image does not name holds zero.
data Program = Program
  { programStart :: !Addr
  , programImage :: !(IntMap W18)
  }
  deriving stock (Eq, Show)

data Machine = Machine
  { ac :: !W18
  , mbr :: !W18
  , lr :: !W18
  , pc :: !Addr
  , memory :: !(IntMap W18)
  }
  deriving stock (Eq, Show)

-- | Eight time pulses per 6-microsecond memory cycle (0.1 to 0.8 in
-- Cycle 0, 1.1 to 1.8 in Cycle 1), per memo 6M-4789-1.
pulsesPerCycle :: Int
pulsesPerCycle = 8

boot :: Program -> Machine
boot p = Machine {ac = zero, mbr = zero, lr = zero, pc = programStart p, memory = programImage p}

-- | Read one word from core memory, returning zero for unwritten addresses.
readMem :: Addr -> Machine -> W18
readMem a m = IntMap.findWithDefault zero (addrToInt a) (memory m)

data Order = Sto | Add | Trn | Opr
  deriving stock (Eq, Show, Enum, Bounded)

data MbrSource = KeepMbr | FromAc | FromLr | FromTbr
  deriving stock (Eq, Show, Enum, Bounded)

data ShiftOp = NoShift | MoveToLr | ShiftRight | CycleRight
  deriving stock (Eq, Show, Enum, Bounded)

data OprFlags = OprFlags
  { oprClearLeft :: !Bool
  , oprClearRight :: !Bool
  , oprClearPen :: !Bool
  , oprMbrSource :: !MbrSource
  , oprComplement :: !Bool
  , oprShift :: !ShiftOp
  , oprPad :: !Bool
  , oprCry :: !Bool
  , oprHalt :: !Bool
  }
  deriving stock (Eq, Show)

data Instr
  = ISto !Addr
  | IAdd !Addr
  | ITrn !Addr
  | IOpr !OprFlags
  deriving stock (Eq, Show)

data Status = Running | Halted
  deriving stock (Eq, Show, Enum, Bounded)

data StepResult = StepResult
  { stepPulses :: !(NonEmpty (Int, W18))
  , stepStatus :: !Status
  , stepNext :: !Machine
  }
  deriving stock (Eq, Show)

-- | The order is the left two bits of the word.
orderOf :: W18 -> Order
orderOf w = case toBits w `shiftR` 16 of
  0 -> Sto
  1 -> Add
  2 -> Trn
  _ -> Opr

-- | Decode an 18-bit word according to the 1956 4-instruction order code.
decode :: W18 -> Instr
decode word = case orderOf word of
  Sto -> ISto (addressOf word)
  Add -> IAdd (addressOf word)
  Trn -> ITrn (addressOf word)
  Opr ->
    IOpr
      OprFlags
        { oprClearLeft = has 0o100000
        , oprClearRight = has 0o040000
        , oprClearPen = field 0o104 == 0o100
        , oprMbrSource = case field 0o3 of
            1 -> FromAc
            2 -> FromLr
            3 -> FromTbr
            _ -> KeepMbr
        , oprComplement = has 0o000040
        , oprShift = case field 0o600 of
            0o200 -> MoveToLr
            0o400 -> ShiftRight
            0o600 -> CycleRight
            _ -> NoShift
        , oprPad = has 0o000020
        , oprCry = has 0o000010
        , oprHalt = field 0o030000 == 0o030000
        }
  where
    field :: Word32 -> Word32
    field mask = toBits word .&. mask
    has mask = field mask == mask

-- | One instruction. Each run gives a count of time pulses and the
-- accumulator held through them, summing to two cycles (16 pulses) for
-- all four orders. On halt, the next machine preserves post-operate
-- registers and is marked 'Halted'.
step :: Machine -> StepResult
step m = case decode word of
  ISto y ->
    StepResult
      ((2 * pulsesPerCycle, old) :| [])
      Running
      fetched {memory = IntMap.insert (addrToInt y) old (memory m), mbr = old}
  IAdd y ->
    let operand = readMem y m
        partial = pad old operand
        summed = cry partial operand
     in StepResult
          ((12, old) :| [(2, partial), (2, summed)])
          Running
          fetched {ac = summed, mbr = operand}
  ITrn y ->
    StepResult
      ((2 * pulsesPerCycle, old) :| [])
      Running
      (if isNegative old then fetched {pc = y} else fetched)
  IOpr flags -> operate flags fetched
  where
    word = readMem (pc m) m
    fetched = m {pc = nextAddr (pc m), mbr = word}
    old = ac m

-- | The operate orders, each a bit or a small field of the address part,
-- done in the sequence of their time pulses. The comment on each line is
-- the cycle and pulse.
operate :: OprFlags -> Machine -> StepResult
operate flags m =
  StepResult
    ((7, old) :| [(1, cleared), (1, penned), (1, complemented), (2, shifted), (2, padded), (2, carried)])
    (if oprHalt flags then Halted else Running)
    done
  where
    old = ac m
    applyIf cond f = if cond then f else id

    -- 0.8: cll and clr. They act near the end of Cycle 0.
    cleared = applyIf (oprClearLeft flags) clearLeft (applyIf (oprClearRight flags) clearRight old)
    -- 1.1: pen (MAR11=1, MAR15=0). tac (MAR11=0, MAR15=1) would or the
    -- TAC switches into AC, which are zero.
    penned = applyIf (oprClearPen flags) clearPen cleared
    -- 1.2: amb, lmb, tbr on bits 16-17 (mask 0o3). Both amb and com act at
    -- 1.2, so amb reads AC before com flips it. tbr loads the TBR switches
    -- (zero) into MBR, overwriting the fetched instruction word.
    buffer = case oprMbrSource flags of
      FromAc -> penned
      FromLr -> lr m
      FromTbr -> zero
      KeepMbr -> mbr m
    -- 1.2: com.
    complemented = applyIf (oprComplement flags) complementW penned
    -- 1.3, 1.4: mlr, shr, cyr share bits 9-10 (mask 0o600).
    (shifted, live) = case oprShift flags of
      MoveToLr -> (complemented, buffer)
      ShiftRight -> (shiftRight complemented, lr m)
      CycleRight -> (cycleRight complemented, lr m)
      NoShift -> (complemented, lr m)
    -- 1.5: pad.
    padded = applyIf (oprPad flags) (`pad` buffer) shifted
    -- 1.7: cry.
    carried = applyIf (oprCry flags) (`cry` buffer) padded
    -- 1.8: hlt (bits 4-5 = 11) sets stepStatus = Halted while keeping registers.
    done = m {ac = carried, mbr = buffer, lr = live}

-- | Runs of time pulses and the accumulator word held through them. A
-- halted machine holds its accumulator, so the list has no end.
run :: Machine -> [(Int, W18)]
run m = case step m of
  StepResult pulses Running next -> NonEmpty.toList pulses ++ run next
  StepResult pulses Halted next -> NonEmpty.toList pulses ++ repeat (pulsesPerCycle, ac next)
