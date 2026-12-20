{-# LANGUAGE DerivingStrategies #-}

-- | The TX-0 word (18 bits, ones' complement), its address (16 bits) and
-- the arithmetic the machine does on them. Plain functions of values: this
-- module knows nothing of time, of memory or of sound.
--
-- Bits are numbered as the machine's papers number them: bit 0 is the
-- sign, at the left, and bit 17 is the least significant.
module TX0.Word
  ( W18
  , fromBits
  , toBits
  , zero
  , Addr
  , addrFromInt
  , addrToInt
  , origin
  , addressOf
  , nextAddr
  , BitIx
  , bitIx
  , bitIxToInt
  , speakerBit
  , bitAt
  , isNegative
  , complementW
  , clearLeft
  , clearRight
  , clearPen
  , shiftRight
  , cycleRight
  , pad
  , cry
  , add
  ) where

import Data.Bits (complement, setBit, shiftL, shiftR, testBit, xor, (.&.), (.|.))
import Data.Word (Word32)

-- | Number of bits in a word.
wordBits :: Int
wordBits = 18

-- | Number of bits in an address: the 1956 machine had a 16-bit address.
addrBits :: Int
addrBits = 16

addrSpace :: Int
addrSpace = 1 `shiftL` addrBits

addrMask :: Int
addrMask = addrSpace - 1

mask18 :: Word32
mask18 = (1 `shiftL` wordBits) - 1

-- | An 18-bit word. The constructor is not exported, so a value in hand
-- has no bit above the eighteenth.
newtype W18 = W18 Word32
  deriving stock (Eq, Ord, Show)

-- | The low 18 bits of a number.
fromBits :: Word32 -> W18
fromBits = W18 . (.&. mask18)

toBits :: W18 -> Word32
toBits (W18 w) = w

zero :: W18
zero = W18 0

-- | A memory address, 0 to 177777 octal.
newtype Addr = Addr Int
  deriving stock (Eq, Ord, Show)

-- | Address 0.
origin :: Addr
origin = Addr 0

addrFromInt :: Int -> Maybe Addr
addrFromInt n
  | n >= 0 && n < addrSpace = Just (Addr n)
  | otherwise = Nothing

addrToInt :: Addr -> Int
addrToInt (Addr n) = n

-- | The address part of an instruction word: its right 16 bits.
addressOf :: W18 -> Addr
addressOf (W18 w) = Addr (fromIntegral w .&. addrMask)

-- | The address after this one. The program counter wraps at the top.
nextAddr :: Addr -> Addr
nextAddr (Addr n) = Addr ((n + 1) .&. addrMask)

-- | The number of a bit in a word, 0 (the sign) to 17.
newtype BitIx = BitIx Int
  deriving stock (Eq, Ord, Show)

bitIx :: Int -> Maybe BitIx
bitIx n
  | n >= 0 && n < wordBits = Just (BitIx n)
  | otherwise = Nothing

bitIxToInt :: BitIx -> Int
bitIxToInt (BitIx n) = n

-- | The accumulator bit that drove the loudspeaker. Levy, /Hackers/,
-- chapter 1, names bit 14 (from the MIT Building 26 period, 1958 onward).
speakerBit :: BitIx
speakerBit = BitIx 14

bitAt :: BitIx -> W18 -> Bool
bitAt (BitIx n) (W18 w) = testBit w (wordBits - 1 - n)

-- | A word is negative when its sign, bit 0, is a one. Minus zero is
-- negative.
isNegative :: W18 -> Bool
isNegative = bitAt (BitIx 0)

complementW :: W18 -> W18
complementW (W18 w) = fromBits (complement w)

-- | @cll@: clear the left nine bits.
clearLeft :: W18 -> W18
clearLeft (W18 w) = W18 (w .&. 0o000777)

-- | @clr@: clear the right nine bits.
clearRight :: W18 -> W18
clearRight (W18 w) = W18 (w .&. 0o777000)

-- | @pen@ with no light pen hit: bits 0 and 1 take light pen flip-flops
-- 1 and 2 per 6M-4789-1 (bit 1 became the light gun flip-flop in 1960),
-- both zero.
clearPen :: W18 -> W18
clearPen (W18 w) = W18 (w .&. 0o177777)

-- | @shr@: one place right, the sign kept.
shiftRight :: W18 -> W18
shiftRight (W18 w) = W18 ((w `shiftR` 1) .|. (w .&. 0o400000))

-- | @cyr@: one place right, bit 17 to bit 0.
cycleRight :: W18 -> W18
cycleRight (W18 w) = W18 ((w `shiftR` 1) .|. ((w .&. 1) `shiftL` (wordBits - 1)))

-- | @pad@, partial add: complement each accumulator bit where the buffer
-- has a one.
pad :: W18 -> W18 -> W18
pad (W18 ac) (W18 mbr) = W18 (ac `xor` mbr)

-- | @cry@, the carry half of an addition, as memo 6M-4789-1 states it: a
-- carry goes into a place when, in the place to its right, either the
-- accumulator is 0 and the buffer is 1, or the accumulator is 1 and a
-- carry came in. The carry out of bit 0 goes round to bit 17. The carries
-- are then partial-added to the accumulator.
--
-- The chain is a ring, so it is walked twice from a carry of zero. One
-- walk settles every place that has a zero somewhere to its right in the
-- accumulator; when the accumulator is all ones nothing makes a carry and
-- zero is the answer.
cry :: W18 -> W18 -> W18
cry (W18 ac) (W18 mbr) = W18 (ac `xor` carries)
  where
    places = [0 .. wordBits - 1]
    walk (carryIn, acc) place =
      ( (not (testBit ac place) && testBit mbr place) || (testBit ac place && carryIn)
      , if carryIn then setBit acc place else acc
      )
    (endAround, _) = foldl' walk (False, 0 :: Word32) places
    (_, carries) = foldl' walk (endAround, 0) places

-- | Ones' complement addition, built as the machine built it.
add :: W18 -> W18 -> W18
add ac mbr = cry (pad ac mbr) mbr
