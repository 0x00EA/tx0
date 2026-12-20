{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DerivingStrategies #-}

-- | From one bit of the accumulator, pulse by pulse, to sound samples.
-- Plain functions over lists; nothing here reads or writes.
--
-- Two steps. 'density' is exact: it says what part of each sample's time
-- the bit was a one, in whole ticks, with no floating time to drift.
-- 'speaker' is a guess at the amplifier and loudspeaker: nobody measured
-- them, so its three constants are assumptions and are named as such.
module TX0.Audio
  ( SampleRate
  , sampleRate
  , defaultRate
  , sampleRateHz
  , minRateHz
  , maxRateHz
  , Timing (..)
  , timing
  , cycleMicros
  , density
  , effectiveLowPassHz
  , speaker
  , quantise
  , render
  ) where

import Data.Bifunctor (second)
import Data.Int (Int16)
import TX0.Machine (pulsesPerCycle)
import TX0.Word (BitIx, W18, bitAt)

-- | One memory cycle of the TX-0, in microseconds (Lincoln Laboratory
-- Memo 6M-4789-1, Memo M-5001-1 and RLE Technical Report 627).
cycleMicros :: Int
cycleMicros = 6

-- | The rates a sound file may have. The bounds are those of common
-- players, and the upper one also bounds the ticks in a cycle.
minRateHz, maxRateHz :: Int
minRateHz = 8000
maxRateHz = 192000

newtype SampleRate = SampleRate Int
  deriving stock (Eq, Ord, Show)

sampleRate :: Int -> Maybe SampleRate
sampleRate hz
  | hz >= minRateHz && hz <= maxRateHz = Just (SampleRate hz)
  | otherwise = Nothing

defaultRate :: SampleRate
defaultRate = SampleRate 48000

sampleRateHz :: SampleRate -> Int
sampleRateHz (SampleRate hz) = hz

-- | A tick is the longest time that divides both one time pulse and one
-- sample period.
data Timing = Timing
  { ticksPerPulse :: !Int
  , ticksPerSample :: !Int
  }
  deriving stock (Eq, Show)

-- | A cycle is @cycleMicros@ millionths of a second and holds
-- @pulsesPerCycle@ equal pulses. A sample is @1 / rate@ of a second, so
-- pulse and sample stand as @cycleMicros * rate@ to @pulsesPerCycle * 1000000@.
timing :: SampleRate -> Timing
timing (SampleRate hz) = Timing (pulsesSide `div` common) (sampleSide `div` common)
  where
    pulsesSide = cycleMicros * hz
    sampleSide = pulsesPerCycle * 1000000
    common = gcd pulsesSide sampleSide

-- | For each whole sample period, the part of it (0 to 1) for which the
-- bit was a one. Input is runs: a count of time pulses and the bit
-- through them. A last period that the input does not fill is dropped.
density :: Timing -> [(Int, Bool)] -> [Double]
density (Timing perPulse perSample) = go 0 perSample . map (\(pulses, b) -> (pulses * perPulse, b))
  where
    -- ones: ticks at one so far in this sample. room: ticks it still lacks.
    go :: Int -> Int -> [(Int, Bool)] -> [Double]
    go !_ !_ [] = []
    go !ones !room ((ticks, b) : rest) = case compare ticks room of
      LT -> go (ones + weigh ticks) (room - ticks) rest
      EQ -> emit : go 0 perSample rest
      GT -> emit : go 0 perSample ((ticks - room, b) : rest)
      where
        weigh n = if b then n else 0
        emit = fromIntegral (ones + weigh room) / fromIntegral perSample

-- | Assumed: the amplifier passes no direct current, and is 3 dB down at
-- this frequency.
highPassHz :: Double
highPassHz = 120

-- | Assumed: the amplifier and the small 1950s console monitor
-- loudspeaker are 3 dB down at this frequency. Clamped below Nyquist
-- inside 'effectiveLowPassHz'.
lowPassHz :: Double
lowPassHz = 5000

-- | Keep the one-pole low-pass cutoff strictly below Nyquist at every
-- allowed sample rate.
nyquistHeadroom :: Double
nyquistHeadroom = 0.45

-- | Low-pass cutoff applied at a given sample rate, in Hz.
effectiveLowPassHz :: SampleRate -> Double
effectiveLowPassHz (SampleRate hz) = min lowPassHz (nyquistHeadroom * fromIntegral hz)

-- | Assumed: how hard the signal drives the soft limit. At 1.5 a slow
-- square wave comes near full scale and does not clip hard.
drive :: Double
drive = 1.5

-- | The bit's density through a one-pole low pass, a one-pole high pass
-- and a soft limit. Output is inside -1 to 1.
--
-- The filters start settled on the first input, as if the machine had
-- stood in that state for a long time. An accumulator that never changes
-- is therefore silence, with no click at the start.
speaker :: SampleRate -> [Double] -> [Double]
speaker _ [] = []
speaker rate@(SampleRate hz) ds@(d0 : _) = go (level d0) 0 ds
  where
    dt = 1 / fromIntegral hz
    smooth = 1 - exp (negate (2 * pi * effectiveLowPassHz rate * dt))
    rc = 1 / (2 * pi * highPassHz)
    keep = rc / (rc + dt)
    level d = 2 * d - 1
    -- low: the low pass's output, which is also the high pass's last input.
    go :: Double -> Double -> [Double] -> [Double]
    go !_ !_ [] = []
    go !low !high (d : rest) = tanh (drive * high') : go low' high' rest
      where
        low' = low + smooth * (level d - low)
        high' = keep * (high + low' - low)

-- | A sample as 16 bits. Written as "accept if inside" so that a number
-- that is no number becomes silence and not a wrapped value.
quantise :: Double -> Int16
quantise x
  | x >= -1 && x <= 1 = round (x * fullScale)
  | x > 1 = round fullScale
  | x < -1 = round (negate fullScale)
  | otherwise = 0
  where
    fullScale = 32767 :: Double

-- | The sound of one accumulator bit. Input is runs of words: a count of
-- time pulses and the accumulator through them.
render :: SampleRate -> BitIx -> [(Int, W18)] -> [Int16]
render rate bit = map quantise . speaker rate . density (timing rate) . map (second (bitAt bit))
