-- | A mono, 16-bit RIFF/WAVE file as bytes. It writes no file.
module TX0.Wav
  ( wav
  , headerBytes
  ) where

import qualified Data.ByteString.Builder as B
import Data.Int (Int16)
import TX0.Audio (SampleRate, sampleRateHz)

-- | Bytes before the first sample.
headerBytes :: Int
headerBytes = 44

bytesPerSample :: Int
bytesPerSample = 2

-- | A file of exactly @count@ samples. The header states the count
-- before the samples are known, so the samples are made to fit it: more
-- are dropped, and fewer are filled with silence. The header is thus
-- true for any input, and the samples stream in constant memory.
--
-- The caller keeps @count * 2@ under 2^32, the most the format can say.
wav :: SampleRate -> Int -> [Int16] -> B.Builder
wav rate count samples =
  B.string7 "RIFF"
    <> B.word32LE (fromIntegral (headerBytes - 8 + dataBytes))
    <> B.string7 "WAVE"
    <> B.string7 "fmt "
    <> B.word32LE 16 -- bytes in this chunk
    <> B.word16LE 1 -- linear PCM
    <> B.word16LE 1 -- channels
    <> B.word32LE (fromIntegral hz)
    <> B.word32LE (fromIntegral (hz * bytesPerSample))
    <> B.word16LE (fromIntegral bytesPerSample) -- bytes in a frame
    <> B.word16LE (fromIntegral (8 * bytesPerSample))
    <> B.string7 "data"
    <> B.word32LE (fromIntegral dataBytes)
    <> foldMap B.int16LE (take count (samples ++ repeat 0))
  where
    hz = sampleRateHz rate
    dataBytes = count * bytesPerSample
