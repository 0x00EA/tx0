{-# LANGUAGE DerivingStrategies #-}

-- | The command line, parsed once into a value with every bound applied.
module TX0.Options
  ( AudioSource (..)
  , AudioOptions (..)
  , TimelineOptions (..)
  , Command (..)
  , Seconds
  , secondsFromInt
  , secondsToInt
  , defaultSeconds
  , maxSeconds
  , parseOptions
  , usage
  ) where

import Control.Monad (when)
import qualified Data.ByteString.Char8 as BC
import Data.Char (isAscii)
import Data.Maybe (fromMaybe)
import TX0.Audio (SampleRate, defaultRate, maxRateHz, minRateHz, sampleRate)
import TX0.Text (decimal)
import TX0.Word (BitIx, bitIx, speakerBit)

-- | Duration in whole seconds, 1 to 'maxSeconds'.
newtype Seconds = Seconds Int
  deriving stock (Eq, Ord, Show)

-- | The longest sound. At the highest rate it is 230 MB of samples, far
-- under the 4 GB a WAV header can state.
maxSeconds :: Int
maxSeconds = 600

defaultSeconds :: Seconds
defaultSeconds = Seconds 2

secondsFromInt :: Int -> Maybe Seconds
secondsFromInt n
  | n >= 1 && n <= maxSeconds = Just (Seconds n)
  | otherwise = Nothing

secondsToInt :: Seconds -> Int
secondsToInt (Seconds n) = n

data AudioSource = ProgramAudio | TraceAudio
  deriving stock (Eq, Show, Enum, Bounded)

data AudioOptions = AudioOptions
  { audioSource :: !AudioSource
  , audioInput :: !FilePath
  , audioOutput :: !FilePath
  , audioSeconds :: !Seconds
  , audioRate :: !SampleRate
  , audioBit :: !BitIx
  }
  deriving stock (Eq, Show)

data TimelineOptions = TimelineOptions
  { tlInput :: !FilePath
  , tlOutput :: !FilePath
  , tlSeconds :: !Seconds
  }
  deriving stock (Eq, Show)

data Command
  = RunAudio !AudioOptions
  | RunTimeline !TimelineOptions
  deriving stock (Eq, Show)

data RawFlags = RawFlags
  { flagOut :: !(Maybe FilePath)
  , flagSeconds :: !Seconds
  , flagRate :: !SampleRate
  , flagBit :: !BitIx
  }

usage :: String
usage =
  unlines
    [ "Usage:"
    , "  tx0-audio (program | trace) FILE [--out PATH] [--seconds N] [--rate HZ] [--bit N]"
    , "  tx0-audio timeline FILE [--out PATH] [--seconds N]"
    , "  --out PATH    output file path (tx0.wav, or tx0.json for timeline)"
    , "  --seconds N   duration in seconds, 1 to " ++ show maxSeconds ++ " (2)"
    , "  --rate HZ     sample rate in Hz, " ++ show minRateHz ++ " to " ++ show maxRateHz ++ " (48000)"
    , "  --bit N       accumulator bit on loudspeaker, 0 to 17 (14)"
    ]

parseOptions :: [String] -> Either String Command
parseOptions (kind : path : flags) = do
  when (null path) (Left "empty input file path")
  case kind of
    "program" -> RunAudio . toAudio ProgramAudio <$> parseFlags True flags initFlags
    "trace" -> RunAudio . toAudio TraceAudio <$> parseFlags True flags initFlags
    "timeline" -> RunTimeline . toTimeline <$> parseFlags False flags initFlags
    _ -> Left "the first word is program, trace or timeline"
  where
    initFlags = RawFlags Nothing defaultSeconds defaultRate speakerBit
    toAudio src raw =
      AudioOptions
        { audioSource = src
        , audioInput = path
        , audioOutput = fromMaybe "tx0.wav" (flagOut raw)
        , audioSeconds = flagSeconds raw
        , audioRate = flagRate raw
        , audioBit = flagBit raw
        }
    toTimeline raw =
      TimelineOptions
        { tlInput = path
        , tlOutput = fromMaybe "tx0.json" (flagOut raw)
        , tlSeconds = flagSeconds raw
        }

    parseFlags :: Bool -> [String] -> RawFlags -> Either String RawFlags
    parseFlags _ [] acc = Right acc
    parseFlags allowAudio ("--out" : v : rest) acc = do
      when (null v) (Left "empty path for --out")
      parseFlags allowAudio rest acc {flagOut = Just v}
    parseFlags allowAudio ("--seconds" : v : rest) acc =
      number v >>= named "--seconds" . secondsFromInt >>= \s -> parseFlags allowAudio rest acc {flagSeconds = s}
    parseFlags True ("--rate" : v : rest) acc =
      number v >>= named "--rate" . sampleRate >>= \r -> parseFlags True rest acc {flagRate = r}
    parseFlags False ("--rate" : _) _ = Left "--rate is not valid for timeline"
    parseFlags True ("--bit" : v : rest) acc =
      number v >>= named "--bit" . bitIx >>= \b -> parseFlags True rest acc {flagBit = b}
    parseFlags False ("--bit" : _) _ = Left "--bit is not valid for timeline"
    parseFlags _ (flag : _) _ = Left ("unknown or incomplete option: " ++ takeWhile (`elem` flagChars) flag)

    -- Six digits hold every value an option may take.
    number v = named "a number" (if all isAscii v then decimal 6 (BC.pack v) else Nothing)
    named what = maybe (Left ("out of range: " ++ what)) Right
    flagChars = '-' : ['a' .. 'z']
parseOptions _ = Left "a kind and a file are needed"
