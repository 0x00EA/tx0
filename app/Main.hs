-- | The edge: read one bounded file, write one sound file. Everything
-- that decides is in the library.
module Main (main) where

import Control.Exception (onException)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as B
import System.Directory (removePathForcibly, renameFile)
import System.Environment (getArgs)
import System.Exit (die)
import System.IO (IOMode (..), withBinaryFile)
import TX0.Audio (render, sampleRateHz)
import TX0.Options
import TX0.Signal (programSignal, traceSignal)
import TX0.Text (ParseError (..), explain, maxInputBytes, parseProgram, parseTrace)
import TX0.Timeline (encodeTimeline, timeline, timelineFps, timelineFrames)
import TX0.Wav (wav)

commandPaths :: Command -> (FilePath, FilePath)
commandPaths (RunAudio opts) = (audioInput opts, audioOutput opts)
commandPaths (RunTimeline opts) = (tlInput opts, tlOutput opts)

payloadOf :: Command -> BS.ByteString -> Either ParseError (B.Builder, String)
payloadOf cmd input = case cmd of
  RunAudio opts -> do
    sig <- case audioSource opts of
      ProgramAudio -> programSignal <$> parseProgram input
      TraceAudio -> traceSignal <$> parseTrace input
    let r = audioRate opts
        count = secondsToInt (audioSeconds opts) * sampleRateHz r
    pure
      ( wav r count (render r (audioBit opts) sig)
      , audioOutput opts ++ ": " ++ show count ++ " samples at " ++ show (sampleRateHz r) ++ " Hz"
      )
  RunTimeline opts -> do
    prog <- parseProgram input
    let tl = timeline (tlSeconds opts) prog
    pure
      ( encodeTimeline tl
      , tlOutput opts ++ ": " ++ show (length (timelineFrames tl)) ++ " frames at " ++ show timelineFps ++ " fps"
      )

main :: IO ()
main = do
  cmd <- either (\problem -> die (problem ++ "\n" ++ usage)) pure . parseOptions =<< getArgs
  let (inPath, outPath) = commandPaths cmd
  -- One byte over the limit is enough for the parser to see it was passed.
  input <- withBinaryFile inPath ReadMode (`BS.hGet` (maxInputBytes + 1))
  (builder, summary) <- either (die . located inPath) pure (payloadOf cmd input)
  let beside = outPath ++ ".part"
  -- Written beside and renamed, so a reader never sees half a file.
  ( do
      withBinaryFile beside WriteMode $ \h -> B.hPutBuilder h builder
      renameFile beside outPath
    )
    `onException` removePathForcibly beside
  putStrLn summary
  where
    located path (ParseError n reason) = path ++ ": line " ++ show n ++ ": " ++ explain reason
