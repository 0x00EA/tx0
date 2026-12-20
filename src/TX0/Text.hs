{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The two text forms a stranger may hand in: a program and a trace.
-- Each is parsed whole, here and nowhere else, into a value that holds
-- only good words. A parse error names a line and a reason, and never
-- repeats what the line said.
--
-- A program:
--
-- > # a comment runs to the end of the line
-- > start 100        the first instruction, octal; at most once; 0 if absent
-- > 100 740000       an address and the word it holds, both octal
--
-- A trace is the accumulator itself, a word a line, with an optional
-- count of memory cycles that the word is held for (decimal, 1 if absent):
--
-- > 000010 125
-- > 000000 125
module TX0.Text
  ( ParseError (..)
  , Reason (..)
  , explain
  , parseProgram
  , parseTrace
  , octal
  , decimal
  , maxInputBytes
  ) where

import Control.Monad (foldM)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as BC
import Data.Char (isDigit, isOctDigit, ord)
import qualified Data.IntMap.Strict as IntMap
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.Maybe (fromMaybe, isJust)
import TX0.Machine (Program (..))
import TX0.Word

-- | The most a program or trace file may hold. A full memory image is
-- 65536 lines of about 14 bytes, a little under a megabyte; four leaves
-- room for comments.
maxInputBytes :: Int
maxInputBytes = 4 * 1024 * 1024

-- | Six octal digits are exactly eighteen bits, so the digit bound is
-- also the bound on a word.
maxOctalDigits :: Int
maxOctalDigits = 6

-- | A count of at most nine digits is under 10^9, so @count *
-- pulsesPerCycle * ticksPerPulse@ stays inside a 64-bit 'Int' (< 5 * 10^15).
maxCountDigits :: Int
maxCountDigits = 9

data Reason
  = BadLine
  | BadAddress
  | BadWord
  | BadCount
  | SecondStart
  | SecondWordAtAddress
  | NoWords
  | TooLarge
  deriving stock (Eq, Show, Enum, Bounded)

-- | Line 0 is the file as a whole.
data ParseError = ParseError {errorLine :: !Int, errorReason :: !Reason}
  deriving stock (Eq, Show)

explain :: Reason -> String
explain BadLine = "not a form this reader accepts"
explain BadAddress = "an address is 1 to 6 octal digits, at most 177777"
explain BadWord = "a word is 1 to 6 octal digits"
explain BadCount = "a count is 1 to 9 decimal digits, at least 1"
explain SecondStart = "a second start line"
explain SecondWordAtAddress = "a second word for one address"
explain NoWords = "no words"
explain TooLarge = "more than 4 MiB"

-- | A whole token of 1 to @most@ digits in a base, as a number.
digits :: (Char -> Bool) -> Int -> Int -> ByteString -> Maybe Int
digits ok base most token
  | BC.null token || BC.length token > most || not (BC.all ok token) = Nothing
  | otherwise = Just (BC.foldl' (\n c -> n * base + (ord c - ord '0')) 0 token)

octal :: Int -> ByteString -> Maybe Int
octal = digits isOctDigit 8

decimal :: Int -> ByteString -> Maybe Int
decimal = digits isDigit 10

word :: ByteString -> Maybe W18
word = fmap (fromBits . fromIntegral) . octal maxOctalDigits

address :: ByteString -> Maybe Addr
address token = octal maxOctalDigits token >>= addrFromInt

-- | The tokens of each line that has any, with its line number.
tokenLines :: ByteString -> Either ParseError [(Int, [ByteString])]
tokenLines input
  | BC.length input > maxInputBytes = Left (ParseError 0 TooLarge)
  | otherwise =
      Right
        [ (n, tokens)
        | (n, line) <- zip [1 ..] (BC.lines input)
        , let tokens = BC.words (BC.takeWhile (/= '#') line)
        , not (null tokens)
        ]

need :: Int -> Reason -> Maybe a -> Either ParseError a
need n reason = maybe (Left (ParseError n reason)) Right

rejectIf :: Bool -> Int -> Reason -> Either ParseError ()
rejectIf bad n reason = if bad then Left (ParseError n reason) else Right ()

parseProgram :: ByteString -> Either ParseError Program
parseProgram input = do
  (start, image) <- tokenLines input >>= foldM line (Nothing, IntMap.empty)
  pure (Program (fromMaybe origin start) image)
  where
    line (start, image) (n, tokens) = case tokens of
      ["start", a] -> do
        at <- need n BadAddress (address a)
        rejectIf (isJust start) n SecondStart
        pure (Just at, image)
      [a, w] -> do
        at <- addrToInt <$> need n BadAddress (address a)
        held <- need n BadWord (word w)
        rejectIf (IntMap.member at image) n SecondWordAtAddress
        pure (start, IntMap.insert at held image)
      _ -> Left (ParseError n BadLine)

-- | The words of a trace, each with the number of cycles it is held.
parseTrace :: ByteString -> Either ParseError (NonEmpty (Int, W18))
parseTrace input = tokenLines input >>= traverse line >>= need 0 NoWords . nonEmpty
  where
    line (n, tokens) = case tokens of
      [w] -> (,) 1 <$> need n BadWord (word w)
      [w, c] -> do
        held <- need n BadWord (word w)
        count <- need n BadCount (decimal maxCountDigits c >>= atLeastOne)
        pure (count, held)
      _ -> Left (ParseError n BadLine)
    atLeastOne c = if c >= 1 then Just c else Nothing
