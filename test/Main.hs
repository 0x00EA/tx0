{-# LANGUAGE OverloadedStrings #-}

-- | The rules of SPEC.md, each as a test named for its rule.
module Main (main) where

import Data.Bits (shiftL, shiftR, xor, (.&.), (.|.))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as BL
import Data.Either (isLeft)
import Data.Int (Int16)
import qualified Data.IntMap.Strict as IntMap
import Data.List (unfoldr)
import qualified Data.List.NonEmpty as NonEmpty
import Data.Maybe (fromJust)
import Data.Word (Word32)
import Numeric (showOct)
import TX0.Audio
import TX0.Machine
import TX0.Options
import TX0.Signal
import TX0.Text
import TX0.Timeline
import TX0.Wav
import TX0.Word
import Test.Tasty (TestTree, defaultMain, testGroup)
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck hiding ((.&.))

main :: IO ()
main = defaultMain (testGroup "tx0" [wordTests, machineTests, textTests, audioTests, wavTests, timelineTests, optionTests])

-- Generators ---------------------------------------------------------

allOnes :: Word32
allOnes = 0o777777

newtype AnyWord = AnyWord W18 deriving (Show)

-- | Words at the ends of the range as often as words inside it.
instance Arbitrary AnyWord where
  arbitrary =
    AnyWord . fromBits
      <$> oneof [elements [0, 1, allOnes, 0o400000, 0o377777, 0o000010], choose (0, allOnes)]

newtype AnyRate = AnyRate SampleRate deriving (Show)

instance Arbitrary AnyRate where
  arbitrary = AnyRate . fromJust . sampleRate <$> elements [8000, 11025, 44100, 48000, 96000, 192000]

octalOf :: (Integral a) => a -> String
octalOf n = showOct (toInteger n) ""

w :: Word32 -> W18
w = fromBits

addr :: Int -> Addr
addr = fromJust . addrFromInt

sec :: Int -> Seconds
sec = fromJust . secondsFromInt

-- Words --------------------------------------------------------------

-- | Ones' complement addition, the obvious way: add, and bring a carry
-- out of the top round to the bottom.
obviousAdd :: W18 -> W18 -> W18
obviousAdd a b = fromBits (if s > allOnes then s + 1 else s)
  where
    s = toBits a + toBits b

wordTests :: TestTree
wordTests =
  testGroup
    "words"
    [ testProperty "W1 pad then cry is ones' complement addition" $
        \(AnyWord a) (AnyWord b) -> add a b === obviousAdd a b
    , testProperty "W2 bit 0 is the sign and bit 17 the least significant" $
        \(AnyWord a) ->
          map (\n -> bitAt (fromJust (bitIx n)) a) [0 .. 17]
            === map (\n -> toBits a `shiftR` (17 - n) .&. 1 == 1) [0 .. 17]
    , testCase "W2 the loudspeaker is on bit 14" $
        map (bitAt speakerBit . w) [0o000010, 0o777767] @?= [True, False]
    ]

-- Machine ------------------------------------------------------------

machineOf :: W18 -> [(Int, Word32)] -> Machine
machineOf acc image = (boot (Program origin (IntMap.fromList (map (fmap w) image)))) {ac = acc}

-- | One instruction at address 0, and the machine after it.
after :: W18 -> Word32 -> Machine
after acc instruction = stepNext (step (machineOf acc [(0, instruction)]))

-- | Expand pulse-count runs into one element per pulse.
expand :: [(Int, a)] -> [a]
expand = concatMap (uncurry replicate)

-- | An example program run to its halt: the accumulator it is left with,
-- and the machine as the halt found it. The bound is far more
-- instructions than any example takes, so a loop with no end fails here.
halted :: FilePath -> IO (W18, Machine)
halted path = do
  text <- BS.readFile path
  program <- either (assertFailure . show) pure (parseProgram text)
  maybe (assertFailure (path ++ " does not halt")) pure (go (5000000 :: Int) (boot program))
  where
    go 0 _ = Nothing
    go n m = case step m of
      StepResult _ Halted next -> Just (ac next, next)
      StepResult _ Running next -> go (n - 1) next

register :: Machine -> Int -> W18
register m a = IntMap.findWithDefault zero a (memory m)

-- | One step of the shift register of drums.tx0 and turing.tx0, the obvious
-- way: shift right, and feed a one that falls off back in at bits 0 and 7.
shiftRegister :: Word32 -> Word32
shiftRegister x = (x `shiftR` 1) `xor` (if odd x then 0o402000 else 0)

rotateLeft :: W18 -> W18
rotateLeft a = fromBits ((toBits a `shiftL` 1) .|. (toBits a `shiftR` 17))

counterLoopProgram :: BS.ByteString
counterLoopProgram =
  BC.unlines
    [ "start 0"
    , "0 740000"
    , "1 200020"
    , "2 200021"
    , "3 000020"
    , "4 740040"
    , "5 400000"
    , "20 000000"
    , "21 000001"
    ]

recaman :: Int -> Word32
recaman count = go 1 0 [0]
  where
    go n cur seen
      | n > count = fromIntegral cur
      | cur - n > 0 && (cur - n) `notElem` seen = go (n + 1) (cur - n) ((cur - n) : seen)
      | otherwise = go (n + 1) (cur + n) ((cur + n) : seen)

machineTests :: TestTree
machineTests =
  testGroup
    "machine"
    [ testProperty "M1 sto, add, trn and opr each take two cycles (16 pulses)" $
        \(AnyWord a) ->
          let pulses instr = sum (map fst (NonEmpty.toList (stepPulses (step (machineOf a [(0, instr)])))))
           in map pulses [0o000010, 0o200010, 0o400123, 0o600000] === [16, 16, 16, 16]
    , testCase "M1 add holds old AC through 1.4, pad through 1.6, sum through 1.8" $
        expand (NonEmpty.toList (stepPulses (step (machineOf (w 3) [(0, 0o200010), (8, 5)]))))
          @?= map w (replicate 12 3 ++ replicate 2 6 ++ replicate 2 8)
    , testCase "M1 a sequence of sto, add, trn and opr across time pulses" $
        -- add 10, sto 11, trn 0, clc, hlt
        take 80 (expand (run (machineOf zero [(0, 0o200010), (1, 0o000011), (2, 0o400000), (3, 0o740040), (4, 0o630000), (8, 5)])))
          @?= map w (replicate 12 0 ++ replicate 43 5 ++ replicate 2 0 ++ replicate 23 allOnes)
    , testProperty "M2 add leaves the sum of the accumulator and the register" $
        \(AnyWord a) (AnyWord b) -> ac (after' a b) === obviousAdd a b
    , testCase "M3 sto puts the accumulator in the register" $
        -- add 10, sto 11, cla, add 11, hlt
        expand (run (machineOf zero [(0, 0o200010), (1, 0o000011), (2, 0o740000), (3, 0o200011), (4, 0o630000), (8, 5)])) !! 100
          @?= w 5
    , testProperty "M4 trn jumps when the accumulator is negative, and only then" $
        \(AnyWord a) -> addrToInt (pc (after a 0o400123)) === (if toBits a >= 0o400000 then 0o123 else 1)
    , testProperty "M5 a halted machine holds its accumulator" $
        \(AnyWord a) -> take 50 (drop 16 (expand (run (machineOf a [(0, 0o630000)])))) === replicate 50 a
    , testProperty "M6 amb, pad and cry together cycle the accumulator left" $
        \(AnyWord a) ->
          (ac (after a 0o600031), expand (NonEmpty.toList (stepPulses (step (machineOf a [(0, 0o600031)])))))
            === (rotateLeft a, replicate 12 a ++ replicate 2 zero ++ replicate 2 (rotateLeft a))
    , testProperty "M6 amb, com and cry (amz) add minus zero" $
        \(AnyWord a) -> ac (after a 0o600051) === obviousAdd a (w allOnes)
    , testProperty "M6 tbr clears mbr to zero instead of leaving the fetched word" $
        \(AnyWord a) -> (mbr (after a 0o600003), ac (after a 0o600023)) === (zero, a)
    , testProperty "M6 tac does not suppress amb, lmb or tbr" $
        \(AnyWord a) -> (mbr (after a 0o600005), ac (after a 0o600035)) === (a, rotateLeft a)
    , testProperty "M6 pen clears bits 0 and 1 when no light pen is seen" $
        \(AnyWord a) -> ac (after a 0o600100) === clearPen a
    , testProperty "M6 cyr undoes a cycle left" $
        \(AnyWord a) -> ac (after (rotateLeft a) 0o600600) === a
    , testProperty "M6 shr keeps the sign" $
        \(AnyWord a) -> toBits (ac (after a 0o600400)) === (toBits a `shiftR` 1) .|. (toBits a .&. 0o400000)
    , testProperty "M6 cll and clr act at 0.8 before com at 1.2" $
        \(AnyWord a) ->
          expand (NonEmpty.toList (stepPulses (step (machineOf a [(0, 0o740040)]))))
            === replicate 7 a ++ replicate 2 zero ++ replicate 7 (w allOnes)
    , testProperty "M6 mlr then lmb brings a word back through the live register" $
        -- amb+mlr puts AC in LR; cla; lmb+pad brings it back.
        \(AnyWord a) -> expand (run (machineOf a [(0, 0o600201), (1, 0o740000), (2, 0o600022), (3, 0o630000)])) !! 70 === a
    , testProperty "M7 an in-out order changes nothing and keeps running" $
        \(AnyWord a) n ->
          let res = step (machineOf a [(0, 0o620000 .|. (fromIntegral (n :: Int) .&. 7) `shiftL` 9)])
           in (stepStatus res, ac (stepNext res)) === (Running, a)
    , testCase "M8 the minimal counter loop makes the bit pattern its comment states" $ do
        program <- either (assertFailure . show) pure (parseProgram counterLoopProgram)
        map (bitAt speakerBit) (take 192 (expand (run (boot program))))
          @?= replicate 73 False ++ replicate 23 True ++ replicate 7 True ++ replicate 66 False ++ replicate 23 True
    , testCase "M8 bach.tx0 leaves the total period count" $ do
        (final, _) <- halted "examples/bach.tx0"
        final @?= w (2 * sum [29 + 37 + 2 * (44 + 58 + 74), 29 + 33 + 2 * (49 + 66 + 78), 28 + 33 + 2 * (44 + 66 + 78), 29 + 37 + 2 * (44 + 58 + 74)] + 271)
    , testCase "M8 daisy.tx0 leaves the total period count" $ do
        (final, _) <- halted "examples/daisy.tx0"
        final @?= w (sum [555, 463, 367, 279, 93, 105, 111, 201, 111, 473])
    , testCase "M8 korobeiniki.tx0 leaves the total period count" $ do
        (final, _) <- halted "examples/korobeiniki.tx0"
        final @?= w (sum [2 * 59, 44, 47, 2 * 52, 47, 44, 2 * 39, 39, 47, 2 * 59, 52, 47, 3 * 44, 47, 2 * 52, 2 * 59, 2 * 47, 2 * 39, 3 * 39, 2 * 52, 62, 2 * 78, 70, 62, 3 * 59, 47, 2 * 59, 52, 47, 2 * 44, 44, 47, 2 * 52, 2 * 59, 2 * 47, 2 * 39, 4 * 39])
    , testCase "M8 arp.tx0 leaves the total period count" $ do
        (final, _) <- halted "examples/arp.tx0"
        final @?= w (11 * sum [6 + 7 + 9, 5 + 6 + 7, 7 + 9 + 11, 5 + 7 + 8, 6 + 9 + 12, 5 + 7 + 10, 8 + 10 + 12, 5 + 7 + 12, 6 + 7 + 9])
    , testCase "M8 op87.tx0 leaves the total period count" $ do
        (final, _) <- halted "examples/op87.tx0"
        let pu = sum [25, 29, 34, 29]
            a = sum [3 * 43, 3 * 43, 6 * 38]
            b1 = sum [3 * 38, 3 * 38, 3 * 34, 32, 2 * 29]
            b2 = sum [4 * 51, 2 * 32, 3 * 34, 32, 2 * 29]
            c = sum [4 * 34, 2 * 38, 3 * 32, 29, 4 * 25, 2 * 25, 4 * 38, 7 * 34]
        final @?= w (6 * pu + 2 * a + b1 + b2 + 2 * c)
    , testCase "M8 shepard.tx0 leaves the total period count" $ do
        (final, _) <- halted "examples/shepard.tx0"
        final @?= w (3 * sum [11 .. 22])
    , testCase "M8 recaman.tx0 leaves a(64) and marks visited table" $ do
        (final, m) <- halted "examples/recaman.tx0"
        final @?= w (recaman 64)
        register m (0o1000 + fromIntegral (recaman 64)) @?= w allOnes
    , testCase "M8 turing.tx0 leaves the shift register after 48 steps" $ do
        (final, _) <- halted "examples/turing.tx0"
        final @?= w (iterate shiftRegister 0o135724 !! 48)
    , testCase "M8 drums.tx0 leaves the shift register after 1780 steps" $ do
        (final, _) <- halted "examples/drums.tx0"
        final @?= w (iterate shiftRegister 1 !! (6 * 180 + 7 * 100))
    , testCase "M8 megalovania.tx0 leaves the total period count" $ do
        (final, _) <- halted "examples/megalovania.tx0"
        final @?= w (2 * sum [28, 25, 24, 22] + 4 * sum [89, 100, 61, 65, 76, 29, 35, 39] + 64)
    ]
  where
    after' a b = stepNext (step (machineOf a [(0, 0o200010), (8, toBits b)]))

-- Text ---------------------------------------------------------------

-- | A program, and noise to write it with: the text form allows comments
-- and loose spacing, and the round trip must hold through both.
data Written = Written Program [String] deriving (Show)

instance Arbitrary Written where
  arbitrary = do
    cells <- listOf ((,) <$> oneof [choose (0, 8), choose (0, 0o177777)] <*> arbitrary)
    let image = IntMap.fromList [(a, x) | (a, AnyWord x) <- cells]
    start <- fromJust . addrFromInt <$> oneof [pure 0, choose (0, 0o177777)]
    noise <- infiniteListOf (elements ["", " ", "\t", "  # 777 note", "\r"])
    -- A start of 0 may be left out; any other must be written.
    startLines <- elements ([["start " ++ octalOf (addrToInt start)]] ++ [[] | addrToInt start == 0])
    let wordLines = [octalOf a ++ " " ++ octalOf (toBits x) | (a, x) <- IntMap.toList image]
    pure (Written (Program start image) (zipWith (++) (startLines ++ wordLines) noise))

-- | Lines no reader should accept in a program, each with its reason.
badProgramLines :: [(String, Reason)]
badProgramLines =
  [ ("1000000 0", BadAddress)
  , ("200000 0", BadAddress)
  , ("8 0", BadAddress)
  , ("-1 0", BadAddress)
  , ("0x1 0", BadAddress)
  , ("\217\163 0", BadAddress)
  , ("start 200000", BadAddress)
  , ("0 1000000", BadWord)
  , ("0 9", BadWord)
  , ("0 1e3", BadWord)
  , ("0 0 0", BadLine)
  , ("0", BadLine)
  , ("start", BadLine)
  , ("\0", BadLine)
  ]

textTests :: TestTree
textTests =
  testGroup
    "text"
    [ testProperty "T1 a program read back is the program written" $
        \(Written program ls) -> parseProgram (BC.pack (unlines ls)) === Right program
    , testProperty "T2 one bad line fails the whole program, at that line" $
        \(Written _ ls) (NonNegative k) -> forAll (elements badProgramLines) $ \(bad, reason) ->
          let at = k `mod` (length ls + 1)
              (before, rest) = splitAt at ls
           in parseProgram (BC.pack (unlines (before ++ [bad] ++ rest))) === Left (ParseError (at + 1) reason)
    , testCase "T3 a second word for an address, or a second start, is refused" $ do
        parseProgram "5 1\n6 1\n5 2\n" @?= Left (ParseError 3 SecondWordAtAddress)
        parseProgram "start 1\n\nstart 1\n" @?= Left (ParseError 3 SecondStart)
    , testProperty "T4 a trace read back is the trace written" $
        \(NonEmpty runs) ->
          let trace = [(c, x) | (Positive c, AnyWord x) <- runs]
              line (c, x) = octalOf (toBits x) ++ (if c == 1 then "" else " " ++ show c) ++ " # held"
           in parseTrace (BC.pack (unlines (map line trace))) === Right (NonEmpty.fromList trace)
    , testProperty "S1 a trace that ends holds its last word, and a program is runs of pulses" $
        \(AnyWord a) (AnyWord b) (Positive c) ->
          take (c * pulsesPerCycle + 60) (expand (traceSignal ((c, a) NonEmpty.:| [(1, b)])))
            === replicate (c * pulsesPerCycle) a ++ replicate 60 b
    , testCase "T5 a trace with a bad count, a bad word or no word is refused" $ do
        parseTrace "10 0\n" @?= Left (ParseError 1 BadCount)
        parseTrace "10\n10 1234567890\n" @?= Left (ParseError 2 BadCount)
        parseTrace "10 -1\n" @?= Left (ParseError 1 BadCount)
        parseTrace "1000000\n" @?= Left (ParseError 1 BadWord)
        parseTrace "10 1 1\n" @?= Left (ParseError 1 BadLine)
        parseTrace "# nothing\n\n" @?= Left (ParseError 0 NoWords)
    , testCase "T6 input over the size limit is refused" $ do
        parseProgram (BC.replicate (maxInputBytes + 1) '\n') @?= Left (ParseError 0 TooLarge)
        parseTrace (BC.replicate (maxInputBytes + 1) '\n') @?= Left (ParseError 0 TooLarge)
    ]

-- Audio --------------------------------------------------------------

-- | 'density' the obvious way: one list element a tick.
obviousDensity :: Timing -> [(Int, Bool)] -> [Double]
obviousDensity t runs = unfoldr oneSample (concatMap (\(c, b) -> replicate (c * ticksPerPulse t) b) runs)
  where
    oneSample ticks = case splitAt (ticksPerSample t) ticks of
      (one, rest)
        | length one == ticksPerSample t -> Just (fromIntegral (length (filter id one)) / fromIntegral (ticksPerSample t), rest)
      _ -> Nothing

-- | The frequency of a signal, from its upward crossings of a dead band.
-- A crossing counts when the signal has been under the band and then
-- reaches over it, however many samples it takes.
pitchOf :: SampleRate -> [Int16] -> Maybe Double
pitchOf r samples = case crossings of
  (first : _ : _) -> Just (fromIntegral (sampleRateHz r) * fromIntegral (length crossings - 1) / fromIntegral (last crossings - first))
  _ -> Nothing
  where
    band = 2000
    crossings = reverse (snd (foldl' see (False, []) (zip [0 :: Int ..] samples)))
    see (armed, found) (i, s)
      | s < negate band = (True, found)
      | s > band && armed = (False, i : found)
      | otherwise = (armed, found)

squareWave :: Int -> [(Int, W18)]
squareWave half = cycle [(half * pulsesPerCycle, w 0o000010), (half * pulsesPerCycle, zero)]

audioTests :: TestTree
audioTests =
  testGroup
    "audio"
    [ testProperty "A1 the density of each sample is the part of its time the bit was a one" $
        \(AnyRate r) -> forAll (resize 8 (listOf ((,) <$> choose (0, 20) <*> arbitrary))) $ \runs ->
          density (timing r) runs === obviousDensity (timing r) runs
    , testProperty "A2 a tick divides the pulse and the sample exactly" $
        \(AnyRate r) ->
          let t = timing r
           in (ticksPerSample t * cycleMicros * sampleRateHz r, gcd (ticksPerPulse t) (ticksPerSample t))
                === (ticksPerPulse t * pulsesPerCycle * 1000000, 1)
    , testProperty "A3 an accumulator that does not change is silence" $
        \(AnyRate r) (AnyWord x) -> take 3000 (render r speakerBit (repeat (1, x))) === replicate 3000 0
    , testProperty "A4 a bit that changes every N cycles sounds at 1 / (2 N cycles)" $
        \(AnyRate r) -> forAll (elements [50, 125, 400]) $ \half ->
          let heard = pitchOf r (take (sampleRateHz r) (render r speakerBit (squareWave half)))
              expected = 1000000 / fromIntegral (2 * half * cycleMicros) :: Double
           in counterexample (show (heard, expected)) (maybe False (\f -> abs (f - expected) / expected < 0.005) heard)
    , testProperty "A5 only the chosen bit is heard" $
        \(AnyRate r) -> take 3000 (render r (fromJust (bitIx 13)) (squareWave 125)) === replicate 3000 0
    , testProperty "A6 the loudspeaker stays inside full scale" $
        \(AnyRate r) -> forAll (listOf (choose (0, 1))) $ \ds -> all (\y -> y >= -1 && y <= 1) (speaker r ds)
    , testProperty "A6 the loudspeaker low-pass stays below Nyquist at every rate" $
        \(AnyRate r) -> effectiveLowPassHz r < fromIntegral (sampleRateHz r) / 2
    , testProperty "A7 no number wraps when it is made a sample" $
        \x -> let q = quantise x in q >= -32767 && q <= 32767
    , testCase "A7 full scale, past it, and what is no number" $
        map quantise [1, -1, 2, -2, 1 / 0, -1 / 0, 0 / 0, 0.5] @?= [32767, -32767, 32767, -32767, 32767, -32767, 0, 16384]
    ]

-- WAV ----------------------------------------------------------------

le32 :: BL.ByteString -> Int
le32 = foldr (\b n -> n * 256 + fromIntegral b) 0 . BL.unpack . BL.take 4

le16s :: BL.ByteString -> [Int16]
le16s = unfoldr pair . BL.unpack
  where
    pair (lo : hi : rest) = Just (fromIntegral lo .|. (fromIntegral hi `shiftL` 8), rest)
    pair _ = Nothing

wavTests :: TestTree
wavTests =
  testGroup
    "wav"
    [ testProperty "V1 the file holds the samples asked for, and its header says so" $
        \(AnyRate r) (NonNegative count) samples ->
          let bytes = B.toLazyByteString (wav r count samples)
              field at = le32 (BL.drop at bytes)
           in conjoin
                [ BL.length bytes === fromIntegral (headerBytes + 2 * count)
                , field 4 === headerBytes - 8 + 2 * count
                , field 24 === sampleRateHz r
                , field 28 === 2 * sampleRateHz r
                , field 40 === 2 * count
                , le16s (BL.drop (fromIntegral headerBytes) bytes) === take count (samples ++ repeat 0)
                ]
    ]

-- Timeline -----------------------------------------------------------

timelineTests :: TestTree
timelineTests =
  testGroup
    "timeline"
    [ testCase "L1 timeline produces 60 frames per second and sums frame hits accurately" $ do
        prog <- either (assertFailure . show) pure (parseProgram counterLoopProgram)
        let tl = timeline (sec 1) prog
            stepOf f = (f * 1000000) `div` (timelineFps * 12)
        timelineFpsUsed tl @?= 60
        timelineSeconds tl @?= sec 1
        length (timelineFrames tl) @?= 60
        mapM_
          (\(i, fr) -> do
              frameStep fr @?= stepOf i
              sum (map snd (frameHits fr)) @?= stepOf (i + 1) - stepOf i)
          (zip [0 ..] (timelineFrames tl))
        case timelineFrames tl of
          fr0 : _ -> do
            length (frameBurst fr0) @?= burstLength
            map snapPc (frameBurst fr0) @?= map addr (take 24 (cycle [0 .. 5]))
            map snapOp (frameBurst fr0) @?= map w (take 24 (cycle [0o740000, 0o200020, 0o200021, 0o000020, 0o740040, 0o400000]))
          [] -> assertFailure "empty timeline"
        let jsonPrefix = "{\"fps\":60,\"seconds\":1,\"stepMicros\":12,\"totalSteps\":83333,\"frames\":["
        assertBool "json prefix" (BC.pack jsonPrefix `BS.isPrefixOf` BL.toStrict (B.toLazyByteString (encodeTimeline tl)))
    , testCase "L1 halted program finishes with halted frames and matches final AC" $ do
        text <- BS.readFile "examples/drums.tx0"
        prog <- either (assertFailure . show) pure (parseProgram text)
        let tl = timeline (sec 5) prog
        length (timelineFrames tl) @?= 300
        case reverse (timelineFrames tl) of
          endFr : _ -> do
            frameHalted endFr @?= True
            frameAc endFr @?= w 129968
            lookup (addr 0o0217) (frameMods endFr) @?= Just (w 129968)
            frameHits endFr @?= []
            frameBurst endFr @?= []
          [] -> assertFailure "empty timeline"
    , testCase "L1 self-modifying code records modified instruction words" $ do
        text <- BS.readFile "examples/recaman.tx0"
        prog <- either (assertFailure . show) pure (parseProgram text)
        let tl = timeline (sec 9) prog
        case reverse (timelineFrames tl) of
          endFr : _ -> do
            frameHalted endFr @?= True
            lookup (addr 0o0013) (frameMods endFr) @?= Just (w 0o201032)
            lookup (addr 0o0033) (frameMods endFr) @?= Just (w 0o001032)
            lookup (addr 0o0131) (frameMods endFr) @?= Just (w 26)
          [] -> assertFailure "empty timeline"
    , testCase "L1 timeline counts exact pulse-level bit-14 duty and preserves post-halt mbr and lr" $ do
        prog <- either (assertFailure . show) pure (parseProgram "start 0\n0 740040\n1 630201\n")
        let tl = timeline (sec 1) prog
        case timelineFrames tl of
          fr0 : fr1 : _ -> do
            frameHalted fr0 @?= True
            framePc fr0 @?= addr 1
            frameAc fr0 @?= w 0o777777
            frameMbr fr0 @?= w 0o777777
            frameLr fr0 @?= w 0o777777
            -- 0.1..1.1 hold zero (9 pulses), 1.2..1.8 hold 777777 (7 pulses), then hlt holds 777777 (16 pulses).
            frameBit14Pulses fr0 @?= 23
            frameBit14Pulses fr1 @?= 0
            case frameBurst fr0 of
              [_, sp1] -> do
                snapMbr sp1 @?= w 0o777777
                snapLr sp1 @?= w 0o777777
              _ -> assertFailure "expected 2 burst snaps"
          _ -> assertFailure "expected frames"
    ]

-- Options ------------------------------------------------------------

optionTests :: TestTree
optionTests =
  testGroup
    "options"
    [ testCase "O1 options out of range are refused" $
        mapM_
          (\flags -> assertBool (unwords flags) (isLeft (parseOptions flags)))
          [ ["trace", "f", "--seconds", "0"]
          , ["trace", "f", "--seconds", show (maxSeconds + 1)]
          , ["trace", "f", "--seconds", "1e9"]
          , ["trace", "f", "--seconds", "99999999999999999999"]
          , ["trace", "f", "--seconds", "\x131"]
          , ["trace", "f", "--rate", show (minRateHz - 1)]
          , ["trace", "f", "--rate", show (maxRateHz + 1)]
          , ["trace", "f", "--bit", "18"]
          , ["trace", "f", "--bit", "-1"]
          , ["program", ""]
          , ["trace", "f", "--out", ""]
          , ["trace", "f", "--out"]
          , ["trace", "f", "--loud", "1"]
          , ["timeline", "f", "--rate"]
          , ["timeline", "f", "--rate", "8000"]
          , ["timeline", "f", "--bit", "3"]
          ]
    , testCase "O1 options in range are taken" $ do
        parseOptions ["program", "in", "--seconds", "600", "--rate", "8000", "--bit", "0", "--out", "o.wav"]
          @?= Right (RunAudio (AudioOptions ProgramAudio "in" "o.wav" (sec 600) (fromJust (sampleRate 8000)) (fromJust (bitIx 0))))
        parseOptions ["timeline", "in", "--seconds", "5", "--out", "t.json"]
          @?= Right (RunTimeline (TimelineOptions "in" "t.json" (sec 5)))
    , testCase "O1 the kind of input must be named" $
        assertBool "no kind" (isLeft (parseOptions ["f"]) && isLeft (parseOptions ["tape", "f"]))
    ]
