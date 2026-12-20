{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DerivingStrategies #-}

-- | Precomputed execution frames for the web console: per-frame
-- instruction counts, modified words, register states, exact pulse-level
-- bit-14 active pulse counts, and a 24-instruction single-step burst at
-- each 60 fps frame boundary.
module TX0.Timeline
  ( StepSnap (..)
  , Frame (..)
  , Timeline (..)
  , timelineFps
  , burstLength
  , timeline
  , encodeTimeline
  ) where

import qualified Data.ByteString.Builder as B
import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IntMap
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NonEmpty
import Data.Maybe (fromMaybe, isNothing)
import TX0.Audio (cycleMicros)
import TX0.Machine
import TX0.Options (Seconds, secondsToInt)
import TX0.Word

-- | Video frame rate of the timeline playback loop.
timelineFps :: Int
timelineFps = 60

-- | Instructions recorded for single-stepping at the start of each frame.
burstLength :: Int
burstLength = 24

-- | Duration of one TX-0 instruction (two 6 us memory cycles).
stepMicros :: Int
stepMicros = 2 * cycleMicros

data StepSnap = StepSnap
  { snapPc :: !Addr
  , snapOp :: !W18
  , snapAc :: !W18
  , snapMbr :: !W18
  , snapLr :: !W18
  }
  deriving stock (Eq, Show)

data Frame = Frame
  { frameStep :: !Int
  , framePc :: !Addr
  , frameAc :: !W18
  , frameMbr :: !W18
  , frameLr :: !W18
  , frameHalted :: !Bool
  , frameBit14Pulses :: !Int
  , frameHits :: ![(Addr, Int)]
  , frameMods :: ![(Addr, W18)]
  , frameBurst :: ![StepSnap]
  }
  deriving stock (Eq, Show)

data Timeline = Timeline
  { timelineFpsUsed :: !Int
  , timelineSeconds :: !Seconds
  , timelineTotalSteps :: !Int
  , timelineFrames :: ![Frame]
  }
  deriving stock (Eq, Show)

data Regs = Regs
  { regPc :: !Addr
  , regAc :: !W18
  , regMbr :: !W18
  , regLr :: !W18
  }

data FrameAcc = FrameAcc
  { accMachine :: !(Maybe Machine)
  , accRegs :: !Regs
  , accMods :: !(IntMap W18)
  , accHits :: !(IntMap Int)
  , accBit14Pulses :: !Int
  , accSteps :: !Int
  , accBurst :: ![StepSnap]
  , accBurstLen :: !Int
  }

data TimelineState = TimelineState
  { stMachine :: !(Maybe Machine)
  , stRegs :: !Regs
  , stMods :: !(IntMap W18)
  , stSteps :: !Int
  }

-- | Cumulative instructions executed before frame @f@, in integer math.
stepAtFrame :: Int -> Int
stepAtFrame f = (f * 1000000) `div` (timelineFps * stepMicros)

-- | Total pulse duration within one instruction during which bit 14 is 1.
activeBit14 :: NonEmpty (Int, W18) -> Int
activeBit14 = sum . map fst . filter (bitAt speakerBit . snd) . NonEmpty.toList

-- | Execute a program for @secs@ seconds and capture @secs * 60@ frames.
timeline :: Seconds -> Program -> Timeline
timeline secs prog = Timeline timelineFps secs totalSteps (reverse revFrames)
  where
    orig = programImage prog
    totalFrames = secondsToInt secs * timelineFps
    initState =
      TimelineState
        { stMachine = Just (boot prog)
        , stRegs = Regs (programStart prog) zero zero zero
        , stMods = IntMap.empty
        , stSteps = 0
        }
    (totalSteps, revFrames) = goFrame 0 initState []

    goFrame :: Int -> TimelineState -> [Frame] -> (Int, [Frame])
    goFrame !f !st accFrames
      | f >= totalFrames = (stSteps st, accFrames)
      | otherwise = case stMachine st of
          Nothing ->
            let regs = stRegs st
                fr =
                  Frame
                    { frameStep = stSteps st
                    , framePc = regPc regs
                    , frameAc = regAc regs
                    , frameMbr = regMbr regs
                    , frameLr = regLr regs
                    , frameHalted = True
                    , frameBit14Pulses = 0
                    , frameHits = []
                    , frameMods = toModsList (stMods st)
                    , frameBurst = []
                    }
             in goFrame (f + 1) st (fr : accFrames)
          Just m0 ->
            let budget = stepAtFrame (f + 1) - stepAtFrame f
                initAcc = FrameAcc (Just m0) (stRegs st) (stMods st) IntMap.empty 0 (stSteps st) [] 0
                endAcc = runSteps budget initAcc
                endRegs = accRegs endAcc
                nextSt =
                  TimelineState
                    { stMachine = accMachine endAcc
                    , stRegs = endRegs
                    , stMods = accMods endAcc
                    , stSteps = accSteps endAcc
                    }
                fr =
                  Frame
                    { frameStep = stSteps st
                    , framePc = regPc endRegs
                    , frameAc = regAc endRegs
                    , frameMbr = regMbr endRegs
                    , frameLr = regLr endRegs
                    , frameHalted = isNothing (accMachine endAcc)
                    , frameBit14Pulses = accBit14Pulses endAcc
                    , frameHits = toHitsList (accHits endAcc)
                    , frameMods = toModsList (accMods endAcc)
                    , frameBurst = reverse (accBurst endAcc)
                    }
             in goFrame (f + 1) nextSt (fr : accFrames)

    toHitsList hits = [(fromMaybe origin (addrFromInt a), c) | (a, c) <- IntMap.toAscList hits]
    toModsList mods = [(fromMaybe origin (addrFromInt a), v) | (a, v) <- IntMap.toAscList mods]

    runSteps :: Int -> FrameAcc -> FrameAcc
    runSteps !remSteps !fa
      | remSteps <= 0 = fa
      | otherwise = case accMachine fa of
          Nothing -> fa
          Just m ->
            let curPc = pc m
                curOp = readMem curPc m
                !hits' = IntMap.insertWith (+) (addrToInt curPc) 1 (accHits fa)
                StepResult pulses st next = step m
                !b14' = accBit14Pulses fa + activeBit14 pulses
                !mods' = updateMods curOp (ac m) (accMods fa)
                !regs' = case st of
                  Running -> Regs (pc next) (ac next) (mbr next) (lr next)
                  Halted -> Regs curPc (ac next) (mbr next) (lr next)
                !mNext = case st of
                  Running -> Just next
                  Halted -> Nothing
                snap = StepSnap curPc curOp (ac next) (mbr next) (lr next)
                (bl', revB') =
                  if accBurstLen fa < burstLength
                    then (accBurstLen fa + 1, snap : accBurst fa)
                    else (accBurstLen fa, accBurst fa)
                fa' =
                  FrameAcc
                    { accMachine = mNext
                    , accRegs = regs'
                    , accMods = mods'
                    , accHits = hits'
                    , accBit14Pulses = b14'
                    , accSteps = accSteps fa + 1
                    , accBurst = revB'
                    , accBurstLen = bl'
                    }
             in runSteps (remSteps - 1) fa'

    updateMods :: W18 -> W18 -> IntMap W18 -> IntMap W18
    updateMods opWord oldAc mods = case decode opWord of
      ISto y ->
        let addr = addrToInt y
         in case IntMap.lookup addr orig of
              Nothing -> mods
              Just origWord
                | oldAc == origWord -> IntMap.delete addr mods
                | otherwise -> IntMap.insert addr oldAc mods
      _ -> mods

encodeTimeline :: Timeline -> B.Builder
encodeTimeline tl =
  B.string7 "{\"fps\":"
    <> B.intDec (timelineFpsUsed tl)
    <> B.string7 ",\"seconds\":"
    <> B.intDec (secondsToInt (timelineSeconds tl))
    <> B.string7 ",\"stepMicros\":"
    <> B.intDec stepMicros
    <> B.string7 ",\"totalSteps\":"
    <> B.intDec (timelineTotalSteps tl)
    <> B.string7 ",\"frames\":["
    <> commaSep encodeFrame (timelineFrames tl)
    <> B.string7 "]}"

encodeFrame :: Frame -> B.Builder
encodeFrame fr =
  B.string7 "{\"s\":"
    <> B.intDec (frameStep fr)
    <> B.string7 ",\"pc\":"
    <> B.intDec (addrToInt (framePc fr))
    <> B.string7 ",\"ac\":"
    <> B.word32Dec (toBits (frameAc fr))
    <> B.string7 ",\"mbr\":"
    <> B.word32Dec (toBits (frameMbr fr))
    <> B.string7 ",\"lr\":"
    <> B.word32Dec (toBits (frameLr fr))
    <> B.string7 ",\"h\":"
    <> B.intDec (if frameHalted fr then 1 else 0)
    <> B.string7 ",\"b14\":"
    <> B.intDec (frameBit14Pulses fr)
    <> B.string7 ",\"hits\":["
    <> commaSep (\(a, c) -> B.intDec (addrToInt a) <> B.char7 ',' <> B.intDec c) (frameHits fr)
    <> B.string7 "],\"mods\":["
    <> commaSep (\(a, v) -> B.intDec (addrToInt a) <> B.char7 ',' <> B.word32Dec (toBits v)) (frameMods fr)
    <> B.string7 "],\"burst\":["
    <> commaSep encodeSnap (frameBurst fr)
    <> B.string7 "]}"

encodeSnap :: StepSnap -> B.Builder
encodeSnap sp =
  B.intDec (addrToInt (snapPc sp))
    <> B.char7 ','
    <> B.word32Dec (toBits (snapOp sp))
    <> B.char7 ','
    <> B.word32Dec (toBits (snapAc sp))
    <> B.char7 ','
    <> B.word32Dec (toBits (snapMbr sp))
    <> B.char7 ','
    <> B.word32Dec (toBits (snapLr sp))

commaSep :: (a -> B.Builder) -> [a] -> B.Builder
commaSep _ [] = mempty
commaSep f (x : xs) = f x <> foldMap (\y -> B.char7 ',' <> f y) xs
