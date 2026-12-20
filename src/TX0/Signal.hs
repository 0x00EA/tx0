-- | The accumulator through time, from either kind of input, in the one
-- form the sound is made from: runs of a count of time pulses (8 per
-- 6 us memory cycle) and the word held through them. Both lists have no
-- end, because a machine that has stopped still holds a word.
module TX0.Signal
  ( programSignal
  , traceSignal
  ) where

import Data.Bifunctor (first)
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NonEmpty
import TX0.Machine (Program, boot, pulsesPerCycle, run)
import TX0.Word (W18)

-- | A program is run from its start, emitting pulse runs.
programSignal :: Program -> [(Int, W18)]
programSignal = run . boot

-- | A trace gives cycle counts, scaled to pulse runs, and holds its last word.
traceSignal :: NonEmpty (Int, W18) -> [(Int, W18)]
traceSignal trace =
  map (first (* pulsesPerCycle)) (NonEmpty.toList trace)
    ++ repeat (pulsesPerCycle, snd (NonEmpty.last trace))
