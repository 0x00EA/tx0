#!/usr/bin/env python3
"""Plant each mutant in turn, run the tests, and print which rule's test saw it.

A mutant is a rule broken on purpose: (file, text, replacement, rule). The
tests must fail on every one. A line that says SURVIVED names a rule that
no test holds; mend the test, not the mutant.
"""
import subprocess
import sys

MUTANTS = [
    ("src/TX0/Word.hs", "foldl' walk (endAround, 0) places", "foldl' walk (False, 0) places", "W1 no end-around carry"),
    ("src/TX0/Word.hs", "testBit w (wordBits - 1 - n)", "testBit w n", "W2 bits numbered from the right"),
    ("src/TX0/Word.hs", "speakerBit = BitIx 14", "speakerBit = BitIx 13", "W2 loudspeaker on bit 13"),
    ("src/TX0/Machine.hs", "ITrn y ->\n    StepResult\n      ((2 * pulsesPerCycle, old) :| [])", "ITrn y ->\n    StepResult\n      ((pulsesPerCycle, old) :| [])", "M1 trn takes one cycle"),
    ("src/TX0/Machine.hs", "((12, old) :| [(2, partial), (2, summed)])", "((12, summed) :| [(2, partial), (2, summed)])", "M1 add shows its sum early"),
    ("src/TX0/Machine.hs", "[(2, partial), (2, summed)]", "[(2, summed), (2, summed)]", "M1 add omits pad transient"),
    ("src/TX0/Machine.hs", "fetched {ac = summed, mbr = operand}", "fetched {ac = partial, mbr = operand}", "M2 add without carries"),
    ("src/TX0/Machine.hs", "IntMap.insert (addrToInt y) old (memory m)", "IntMap.insert (addrToInt y) zero (memory m)", "M3 sto stores zero"),
    ("src/TX0/Machine.hs", "if isNegative old then fetched {pc = y}", "if not (isNegative old) then fetched {pc = y}", "M4 trn jumps on positive"),
    ("src/TX0/Machine.hs", "repeat (pulsesPerCycle, ac next)", "repeat (pulsesPerCycle, zero)", "M5 a halt clears the accumulator"),
    ("src/TX0/Machine.hs", "(7, old) :| [(1, cleared)", "(0, old) :| [(8, cleared)", "M6 cll and clr act at start of cycle 0"),
    ("src/TX0/Machine.hs", "ShiftRight -> (shiftRight complemented", "ShiftRight -> (cycleRight complemented", "M6 shr loses the sign"),
    ("src/TX0/Machine.hs", "FromAc -> penned\n", "FromAc -> mbr m\n", "M6 amb does nothing"),
    ("src/TX0/Machine.hs", "FromAc -> penned\n", "FromAc -> complemented\n", "M6 amb reads post-com AC"),
    ("src/TX0/Machine.hs", "FromTbr -> zero\n", "FromTbr -> mbr m\n", "M6 tbr leaves instruction in MBR"),
    ("src/TX0/Machine.hs", "case field 0o3 of", "case field 0o7 of", "M6 field 0o7 swallows tac+amb"),
    ("src/TX0/Machine.hs", "MoveToLr -> (complemented, buffer)", "MoveToLr -> (complemented, lr m)", "M6 mlr does nothing"),
    ("src/TX0/Machine.hs", "oprHalt = field 0o030000 == 0o030000", "oprHalt = field 0o030000 /= 0", "M7 an in-out order halts"),
    ("src/TX0/Text.hs", "maxOctalDigits = 6", "maxOctalDigits = 7", "T2 seven octal digits"),
    ("src/TX0/Text.hs", "      [a, w] -> do", "      (a : w : _) -> do", "T2 leftover input"),
    ("src/TX0/Text.hs", "rejectIf (IntMap.member at image) n SecondWordAtAddress", "rejectIf False n SecondWordAtAddress", "T3 a second word wins"),
    ("src/TX0/Text.hs", "rejectIf (isJust start) n SecondStart", "rejectIf False n SecondStart", "T3 a second start wins"),
    ("src/TX0/Text.hs", "if c >= 1 then Just c", "if c >= 0 then Just c", "T5 a count of zero"),
    ("src/TX0/Text.hs", ">>= need 0 NoWords . nonEmpty", ">>= need 0 NoWords . nonEmpty . ((1, zero) :)", "T5 an empty trace"),
    ("src/TX0/Text.hs", "BC.length input > maxInputBytes", "BC.length input < 0", "T6 no size limit"),
    ("src/TX0/Signal.hs", "snd (NonEmpty.last trace)", "snd (NonEmpty.head trace)", "S1 a trace holds its first word"),
    ("src/TX0/Audio.hs", "fromIntegral (ones + weigh room)", "fromIntegral (ones + weigh ticks)", "A1 a run counted past its sample"),
    ("src/TX0/Audio.hs", "pulsesSide = cycleMicros * hz", "pulsesSide = (cycleMicros + 1) * hz", "A2 a cycle of 7 microseconds"),
    ("src/TX0/Audio.hs", "go (level d0) 0 ds", "go 0 0 ds", "A3 a click at the start"),
    ("src/TX0/Audio.hs", "map (second (bitAt bit))", "map (second (const True . bitAt bit))", "A4 no bit is read"),
    ("src/TX0/Audio.hs", "tanh (drive * high')", "drive * high'", "A6 no soft limit"),
    ("src/TX0/Audio.hs", "min lowPassHz (nyquistHeadroom * fromIntegral hz)", "lowPassHz", "A6 low-pass not clamped below Nyquist"),
    ("src/TX0/Audio.hs", "| x > 1 = round fullScale", "| x > 1 = round (x * fullScale)", "A7 a loud sample wraps"),
    ("src/TX0/Wav.hs", "take count (samples ++ repeat 0)", "take count samples", "V1 a short file under a long header"),
    ("src/TX0/Wav.hs", "headerBytes - 8 + dataBytes", "headerBytes + dataBytes", "V1 a wrong RIFF size"),
    ("src/TX0/Timeline.hs", "stepAtFrame f = (f * 1000000) `div` (timelineFps * stepMicros)", "stepAtFrame f = (f * 1000000) `div` (timelineFps * cycleMicros)", "L1 stepAtFrame wrong pacing"),
    ("src/TX0/Timeline.hs", "activeBit14 = sum . map fst . filter (bitAt speakerBit . snd) . NonEmpty.toList", "activeBit14 pulses = if bitAt speakerBit (snd (NonEmpty.last pulses)) then 16 else 0", "L1 bit-14 ignores pulses"),
    ("src/TX0/Timeline.hs", "Halted -> Regs curPc (ac next) (mbr next) (lr next)", "Halted -> Regs curPc (ac next) (mbr m) (lr m)", "L1 halt drops post-operate mbr"),
    ("src/TX0/Timeline.hs", "!mods' = updateMods curOp (ac m) (accMods fa)", "!mods' = accMods fa", "L1 sto mod tracking ignored"),
    ("src/TX0/Options.hs", "n >= 1 && n <= maxSeconds", "n >= 0 && n <= maxSeconds", "O1 zero seconds"),
    ("src/TX0/Options.hs", "when (null path) (Left \"empty input file path\")", "when False (Left \"empty input file path\")", "O1 empty input path allowed"),
    ("src/TX0/Options.hs", "if all isAscii v then", "if True then", "O1 non-ascii option digit truncated"),
    ("src/TX0/Options.hs", "when (null v) (Left \"empty path for --out\")", "when False (Left \"empty path for --out\")", "O1 empty out allowed"),
    ("src/TX0/Options.hs", "parseFlags False (\"--rate\" : _) _ = Left \"--rate is not valid for timeline\"", "parseFlags False (\"--rate\" : _ : rest) acc = parseFlags False rest acc", "O1 timeline allows rate"),
    ("src/TX0/Audio.hs", "| hz >= minRateHz && hz <= maxRateHz", "| hz >= minRateHz", "O1 no upper rate"),
]


def main() -> int:
    survivors = 0
    for path, old, new, rule in MUTANTS:
        with open(path) as f:
            source = f.read()
        if source.count(old) != 1:
            print(f"STALE     {rule}")
            survivors += 1
            continue
        with open(path, "w") as f:
            f.write(source.replace(old, new))
        try:
            ran = subprocess.run(["make", "test"], capture_output=True, text=True)
        finally:
            with open(path, "w") as f:
                f.write(source)
        log = ran.stdout + ran.stderr
        if ran.returncode == 0:
            verdict = "SURVIVED"
            survivors += 1
        elif "Test suite spec: FAIL" in log:
            failed = [l.strip().rsplit(":", 1)[0][:2] for l in log.splitlines() if l.startswith(" ") and ": " in l and "FAIL" in l.rsplit(":", 1)[1]]
            verdict = "killed by " + " ".join(sorted(set(failed)))
        else:
            verdict = "DID NOT BUILD"
            survivors += 1
        print(f"{verdict:22}  <- {rule}", flush=True)
    print(f"{len(MUTANTS)} mutants, {survivors} not killed")
    return 1 if survivors else 0


if __name__ == "__main__":
    sys.exit(main())
