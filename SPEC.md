# tx0: what must be true

The sound that the TX-0's loudspeaker made, from a program or from a
trace of the accumulator. Each rule has an ID, never used again, and a
command that checks it. `make mutants` breaks each rule on purpose and
shows that its test fails.

Sources: Lincoln Laboratory Memo `6M-4789-1` (*A Functional Description of
the TX-0 Computer*, Oct 1958), MIT Memo `M-5001-1` (*Preliminary
Programming for TX-0*), the simh TX-0 simulator (`TX-0/tx0_cpu.c`, 1956
mode), RLE Technical Report 627 (*TX-0 Computer History*), and Levy,
*Hackers*, chapter 1.

Scope: the 4-instruction order code and 65,536-word (16-bit) address
space come from the 1956 Lincoln Laboratory TX-0. The nominal 6 µs
machine cycle and the documented AC bit-14 loudspeaker belong to the MIT
Building 26 period from July 1958, when the machine still ran the 1956
order code with 4,096 words of core memory. The 1956 64K S-memory had a
5 µs core cycle and no documented bit-14 speaker.

## Words

**W1 — Addition.** `pad` then `cry` MUST equal ones' complement addition
with an end-around carry, for every pair of words.
Verify: `make test`

**W2 — Bit numbers.** Bit 0 MUST be the sign and bit 17 the least
significant. The loudspeaker MUST be on bit 14 unless the caller names
another bit.
Verify: `make test`

## Machine

The machine is the TX-0 of 1956: `sto`, `add`, `trn`, `opr`, an 18-bit
word and a 16-bit address. Memory that the program does not name holds
zero. The accumulator starts at zero.

**M1 — Time.** `sto`, `add`, `trn` and `opr` MUST each take two memory
cycles (16 time pulses: `0.1` to `0.8` in Cycle 0, `1.1` to `1.8` in
Cycle 1). `add` MUST hold the prior accumulator through `1.4` (12
pulses), its partial add (`pad`) through `1.5` and `1.6` (2 pulses), and
its full sum (`cry`) through `1.7` and `1.8` (2 pulses).
Verify: `make test`
⟨open⟩ `6M-4789-1` (Section I), `M-5001-1` (p. 1) and RLE TR-627 state
two 6 µs cycles per instruction. Whether the `6M-4789-1` pulse
schematic lets `trn` skip Cycle 1 waits on a direct reading of that
diagram. Real pulses were unevenly spaced by adjustable delay elements
and are modeled as 8 equal 0.75 µs intervals per cycle.

**M2 — add.** `add x` MUST leave in the accumulator the sum, by W1, of
the accumulator and register x.
Verify: `make test`

**M3 — sto.** `sto x` MUST put the accumulator in register x and leave
the accumulator as it was.
Verify: `make test`

**M4 — trn.** `trn x` MUST take the next instruction from x when bit 0
of the accumulator is a one, and MUST NOT when it is a zero.
Verify: `make test`

**M5 — Halt.** After `hlt` the accumulator MUST hold its last word for
all later time.
Verify: `make test`

**M6 — Operate orders.** The orders in one `opr` word MUST act in this
pulse sequence:

- `0.8`: `cll`, `clr`.
- `1.1`: `pen` (`0o104 == 0o100`), `tac` (`0o104 == 0o004`).
- `1.2`: `amb` (`1`), `lmb` (`2`), `tbr` (`3`) on bits 16–17 (`0o003`),
  and `com` (`0o000040`). `amb` MUST read the accumulator before `com` flips
  it, and `tbr` MUST load zero (the TBR switches) into `mbr` rather than
  leaving the fetched instruction word in `mbr`.
- `1.3`–`1.4`: `mlr`, `shr`, or `cyr` (`0o600`).
- `1.5`: `pad` (`0o000020`).
- `1.7`: `cry` (`0o000010`).
- `1.8`: `hlt` (`0o030000`).

Thus `amb pad cry` (`600031`) cycles the accumulator left (showing zero
at `1.5`–`1.6`), `amb com cry` (`600051`, `amz`) adds minus zero to the
accumulator, `tbr` (`600003`) clears `mbr` to zero, `tac` (`0o004`) does
not suppress `amb`, `lmb` or `tbr`, and `cla com` (`740040`) holds the
prior accumulator through `0.7` (7 pulses), zero through `0.8`–`1.1`
(2 pulses) and all ones through `1.2`–`1.8` (7 pulses).
Verify: `make test`
⟨open⟩ Bitsavers OCR of `6M-4789-1` p. 12 reads `(1.3) PAD`, likely a
misread of `(1.5)` because `shr` and `cyr` act at `1.3`–`1.4`. Direct
inspection of the p. 12 scan, Section IX, and `tx0_cpu.c` will confirm
both `pad`'s pulse and whether `0o005`–`0o007` (`tac` with `amb`, `lmb`
or `tbr`) were legal in hardware.

**M7 — No devices.** An in-out order (`pnt`, `p6h`, `p7h`, `r1c`, `r3c`,
`dis`) MUST take its two cycles and change nothing. The TAC and TBR
switches are all zero, and light pen flip-flops 1 and 2 (bit 1 became
the light gun flip-flop in 1960) are both zero. Real `r1c` and `r3c`
read into AC bits 0, 3, 6, 9, 12 and 15 (with `r3c` cycling AC right
between reads), and `ios` (`0o020000`) paused the machine for its
device, which a listener heard as a gap. This one does not.
Verify: `make test`

**M8 — The examples.** The minimal six-instruction counter loop MUST make
the exact bit-14 pulse pattern from its cycle timing. Each program in
`examples/` MUST halt, with the result that its comment states in the
accumulator or in its registers.
Verify: `make test`

## Input

**T1 — Program text.** A program is lines of `ADDRESS WORD` in octal, at
most one `start ADDRESS` line, blank lines, and comments from `#` to the
end of the line. A program written in this form MUST read back as the
same program. The start is 0 when no line gives it.
Verify: `make test`

**T2 — Whole lines only.** A line that is not one of the forms of T1, an
address over 177777, a word over 777777, or text after the word MUST fail
the whole program. The error names the line and a reason, and MUST NOT
repeat the line's text.
Verify: `make test`

**T3 — One word an address.** A second word for one address, or a second
`start` line, MUST fail the whole program.
Verify: `make test`

**T4 — Trace text.** A trace is lines of `WORD` or `WORD COUNT`: the
accumulator in octal, and the decimal number of memory cycles for which
it is held, 1 when absent. A trace written in this form MUST read back as
the same trace.
Verify: `make test`

**T5 — Trace limits.** A count of zero, a count of more than 9 digits, a
bad word, text after the count, or a trace with no words MUST fail the
whole trace.
Verify: `make test`

**T6 — Size.** Input of more than 4 MiB MUST be refused. The program
reads no more than one byte past that limit.
Verify: `make test`

**S1 — After the end.** A trace is played one time, and its last word is
then held for all later time, as M5 does for a program.
Verify: `make test`

## Sound

**A1 — Density.** Each sample MUST be made from the exact part of its
period for which the bit was a one. The fast calculation MUST equal the
calculation that counts one tick at a time.
Verify: `make test`

**A2 — Time.** A memory cycle is 6 microseconds and has 8 time pulses
(0.75 microseconds each). Time is counted in whole ticks that divide
both one pulse and one sample period. No time is kept in floating point.
Verify: `make test`

**A3 — Silence.** An accumulator that does not change MUST give samples
that are all zero, from the first sample.
Verify: `make test`

**A4 — Pitch.** A bit that changes every N cycles MUST sound at
1 / (2 × N × 6 µs), within 0.5 %, at every sample rate.
Verify: `make test`

**A5 — One bit.** Only the chosen bit is heard.
Verify: `make test`

**A6 — Loudspeaker.** The loudspeaker's output MUST stay inside −1 to 1,
and its low-pass cutoff MUST stay below Nyquist at every allowed sample
rate (clamped to `0.45 × rate`). Its three constants (120 Hz high-pass,
5000 Hz low-pass, drive 1.5) are assumptions for a small 1950s console
monitor speaker. Nobody measured the amplifier or the loudspeaker.
Verify: `make test`
⟨open⟩ The constants wait on a recording of the machine or a schematic.

**A7 — Samples.** No number wraps when it becomes a 16-bit sample. A
number outside −1 to 1 becomes full scale, and one that is no number
becomes zero.
Verify: `make test`

## Output

**V1 — File.** The WAV file MUST hold exactly seconds × rate samples,
mono, 16 bits, and its header MUST say so for any input.
Verify: `make test`

**L1 — Timeline.** For `tx0-audio timeline`, a program MUST produce
seconds × 60 frames paced at 12 µs per instruction, recording execution
counts per address, modified original image words, exact pulse-level
bit-14 active pulse counts (`0` to `steps × 16`), post-operate register
states including on halt, and a leading 24-instruction burst per active
frame.
Verify: `make test`

**O1 — Options.** Seconds outside 1 to 600, a rate outside 8000 to
192000 Hz, a bit outside 0 to 17, an empty `--out` path, and `--rate` or
`--bit` passed to `timeline` MUST be refused.
Verify: `make test`

**F1 — Whole files.** The output is written beside its name and then
renamed, so that a reader never sees half a file.
Verify: read `app/Main.hs`. No test checks it.
