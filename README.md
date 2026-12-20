# tx0

Music from one bit of a 1956 MIT computer: a [TX-0](https://en.wikipedia.org/wiki/TX-0)
emulator, loudspeaker synth, and live assembly console.

Open the live console on [GitHub Pages](https://0x00ea.github.io/tx0/) to
watch 18-bit neon register lamps and step through code. You can also tap
any accumulator bit (`0`–`17`), edit octal words live, or download
`.wav` archives and binaries from
[GitHub Releases](https://github.com/0x00EA/tx0/releases).

The TX-0 at MIT's Building 26 drove a small loudspeaker from bit 14 of its
accumulator. A program made a sound as it ran, so programmers could hear
a loop, a halt, or a fault. This tool turns either input into a WAV file
or an execution timeline:

- a **program** using the 1956 4-instruction order code and 16-bit
  addresses (paired with Building 26's nominal 6 µs cycle and bit-14
  loudspeaker)
- a **trace** holding raw octal accumulator words and cycle counts from
  another simulator

```
make build
make test                          # Haskell unit, property, and timeline tests
make test-js                       # verify browser JS core against tx0-audio
make examples                      # each examples/*.tx0 -> a .wav here
make site                          # build the GitHub Pages console in _site/
$(cabal list-bin tx0-audio) trace examples/click.trace --out click.wav
```

```
tx0-audio (program | trace) FILE [--out PATH] [--seconds N] [--rate HZ] [--bit N]
tx0-audio timeline FILE [--out PATH] [--seconds N]
```

It needs GHC 9.10 or later and cabal, as [ghcup](https://www.haskell.org/ghcup/)
installs them. `make` adds ghcup's directory to `PATH`. On a Debian or
Ubuntu host without `libgmp-dev`, `make` links the runtime gmp library
that GHC asks for.

## The two inputs

A program lists octal addresses and words. [examples/manifest.json](examples/manifest.json)
catalogs the 10 curated examples, and each file comments its design.

```
start 0
0  740000   # cla
1  200020   # add 20
```

A trace lists octal words, each with an optional decimal count of 6 µs
memory cycles. Any tool that prints the accumulator can produce one.

```
000010 125
000000 125
```

## Examples

Each of these top-10 programs uses the 1956 4-instruction order code.
Instruction bumming packs combined micro-ops, bit fields, residual-AC
loops, and self-modifying code into 1,276 words total. `make examples`
renders them all.

| File | Words | Work | Sound |
|---|---|---|---|
| `bach.tx0` | 134 | J.S. Bach, Prelude in C Major (BWV 846) bars 1-4 | baroque 16th-note arpeggios resolving to C5 |
| `daisy.tx0` | 60 | Daisy Bell in G major, 3/4 waltz opening | 1961 computer-music classic on bit 14 |
| `korobeiniki.tx0` | 124 | Korobeiniki (Tetris Theme A), 8-bar A-section | B-minor folk melody tuned within 7.5 cents |
| `megalovania.tx0` | 117 | self-modifying bar and melody sequencer | the opening four-bar riff of Megalovania |
| `arp.tx0` | 106 | rapid 35 Hz triad arpeggiation across nine chords | shimmering 1-bit chiptune chords |
| `op87.tx0` | 130 | syncopated six-phrase study in D-flat major (Op. 87) | eight-bar D-flat major melody tuned within 5.7 cents |
| `shepard.tx0` | 166 | three-octave pulse-weighted chromatic scale | tones that climb without getting higher |
| `recaman.tx0` | 110 | Recaman's sequence with core-memory visited bitmap | spiraling two-octave D-minor melodic arcs |
| `turing.tx0` | 164 | 18-bit LFSR pentatonic sequencer across 4 generations | evolving D-minor pentatonic hook over bass roots |
| `drums.tx0` | 165 | 32-step sequencer of kicks, snares, and hats | two-bar drum pattern near 120 BPM |

## How it works

1. `TX0.Machine` executes instructions and emits the accumulator across
   each time pulse (8 pulses per 6 µs memory cycle).
2. `TX0.Audio.density` computes the exact fraction of each sample period
   for which the chosen accumulator bit is 1, using whole ticks.
3. `TX0.Audio.speaker` applies a high pass, a low pass, and a soft limit.
4. `TX0.Wav` streams 16-bit PCM samples into a RIFF/WAVE file.
5. `site/js/tx0-core.js` and `site/js/tx0-audio.js` mirror the Haskell
   core in browser JavaScript, verified against `tx0-audio` by `make test-js`.

## What it is not

- The loudspeaker stage assumes `120 Hz` high-pass, `5000 Hz` low-pass
  clamped below Nyquist, and drive `1.5` in `TX0/Audio.hs`. Nobody
  measured the real amplifier.
- Time pulses model 8 equal `0.75 µs` intervals per `6 µs` cycle. Real
  TX-0 timing used adjustable analog delay lines. The 1956 64K
  S-memory had a `5 µs` cycle and no documented bit-14 speaker, while
  Building 26's 4K core from 1958 ran near `6 µs`.
- Toggle Switch Storage (addresses `000000` to `000017` octal) is not
  a separate read-only bank, and `TAC` and `TBR` switches stay at zero.
- There are no in-out devices. Real `ios` (`0o020000`) waited for slow
  devices (heard as gaps), and `r1c` and `r3c` read paper tape into AC
  bits `0, 3, 6, 9, 12, 15` (with `r3c` cycling AC between reads). Here
  they take two cycles and modify nothing.
- It models the 1956 4-instruction order code only, not the 1960 code
  with its index register.

`SPEC.md` states every rule and its check. `make test` runs the Haskell
tests, `make test-js` verifies browser parity, and `make mutants` breaks
each rule on purpose and shows that a test fails.
