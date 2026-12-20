#!/usr/bin/env node
// Verify bit-for-bit parity between site/js/tx0-{core,audio}.js and the Haskell oracle (tx0-audio).

import assert from "node:assert/strict";
import { execFileSync } from "node:child_process";
import fs from "node:fs";
import os from "node:os";
import path from "node:path";

import {
  MASK18,
  SPEAKER_BIT,
  add18,
  bitAt,
  clearPen,
  cry18,
  cycleRight,
  decodeInstr,
  pad18,
  parseProgram,
  shiftRight,
  simulateProgram,
  stateAtStep,
  stepInto,
  toBin2,
  toOct6
} from "../site/js/tx0-core.js";
import { DEFAULT_RATE_HZ, encodeWav, simulateAndRender } from "../site/js/tx0-audio.js";

const tx0AudioBin = process.argv[2];
if (!tx0AudioBin) {
  console.error("Usage: node scripts/verify-js-parity.mjs <path-to-tx0-audio>");
  process.exit(2);
}

const repoRoot = process.cwd();
const manifestPath = path.join(repoRoot, "examples", "manifest.json");
const manifest = JSON.parse(fs.readFileSync(manifestPath, "utf8"));

// 1. Validate manifest.json against examples/*.tx0
const exampleTx0Files = fs
  .readdirSync(path.join(repoRoot, "examples"))
  .filter((f) => f.endsWith(".tx0"))
  .sort();
const manifestFiles = manifest.map((m) => m.file).sort();
assert.deepEqual(manifestFiles, exampleTx0Files, "manifest.json must list every examples/*.tx0 file");

for (const entry of manifest) {
  const src = fs.readFileSync(path.join(repoRoot, "examples", entry.file), "utf8");
  const prog = parseProgram(src);
  assert.equal(prog.wordsCount, entry.words, `${entry.file} word count mismatch`);
  assert.ok(entry.spotlights && entry.spotlights.length >= 1, `${entry.file} needs spotlights`);
  for (const sp of entry.spotlights) {
    const a = parseInt(sp.addr, 8);
    assert.ok(prog.image.has(a), `${entry.file} spotlight addr ${sp.addr} missing from image`);
  }
}

// 2. Unit & pulse-level parity checks matching SPEC.md W1..W2, M1..M7
function runOne(ac, instrWord, memPairs = []) {
  const mem = new Uint32Array(65536);
  mem[0] = instrWord;
  for (const [a, v] of memPairs) mem[a] = v;
  const st = { pc: 0, ac, mbr: 0, lr: 0, halted: false };
  const pCounts = new Int32Array(7);
  const pWords = new Uint32Array(7);
  const meta = { curPc: 0, opWord: 0, runLen: 0, wroteAddr: -1, wroteVal: 0, halted: false };
  stepInto(st, mem, pCounts, pWords, meta);
  const expanded = [];
  for (let i = 0; i < meta.runLen; i++) {
    for (let k = 0; k < pCounts[i]; k++) expanded.push(pWords[i]);
  }
  return { st, mem, expanded, meta };
}

// W1 / M2 add + M1 pulses
{
  const { st, expanded } = runOne(3, 0o200010, [[8, 5]]);
  assert.equal(st.ac, 8);
  assert.equal(expanded.length, 16);
  assert.deepEqual(expanded, [
    ...Array(12).fill(3),
    6, 6,
    8, 8
  ]);
  // Ones' complement end-around carry: (-0) + 5 = 5, 3 + (-3) = -0
  assert.equal(add18(MASK18, 5), 5);
  assert.equal(add18(3, (~3) & MASK18), MASK18);
  assert.equal(cry18(pad18(0o400001, 0o400001), 0o400001), add18(0o400001, 0o400001));
}

// M6 cyl, amz, tbr, tac+amb, pen, shr, cyr, clc pulses
{
  const rCyl = runOne(0o400001, 0o600031);
  assert.equal(rCyl.st.ac, 3);
  assert.equal(rCyl.expanded[12], 0);
  assert.equal(rCyl.expanded[14], 3);

  const rAmz = runOne(10, 0o600051);
  assert.equal(rAmz.st.ac, 10);

  const rTbr = runOne(123, 0o600023);
  assert.equal(rTbr.st.mbr, 0);
  assert.equal(rTbr.st.ac, 123);

  const rTacAmb = runOne(0o400001, 0o600035);
  assert.equal(rTacAmb.st.mbr, 0o400001);
  assert.equal(rTacAmb.st.ac, 3);

  assert.equal(runOne(0o777777, 0o600100).st.ac, clearPen(0o777777));
  assert.equal(shiftRight(0o400002), 0o600001);
  assert.equal(cycleRight(0o000001), 0o400000);

  const rClc = runOne(0o123456, 0o740040);
  assert.deepEqual(rClc.expanded, [
    ...Array(7).fill(0o123456),
    0, 0,
    ...Array(7).fill(MASK18)
  ]);
}

// Instruction decoding preserves combined micro-ops on hlt / ios / opr and cyl restrictions
{
  assert.equal(toBin2(3), "11");
  assert.equal(decodeInstr(0o770000).mnemonic, "cla hlt");
  assert.equal(decodeInstr(0o630201).mnemonic, "amb mlr hlt");
  assert.equal(decodeInstr(0o620040).mnemonic, "com ios");
  assert.equal(decodeInstr(0o640740).mnemonic, "clr pen com cyr");
  assert.equal(decodeInstr(0o700031).mnemonic, "cll cyl");
  assert.equal(decodeInstr(0o600231).mnemonic, "mlr cyl");
  assert.equal(decodeInstr(0o600431).mnemonic, "amb shr pad cry");
  assert.equal(decodeInstr(0o600631).mnemonic, "amb cyr pad cry");
  assert.equal(decodeInstr(0o600071).mnemonic, "amb com pad cry");
}

// Contiguous stepping test across frame 0 -> frame 1 boundary on bach.tx0
{
  const bachSrc = fs.readFileSync(path.join(repoRoot, "examples", "bach.tx0"), "utf8");
  const bachProg = parseProgram(bachSrc);
  const bachSim = simulateProgram(bachProg, 2, SPEAKER_BIT);
  const before = stateAtStep(bachProg, bachSim, 1388);
  const atBoundary = stateAtStep(bachProg, bachSim, 1389); // crosses frame 0 (1388 steps) into frame 1
  const next = stateAtStep(bachProg, bachSim, 1390);
  assert.equal(before.stepNum, 1388);
  assert.equal(atBoundary.stepNum, 1389);
  assert.equal(next.stepNum, 1390);
  assert.equal(atBoundary.justRan.curPc, before.regs.pc, "step 1389 executes step 1388's PC");
  assert.equal(next.justRan.curPc, atBoundary.regs.pc, "step 1390 executes step 1389's PC");
}

// 3. Oracle parity against Haskell tx0-audio timeline & program WAV on all 10 examples
const tmpDir = fs.mkdtempSync(path.join(os.tmpdir(), "tx0-parity-"));
try {
  const wavCheckIds = new Set(["daisy", "bach", "drums"]);

  for (const entry of manifest) {
    const tx0Path = path.join(repoRoot, "examples", entry.file);
    const src = fs.readFileSync(tx0Path, "utf8");
    const prog = parseProgram(src);

    const t0 = performance.now();
    let jsSim;
    let pcmRes = null;
    if (wavCheckIds.has(entry.id)) {
      const both = simulateAndRender(prog, entry.seconds, DEFAULT_RATE_HZ, SPEAKER_BIT);
      jsSim = both.sim;
      pcmRes = both.pcm;
    } else {
      jsSim = simulateProgram(prog, entry.seconds, SPEAKER_BIT);
    }
    const totalMs = performance.now() - t0;

    const jsonPath = path.join(tmpDir, `${entry.id}.json`);
    execFileSync(tx0AudioBin, ["timeline", tx0Path, "--seconds", String(entry.seconds), "--out", jsonPath], {
      stdio: "pipe"
    });
    const hsTl = JSON.parse(fs.readFileSync(jsonPath, "utf8"));

    assert.equal(jsSim.fps, hsTl.fps, `${entry.id}: fps mismatch`);
    assert.equal(jsSim.totalSteps, hsTl.totalSteps, `${entry.id}: totalSteps mismatch`);
    assert.equal(jsSim.frames.length, hsTl.frames.length, `${entry.id}: frame count mismatch`);

    for (let f = 0; f < hsTl.frames.length; f++) {
      const jf = jsSim.frames[f];
      const hf = hsTl.frames[f];
      assert.equal(jf.startStep, hf.s, `${entry.id} frame ${f}: s mismatch`);
      assert.equal(jf.endRegs.pc, hf.pc, `${entry.id} frame ${f}: pc mismatch`);
      assert.equal(jf.endRegs.ac, hf.ac, `${entry.id} frame ${f}: ac mismatch`);
      assert.equal(jf.endRegs.mbr, hf.mbr, `${entry.id} frame ${f}: mbr mismatch`);
      assert.equal(jf.endRegs.lr, hf.lr, `${entry.id} frame ${f}: lr mismatch`);
      assert.equal(jf.halted ? 1 : 0, hf.h, `${entry.id} frame ${f}: h mismatch`);
      assert.equal(jf.b14Pulses, hf.b14, `${entry.id} frame ${f}: b14 mismatch`);
      assert.deepEqual(jf.hits.flat(), hf.hits, `${entry.id} frame ${f}: hits mismatch`);
      assert.deepEqual(jf.endMods.flat(), hf.mods, `${entry.id} frame ${f}: mods mismatch`);
    }

    // Check first active frame stateAtStep vs Haskell frame 0 burst
    const hf0 = hsTl.frames[0];
    for (let b = 0; b < hf0.burst.length / 5; b++) {
      const st = stateAtStep(prog, jsSim, b + 1, SPEAKER_BIT);
      assert.equal(st.justRan.curPc, hf0.burst[b * 5], `${entry.id} burst ${b} curPc`);
      assert.equal(st.justRan.opWord, hf0.burst[b * 5 + 1], `${entry.id} burst ${b} opWord`);
      assert.equal(st.regs.ac, hf0.burst[b * 5 + 2], `${entry.id} burst ${b} ac`);
      assert.equal(st.regs.mbr, hf0.burst[b * 5 + 3], `${entry.id} burst ${b} mbr`);
      assert.equal(st.regs.lr, hf0.burst[b * 5 + 4], `${entry.id} burst ${b} lr`);
    }

    let wavInfo = "";
    if (pcmRes) {
      const wavPath = path.join(tmpDir, `${entry.id}.wav`);
      execFileSync(tx0AudioBin, ["program", tx0Path, "--seconds", String(entry.seconds), "--out", wavPath], {
        stdio: "pipe"
      });
      const hsWav = fs.readFileSync(wavPath);
      const jsWav = Buffer.from(encodeWav(DEFAULT_RATE_HZ, pcmRes.int16Samples));

      assert.equal(jsWav.length, hsWav.length, `${entry.id}: WAV byte length mismatch`);
      // Compare 44-byte RIFF/WAVE header exactly
      assert.ok(jsWav.subarray(0, 44).equals(hsWav.subarray(0, 44)), `${entry.id}: WAV header mismatch`);

      const sampleCount = pcmRes.int16Samples.length;
      let maxDiff = 0;
      for (let i = 0; i < sampleCount; i++) {
        const hsSample = hsWav.readInt16LE(44 + i * 2);
        const diff = Math.abs(pcmRes.int16Samples[i] - hsSample);
        if (diff > maxDiff) maxDiff = diff;
      }
      assert.ok(maxDiff <= 1, `${entry.id}: PCM sample maxDiff=${maxDiff} > 1 LSB`);
      wavInfo = `, single-pass sim+pcm (maxDiff ${maxDiff} LSB)`;
    }

    console.log(
      `PASS ${entry.id.padEnd(12)} ${String(entry.words).padStart(3)}w  ${String(jsSim.totalSteps).padStart(7)} steps  ${totalMs.toFixed(1)} ms${wavInfo}`
    );
  }
} finally {
  fs.rmSync(tmpDir, { recursive: true, force: true });
}
