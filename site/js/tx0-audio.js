// Exact integer-tick PCM synthesizer and RIFF/WAVE encoder.
// Mirrored from src/TX0/Audio.hs and src/TX0/Wav.hs.

import {
  CYCLE_MICROS,
  PULSES_PER_CYCLE,
  SPEAKER_BIT,
  simulateProgram,
  stepInto
} from "./tx0-core.js";

export const DEFAULT_RATE_HZ = 48000;
export const HIGH_PASS_HZ = 120;
export const LOW_PASS_HZ = 5000;
export const NYQUIST_HEADROOM = 0.45;
export const DRIVE = 1.5;

function gcd(a, b) {
  let x = a;
  let y = b;
  while (y !== 0) {
    const t = x % y;
    x = y;
    y = t;
  }
  return x;
}

export function timing(rateHz) {
  const pulsesSide = CYCLE_MICROS * rateHz;
  const sampleSide = PULSES_PER_CYCLE * 1000000;
  const common = gcd(pulsesSide, sampleSide);
  return {
    ticksPerPulse: pulsesSide / common,
    ticksPerSample: sampleSide / common
  };
}

export function effectiveLowPassHz(rateHz) {
  return Math.min(LOW_PASS_HZ, NYQUIST_HEADROOM * rateHz);
}

export function quantise(x) {
  if (x >= -1 && x <= 1) return Math.round(x * 32767);
  if (x > 1) return 32767;
  if (x < -1) return -32767;
  return 0;
}

// Execute a program once and produce both the timeline simulation and exact 16-bit PCM + sparkline.
export function simulateAndRender(program, seconds, rateHz = DEFAULT_RATE_HZ, speakerBit = SPEAKER_BIT) {
  const count = seconds * rateHz;
  const floatSamples = new Float32Array(count);
  const int16Samples = new Int16Array(count);

  const { ticksPerPulse, ticksPerSample } = timing(rateHz);
  const invPerSample = 1 / ticksPerSample;
  const dt = 1 / rateHz;
  const smooth = 1 - Math.exp(-2 * Math.PI * effectiveLowPassHz(rateHz) * dt);
  const rc = 1 / (2 * Math.PI * HIGH_PASS_HZ);
  const keep = rc / (rc + dt);

  let settled = false;
  let low = 0;
  let high = 0;
  let ones = 0;
  let room = ticksPerSample;
  let sampleIdx = 0;

  function pushRun(pulses, bitIsOn) {
    let ticks = pulses * ticksPerPulse;
    while (ticks > 0 && sampleIdx < count) {
      if (ticks < room) {
        if (bitIsOn) ones += ticks;
        room -= ticks;
        ticks = 0;
      } else {
        if (bitIsOn) ones += room;
        ticks -= room;
        const density = ones * invPerSample;
        const level = 2 * density - 1;
        if (!settled) {
          low = level;
          high = 0;
          settled = true;
        }
        const lowNext = low + smooth * (level - low);
        const highNext = keep * (high + lowNext - low);
        const out = Math.tanh(DRIVE * highNext);
        low = lowNext;
        high = highNext;
        floatSamples[sampleIdx] = out;
        int16Samples[sampleIdx] = quantise(out);
        sampleIdx++;
        ones = 0;
        room = ticksPerSample;
      }
    }
  }

  function finishTail(st, mem, pCounts, pWords, meta, bitMask) {
    while (sampleIdx < count) {
      if (st.halted) {
        pushRun(PULSES_PER_CYCLE, (st.ac & bitMask) !== 0);
      } else {
        stepInto(st, mem, pCounts, pWords, meta);
        for (let i = 0; i < meta.runLen; i++) {
          pushRun(pCounts[i], (pWords[i] & bitMask) !== 0);
        }
      }
    }
  }

  const sim = simulateProgram(program, seconds, speakerBit, { pushRun, finishTail });
  const sparkline = new Float32Array(sim.frames.length);
  for (let f = 0; f < sim.frames.length; f++) {
    const fr = sim.frames[f];
    sparkline[f] = fr.totalPulses > 0 ? fr.b14Pulses / fr.totalPulses : 0;
  }

  return {
    sim,
    pcm: { rateHz, floatSamples, int16Samples, sparkline }
  };
}

export function renderPcm(program, seconds, rateHz = DEFAULT_RATE_HZ, speakerBit = SPEAKER_BIT) {
  return simulateAndRender(program, seconds, rateHz, speakerBit).pcm;
}

export function encodeWav(rateHz, int16Samples) {
  const count = int16Samples.length;
  const dataBytes = count * 2;
  const totalBytes = 44 + dataBytes;
  const buf = new ArrayBuffer(totalBytes);
  const view = new DataView(buf);
  const bytes = new Uint8Array(buf);

  const writeStr = (offset, s) => {
    for (let i = 0; i < s.length; i++) bytes[offset + i] = s.charCodeAt(i);
  };

  writeStr(0, "RIFF");
  view.setUint32(4, 36 + dataBytes, true);
  writeStr(8, "WAVE");
  writeStr(12, "fmt ");
  view.setUint32(16, 16, true);
  view.setUint16(20, 1, true);
  view.setUint16(22, 1, true);
  view.setUint32(24, rateHz, true);
  view.setUint32(28, rateHz * 2, true);
  view.setUint16(32, 2, true);
  view.setUint16(34, 16, true);
  writeStr(36, "data");
  view.setUint32(40, dataBytes, true);

  let pos = 44;
  for (let i = 0; i < count; i++, pos += 2) {
    view.setInt16(pos, int16Samples[i], true);
  }
  return bytes;
}
