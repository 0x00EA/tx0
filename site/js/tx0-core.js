// Pure 1956 MIT TX-0 core and 1958 Building 26 6 us timing model.
// Mirrored from src/TX0/Word.hs, src/TX0/Machine.hs, TX0/Text.hs, and TX0/Timeline.hs.

export const WORD_BITS = 18;
export const ADDR_BITS = 16;
export const MASK18 = 0o777777;
export const MASK16 = 0o177777;
export const SPEAKER_BIT = 14;
export const CYCLE_MICROS = 6;
export const STEP_MICROS = 12;
export const PULSES_PER_CYCLE = 8;
export const PULSES_PER_STEP = 16;
export const TIMELINE_FPS = 60;

export function fromBits(n) {
  return (n >>> 0) & MASK18;
}

export function addressOf(w) {
  return w & MASK16;
}

export function nextAddr(addr) {
  return (addr + 1) & MASK16;
}

export function bitAt(bitIx, w) {
  return ((w >>> (17 - bitIx)) & 1) === 1;
}

export function isNegative(w) {
  return (w & 0o400000) !== 0;
}

export function formatSignedOnesComp(w) {
  if (w === 0) return "+0";
  if (w === MASK18) return "-0";
  return isNegative(w) ? "-" + ((~w) & MASK18) : "+" + w;
}

export function toOct6(n) {
  return (n >>> 0).toString(8).padStart(6, "0");
}

export function toBin2(n) {
  return (n >>> 0).toString(2).padStart(2, "0");
}

export function pad18(ac, mbr) {
  return (ac ^ mbr) & MASK18;
}

// Ring carry walk matching TX0.Word.cry (6M-4789-1).
export function cry18(ac, mbr) {
  let carryIn = false;
  let carries = 0;
  for (let pass = 0; pass < 2; pass++) {
    carries = 0;
    for (let place = 0; place < WORD_BITS; place++) {
      const acBit = (ac >>> place) & 1;
      const mbrBit = (mbr >>> place) & 1;
      const carryOut = (acBit === 0 && mbrBit === 1) || (acBit === 1 && carryIn);
      if (carryIn) carries |= 1 << place;
      carryIn = carryOut;
    }
  }
  return (ac ^ carries) & MASK18;
}

export function add18(ac, mbr) {
  return cry18(pad18(ac, mbr), mbr);
}

export function complementW(w) {
  return (~w) & MASK18;
}

export function clearLeft(w) {
  return w & 0o000777;
}

export function clearRight(w) {
  return w & 0o777000;
}

export function clearPen(w) {
  return w & 0o177777;
}

export function shiftRight(w) {
  return ((w >>> 1) | (w & 0o400000)) & MASK18;
}

export function cycleRight(w) {
  return ((w >>> 1) | ((w & 1) << 17)) & MASK18;
}

export function stepAtFrame(f) {
  return Math.floor((f * 1000000) / (TIMELINE_FPS * STEP_MICROS));
}

export function parseProgram(text) {
  const image = new Map();
  const origMem = new Uint32Array(65536);
  const lines = text.split(/\r?\n/);
  const rowRe = /^\s*([0-7]{1,6})\s+([0-7]{1,6})(?:\s*(#.*))?$/;
  const startRe = /^\s*start\s+([0-7]{1,6})\s*(?:#.*)?$/;
  let start = null;
  let wordsCount = 0;

  for (let i = 0; i < lines.length; i++) {
    const raw = lines[i];
    const trimmed = raw.trim();
    if (!trimmed || trimmed.startsWith("#")) continue;
    const sm = startRe.exec(raw);
    if (sm) {
      const a = parseInt(sm[1], 8);
      if (a <= MASK16 && start === null) start = a;
      continue;
    }
    const rm = rowRe.exec(raw);
    if (rm) {
      const addr = parseInt(rm[1], 8);
      const word = parseInt(rm[2], 8);
      if (addr <= MASK16 && word <= MASK18 && !image.has(addr)) {
        image.set(addr, word);
        origMem[addr] = word;
        wordsCount++;
      }
    }
  }

  return {
    start: start === null ? 0 : start,
    image,
    origMem,
    wordsCount
  };
}

export function decodeInstr(word) {
  const w = (word >>> 0) & MASK18;
  const op = w >>> 16;
  const addr = w & MASK16;

  if (op === 0) {
    return {
      op,
      opName: "sto",
      addr,
      hasTarget: true,
      mnemonic: "sto " + toOct6(addr),
      isHalt: false,
      isIos: false,
      pulses: [{ pulse: "0.1-1.8", text: "sto " + toOct6(addr) + " -> mem[" + toOct6(addr) + "] = AC" }]
    };
  }
  if (op === 1) {
    return {
      op,
      opName: "add",
      addr,
      hasTarget: true,
      mnemonic: "add " + toOct6(addr),
      isHalt: false,
      isIos: false,
      pulses: [
        { pulse: "0.1-1.4", text: "hold AC" },
        { pulse: "1.5-1.6", text: "pad mem[" + toOct6(addr) + "]" },
        { pulse: "1.7-1.8", text: "cry" }
      ]
    };
  }
  if (op === 2) {
    return {
      op,
      opName: "trn",
      addr,
      hasTarget: true,
      mnemonic: "trn " + toOct6(addr),
      isHalt: false,
      isIos: false,
      pulses: [{ pulse: "0.1-1.8", text: "if AC<0 -> PC=" + toOct6(addr) }]
    };
  }

  const cll = (w & 0o100000) !== 0;
  const clr = (w & 0o040000) !== 0;
  const pen = (w & 0o104) === 0o100;
  const tac = (w & 0o104) === 0o004;
  const sel = w & 0o3;
  const com = (w & 0o000040) !== 0;
  const sh = w & 0o600;
  const pad = (w & 0o000020) !== 0;
  const cry = (w & 0o000010) !== 0;
  const hlt = (w & 0o030000) === 0o030000;
  const ios = !hlt && (w & 0o030000) === 0o020000;

  const pulses = [];
  if (cll && clr) pulses.push({ pulse: "0.8", text: "cll+clr" });
  else if (cll) pulses.push({ pulse: "0.8", text: "cll" });
  else if (clr) pulses.push({ pulse: "0.8", text: "clr" });

  if (pen) pulses.push({ pulse: "1.1", text: "pen" });
  else if (tac) pulses.push({ pulse: "1.1", text: "tac" });

  const at12 = [];
  if (sel === 1) at12.push("amb");
  else if (sel === 2) at12.push("lmb");
  else if (sel === 3) at12.push("tbr");
  if (com) at12.push("com");
  if (at12.length) pulses.push({ pulse: "1.2", text: at12.join(" ") });

  if (sh === 0o200) pulses.push({ pulse: "1.3-1.4", text: "mlr" });
  else if (sh === 0o400) pulses.push({ pulse: "1.3-1.4", text: "shr" });
  else if (sh === 0o600) pulses.push({ pulse: "1.3-1.4", text: "cyr" });

  if (pad) pulses.push({ pulse: "1.5", text: "pad" });
  if (cry) pulses.push({ pulse: "1.7", text: "cry" });

  if (hlt) {
    pulses.push({ pulse: "1.8", text: "hlt" });
  } else if (ios) {
    const sub = (w >>> 9) & 7;
    pulses.push({ pulse: "1.8", text: "ios(io " + sub + ")" });
  }

  // Mnemonic assembly preserving combined micro-ops honestly.
  const parts = [];
  const clcClean = cll && clr && com && !pen && !tac && sel === 0;
  if (clcClean) {
    parts.push("clc");
  } else if (cll && clr) {
    parts.push("cla");
  } else {
    if (cll) parts.push("cll");
    if (clr) parts.push("clr");
  }
  if (pen) parts.push("pen");
  else if (tac) parts.push("tac");

  // cyl aliases amb+pad+cry only when com and right-shifts do not alter AC between 1.2 and 1.5.
  const cyl = sel === 1 && !com && (sh === 0 || sh === 0o200) && pad && cry;
  if (!cyl) {
    if (sel === 1) parts.push("amb");
    else if (sel === 2) parts.push("lmb");
    else if (sel === 3) parts.push("tbr");
  }
  if (!clcClean && com) parts.push("com");

  if (sh === 0o200) parts.push("mlr");
  else if (sh === 0o400) parts.push("shr");
  else if (sh === 0o600) parts.push("cyr");

  if (cyl) {
    parts.push("cyl");
  } else {
    if (pad) parts.push("pad");
    if (cry) parts.push("cry");
  }

  if (ios) parts.push("ios");
  if (hlt) parts.push("hlt");

  if (!pulses.length) {
    pulses.push({ pulse: "0.1-1.8", text: "nop" });
  }

  return {
    op,
    opName: "opr",
    addr,
    hasTarget: false,
    mnemonic: parts.length ? parts.join(" ") : "nop",
    isHalt: hlt,
    isIos: ios,
    pulses
  };
}

// Low-allocation TX-0 step matching TX0.Machine.step exactly.
// st = { pc, ac, mbr, lr, halted }
// pCounts and pWords are preallocated length-7 Int32Array/Uint32Array.
// Returns { curPc, opWord, runLen, wroteAddr, wroteVal, halted }.
export function stepInto(st, mem, pCounts, pWords, outMeta) {
  const curPc = st.pc;
  const word = mem[curPc];
  const old = st.ac;
  const op = word >>> 16;
  const y = word & MASK16;
  const npc = (curPc + 1) & MASK16;

  outMeta.curPc = curPc;
  outMeta.opWord = word;
  outMeta.wroteAddr = -1;
  outMeta.wroteVal = 0;

  if (op === 0) {
    mem[y] = old;
    st.pc = npc;
    st.mbr = old;
    st.halted = false;
    pCounts[0] = 16;
    pWords[0] = old;
    outMeta.runLen = 1;
    outMeta.halted = false;
    outMeta.wroteAddr = y;
    outMeta.wroteVal = old;
    return outMeta;
  }

  if (op === 1) {
    const operand = mem[y];
    const partial = (old ^ operand) & MASK18;
    const summed = cry18(partial, operand);
    st.pc = npc;
    st.ac = summed;
    st.mbr = operand;
    st.halted = false;
    pCounts[0] = 12;
    pWords[0] = old;
    pCounts[1] = 2;
    pWords[1] = partial;
    pCounts[2] = 2;
    pWords[2] = summed;
    outMeta.runLen = 3;
    outMeta.halted = false;
    return outMeta;
  }

  if (op === 2) {
    st.pc = (old & 0o400000) !== 0 ? y : npc;
    st.mbr = word;
    st.halted = false;
    pCounts[0] = 16;
    pWords[0] = old;
    outMeta.runLen = 1;
    outMeta.halted = false;
    return outMeta;
  }

  // Operate order: exact pulse order from TX0.Machine.operate
  let cleared = old;
  if ((word & 0o040000) !== 0) cleared &= 0o777000;
  if ((word & 0o100000) !== 0) cleared &= 0o000777;

  const penned = (word & 0o104) === 0o100 ? cleared & 0o177777 : cleared;

  const sel = word & 0o3;
  let buffer = word;
  if (sel === 1) buffer = penned;
  else if (sel === 2) buffer = st.lr;
  else if (sel === 3) buffer = 0;

  const complemented = (word & 0o000040) !== 0 ? (~penned) & MASK18 : penned;

  const sh = word & 0o600;
  let shifted = complemented;
  let live = st.lr;
  if (sh === 0o200) {
    live = buffer;
  } else if (sh === 0o400) {
    shifted = ((complemented >>> 1) | (complemented & 0o400000)) & MASK18;
  } else if (sh === 0o600) {
    shifted = ((complemented >>> 1) | ((complemented & 1) << 17)) & MASK18;
  }

  const padded = (word & 0o000020) !== 0 ? (shifted ^ buffer) & MASK18 : shifted;
  const carried = (word & 0o000010) !== 0 ? cry18(padded, buffer) : padded;
  const halts = (word & 0o030000) === 0o030000;

  st.pc = halts ? curPc : npc;
  st.ac = carried;
  st.mbr = buffer;
  st.lr = live;
  st.halted = halts;

  pCounts[0] = 7; pWords[0] = old;
  pCounts[1] = 1; pWords[1] = cleared;
  pCounts[2] = 1; pWords[2] = penned;
  pCounts[3] = 1; pWords[3] = complemented;
  pCounts[4] = 2; pWords[4] = shifted;
  pCounts[5] = 2; pWords[5] = padded;
  pCounts[6] = 2; pWords[6] = carried;
  outMeta.runLen = 7;
  outMeta.halted = halts;
  return outMeta;
}

function applyModDiff(program, mods, addr, val) {
  if (addr < 0 || !program.image.has(addr)) return;
  if (val === program.origMem[addr]) mods.delete(addr);
  else mods.set(addr, val);
}

// Run simulation up to `seconds * 60` frames in one fast pass, building
// compact frame keyframes and optionally streaming pulses into pulseSink.
export function simulateProgram(program, seconds, speakerBit = SPEAKER_BIT, pulseSink = null) {
  const totalFrames = seconds * TIMELINE_FPS;
  const mem = new Uint32Array(program.origMem);
  const st = { pc: program.start, ac: 0, mbr: 0, lr: 0, halted: false };
  const mods = new Map();
  const executedAddrs = new Set();

  const pCounts = new Int32Array(7);
  const pWords = new Uint32Array(7);
  const meta = { curPc: 0, opWord: 0, runLen: 0, wroteAddr: -1, wroteVal: 0, halted: false };
  const bitMask = 1 << (17 - speakerBit);

  const frames = new Array(totalFrames);
  let currentModsArr = [];
  let totalSteps = 0;
  let haltStep = null;

  for (let f = 0; f < totalFrames; f++) {
    const startStep = totalSteps;
    const startRegs = { pc: st.pc, ac: st.ac, mbr: st.mbr, lr: st.lr, halted: st.halted };
    const startMods = currentModsArr;

    if (st.halted) {
      frames[f] = {
        index: f,
        startStep,
        endStep: totalSteps,
        stepsRun: 0,
        startRegs,
        endRegs: startRegs,
        startMods,
        endMods: startMods,
        hits: [],
        b14Pulses: 0,
        totalPulses: 0,
        halted: true
      };
      continue;
    }

    const budget = stepAtFrame(f + 1) - stepAtFrame(f);
    const hitsMap = new Map();
    let b14Pulses = 0;
    let stepsRun = 0;

    for (let k = 0; k < budget; k++) {
      stepInto(st, mem, pCounts, pWords, meta);
      totalSteps++;
      stepsRun++;
      executedAddrs.add(meta.curPc);
      hitsMap.set(meta.curPc, (hitsMap.get(meta.curPc) || 0) + 1);

      for (let i = 0; i < meta.runLen; i++) {
        const p = pCounts[i];
        const b = (pWords[i] & bitMask) !== 0;
        if (b) b14Pulses += p;
        if (pulseSink) pulseSink.pushRun(p, b);
      }

      applyModDiff(program, mods, meta.wroteAddr, meta.wroteVal);

      if (meta.halted) {
        if (haltStep === null) haltStep = totalSteps;
        break;
      }
    }

    const endRegs = { pc: st.pc, ac: st.ac, mbr: st.mbr, lr: st.lr, halted: st.halted };
    currentModsArr = Array.from(mods.entries()).sort((a, b) => a[0] - b[0]);
    frames[f] = {
      index: f,
      startStep,
      endStep: totalSteps,
      stepsRun,
      startRegs,
      endRegs,
      startMods,
      endMods: currentModsArr,
      hits: Array.from(hitsMap.entries()).sort((a, b) => a[0] - b[0]),
      b14Pulses,
      totalPulses: stepsRun * PULSES_PER_STEP,
      halted: st.halted
    };
  }

  if (pulseSink) {
    pulseSink.finishTail(st, mem, pCounts, pWords, meta, bitMask);
  }

  return {
    fps: TIMELINE_FPS,
    seconds,
    stepMicros: STEP_MICROS,
    totalSteps,
    haltStep,
    executedAddrs,
    frames
  };
}

// Reconstruct exact register, memory, and tapped-bit transition state at any
// step cursor `targetStep` (0 .. totalSteps). Stepping from the enclosing frame's
// start keyframe is exact and takes < 0.05 ms.
export function stateAtStep(program, sim, targetStep, speakerBit = SPEAKER_BIT) {
  const maxStep = sim.totalSteps;
  const clamped = Math.max(0, Math.min(maxStep, targetStep | 0));

  if (clamped === 0) {
    return {
      stepNum: 0,
      frameIdx: 0,
      justRan: null,
      regs: { pc: program.start, ac: 0, mbr: 0, lr: 0, halted: false },
      mods: new Map(),
      bitFlipped: false,
      tappedBitDuty: 0
    };
  }

  // Binary search for frame containing clamped step: frame.startStep < clamped <= frame.endStep
  let lo = 0;
  let hi = sim.frames.length - 1;
  while (lo < hi) {
    const mid = (lo + hi + 1) >>> 1;
    if (sim.frames[mid].startStep < clamped) {
      lo = mid;
    } else {
      hi = mid - 1;
    }
  }
  const frame = sim.frames[lo];

  const mem = new Uint32Array(program.origMem);
  const mods = new Map();
  for (let i = 0; i < frame.startMods.length; i++) {
    const [a, v] = frame.startMods[i];
    mem[a] = v;
    mods.set(a, v);
  }

  const st = { ...frame.startRegs };
  const pCounts = new Int32Array(7);
  const pWords = new Uint32Array(7);
  const meta = { curPc: 0, opWord: 0, runLen: 0, wroteAddr: -1, wroteVal: 0, halted: false };

  const count = Math.min(frame.stepsRun, clamped - frame.startStep);
  let prevAc = st.ac;
  let lastMeta = null;

  for (let k = 0; k < count; k++) {
    prevAc = st.ac;
    stepInto(st, mem, pCounts, pWords, meta);
    applyModDiff(program, mods, meta.wroteAddr, meta.wroteVal);
    lastMeta = { curPc: meta.curPc, opWord: meta.opWord, halted: meta.halted };
  }

  let flipped = false;
  let onPulses = 0;
  if (lastMeta) {
    let prevBit = bitAt(speakerBit, prevAc);
    for (let i = 0; i < meta.runLen; i++) {
      const b = bitAt(speakerBit, pWords[i]);
      if (b !== prevBit) flipped = true;
      if (b) onPulses += pCounts[i];
      prevBit = b;
    }
  }

  return {
    stepNum: frame.startStep + count,
    frameIdx: lo,
    justRan: lastMeta,
    regs: st,
    mods,
    bitFlipped: flipped,
    tappedBitDuty: Math.round((onPulses * 100) / PULSES_PER_STEP)
  };
}
