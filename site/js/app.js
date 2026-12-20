import {
  SPEAKER_BIT,
  TIMELINE_FPS,
  bitAt,
  decodeInstr,
  formatSignedOnesComp,
  parseProgram,
  stateAtStep,
  toBin2,
  toOct6
} from "./tx0-core.js";
import { DEFAULT_RATE_HZ, encodeWav, simulateAndRender } from "./tx0-audio.js";
import { createScope, drawScrubSparkline } from "./scope.js";

(() => {
  const OP_NAMES = ["STO", "ADD", "TRN", "OPR"];

  const els = {
    trackList: document.getElementById("track-list"),
    totalWords: document.getElementById("total-words"),
    trackSelect: document.getElementById("track-select"),
    bezel: document.getElementById("scope-bezel"),
    bgCanvas: document.getElementById("scope-bg"),
    traceCanvas: document.getElementById("scope-trace"),
    hudBitPill: document.getElementById("hud-bit-pill"),
    bitRuler: document.getElementById("bit-ruler"),
    regRows: document.getElementById("reg-rows"),
    statePill: document.getElementById("state-pill"),
    irStat: document.getElementById("ir-stat"),
    stepCount: document.getElementById("step-count"),
    dutyStat: document.getElementById("duty-stat"),
    pcMnemonic: document.getElementById("pc-mnemonic"),
    scrubTrack: document.getElementById("scrub-track"),
    scrubCanvas: document.getElementById("scrub-canvas"),
    timeReadout: document.getElementById("time-readout"),
    muteBtn: document.getElementById("mute-btn"),
    bitResetBtn: document.getElementById("bit-reset-btn"),
    prevBtn: document.getElementById("prev-btn"),
    playBtn: document.getElementById("play-btn"),
    nextBtn: document.getElementById("next-btn"),
    speedBtns: Array.from(document.querySelectorAll(".btn-speed")),
    stepBackBtn: document.getElementById("step-back-btn"),
    stepFwdBtn: document.getElementById("step-fwd-btn"),
    autoStepBtn: document.getElementById("autostep-btn"),
    clickToggleBtn: document.getElementById("click-toggle-btn"),
    stepBadge: document.getElementById("step-badge"),
    downloadLink: document.getElementById("download-link"),
    trackIndex: document.getElementById("track-index"),
    trackTitle: document.getElementById("track-title"),
    trackWordsBadge: document.getElementById("track-words-badge"),
    trackWork: document.getElementById("track-work"),
    trackSound: document.getElementById("track-sound"),
    spotlightRow: document.getElementById("spotlight-row"),
    spotlightNote: document.getElementById("spotlight-note"),
    sourceFilename: document.getElementById("source-filename"),
    resetCoreBtn: document.getElementById("reset-core-btn"),
    followToggle: document.getElementById("follow-toggle"),
    copyBtn: document.getElementById("copy-btn"),
    asmView: document.getElementById("asm-view"),
    asmInspector: document.getElementById("asm-inspector"),
    guideBtn: document.getElementById("guide-btn"),
    guideDialog: document.getElementById("guide-dialog"),
    guideCloseBtn: document.getElementById("guide-close-btn")
  };

  const scope = createScope(els.bezel, els.bgCanvas, els.traceCanvas);
  const reducedMotion = window.matchMedia("(prefers-reduced-motion: reduce)");
  const sourceCache = new Map();

  let tracks = [];
  let currentIndex = 0;
  let currentSourceText = "";
  let baseProgram = null;
  let activeProgram = null;
  let currentSim = null;
  let currentPcm = null;
  let currentAudioBuffer = null;

  let tappedBit = SPEAKER_BIT;
  let userEdits = new Map(); // addr -> modified word
  let playbackRate = 1;
  let muted = false;
  let followEnabled = true;
  let stepClicksEnabled = true;

  // Explicit state machine: "idle" | "playing" | "step" | "autostep"
  let mode = "idle";
  let playOffsetSec = 0;
  let playStartCtxTime = 0;
  let stepCursor = 0;
  let curFrameIdx = 0;

  let asmRowsByAddr = new Map();
  let activeHitRows = [];
  let activeModRows = [];
  let activePcRow = null;
  let activeRanRow = null;
  let activeTargetRow = null;
  let activeSpotlightRow = null;
  let inspectedAddr = null;
  let lastRenderedPc = null;
  let openEditor = null;

  let audioCtx = null;
  let masterGain = null;
  let analyser = null;
  let waveBuf = null;
  let useFloatBuf = false;
  let activeSource = null;

  let rafId = 0;
  let autoStepTimer = 0;
  let copyTimer = 0;
  let activeAbort = null;
  let fetchSeq = 0;
  let downloadBlobUrl = null;
  let noiseClickBuf = null;

  const regWidgets = new Map();
  let rulerEls = [];

  function padTwo(n) {
    return n < 10 ? "0" + n : String(n);
  }

  function formatSec(s) {
    return s.toFixed(1) + "s";
  }

  function setInspectorMessage(prefix, body) {
    const pre = document.createElement("span");
    pre.className = "insp-prefix";
    pre.textContent = prefix;
    const sep = document.createElement("span");
    sep.className = "insp-sep";
    sep.setAttribute("aria-hidden", "true");
    sep.textContent = " \u00B7 ";
    const msg = document.createElement("span");
    msg.className = "insp-body";
    msg.textContent = body;
    els.asmInspector.replaceChildren(pre, sep, msg);
  }

  function cloneEditedProgram(prog, edits) {
    const image = new Map(prog.image);
    const origMem = new Uint32Array(prog.origMem);
    edits.forEach((word, addr) => {
      image.set(addr, word);
      origMem[addr] = word;
    });
    return {
      start: prog.start,
      image,
      origMem,
      wordsCount: image.size
    };
  }

  // Build crisp 0..17 bit ruler aligned pixel-for-pixel above AC/IR-PC/MBR/LR triples
  function buildBitRuler() {
    const row = document.createElement("div");
    row.className = "reg-row reg-ruler-row";

    const label = document.createElement("span");
    label.className = "ruler-label";
    label.textContent = "BIT";

    const grid = document.createElement("div");
    grid.className = "reg-lamps";

    rulerEls = new Array(18);
    for (let g = 0; g < 6; g++) {
      const tri = document.createElement("span");
      tri.className = "reg-triple";
      for (let b = 0; b < 3; b++) {
        const bit = g * 3 + b;
        const cell = document.createElement("span");
        cell.className = "ruler-cell";
        rulerEls[bit] = cell;
        tri.append(cell);
      }
      grid.append(tri);
    }

    const octHint = document.createElement("span");
    octHint.className = "ruler-oct";
    octHint.textContent = "OCTAL";

    row.append(label, grid, octHint);
    els.bitRuler.replaceChildren(row);
    refreshBitRuler();
  }

  function refreshBitRuler() {
    if (!rulerEls.length) return;
    const baseMarks = [0, 6, 12, 17];
    for (let bit = 0; bit < 18; bit++) {
      const cell = rulerEls[bit];
      cell.classList.remove("is-active");
      if (bit === tappedBit) {
        cell.textContent = String(bit);
        cell.classList.add("is-active");
      } else if (baseMarks.includes(bit) && Math.abs(bit - tappedBit) > 1) {
        cell.textContent = String(bit);
      } else {
        cell.textContent = "";
      }
    }
  }

  function buildRegisterBank() {
    const defs = [
      { key: "ac", name: "AC", interactive: true },
      { key: "pc", name: "IR·PC", splitIrPc: true },
      { key: "mbr", name: "MBR" },
      { key: "lr", name: "LR" }
    ];
    const frag = document.createDocumentFragment();
    defs.forEach((def) => {
      const row = document.createElement("div");
      row.className = "reg-row";

      const nameEl = document.createElement("span");
      nameEl.className = "reg-name";
      nameEl.textContent = def.name;

      const lampsWrap = document.createElement("div");
      lampsWrap.className = "reg-lamps";

      const lampEls = new Array(18);
      for (let g = 0; g < 6; g++) {
        const tri = document.createElement("span");
        tri.className = "reg-triple";
        for (let b = 0; b < 3; b++) {
          const bit = g * 3 + b;
          const lamp = document.createElement(def.interactive ? "button" : "span");
          lamp.className = "lamp";
          if (def.interactive) {
            lamp.type = "button";
            lamp.classList.add("lamp-btn");
            lamp.dataset.bit = String(bit);
            lamp.setAttribute("aria-pressed", bit === tappedBit ? "true" : "false");
            lamp.title = bit === 0
              ? "AC bit 0 (sign) — click to tap loudspeaker"
              : bit === 17
                ? "AC bit 17 (LSB) — click to tap loudspeaker"
                : "AC bit " + bit + (bit === SPEAKER_BIT ? " (loudspeaker)" : "") + " — click to tap";
            lamp.addEventListener("click", () => selectTappedBit(bit));
          } else if (def.splitIrPc && bit < 2) {
            lamp.classList.add("is-ir");
            lamp.title = "IR bit " + bit + " (2-bit opcode)";
          } else {
            lamp.title = (def.splitIrPc ? "PC bit " : def.name + " bit ") + bit;
          }
          if (def.interactive && bit === tappedBit) {
            lamp.classList.add("is-spk");
          }
          lampEls[bit] = lamp;
          tri.append(lamp);
        }
        lampsWrap.append(tri);
      }

      const octalEl = document.createElement("span");
      octalEl.className = "reg-octal";
      octalEl.textContent = "000000";

      row.append(nameEl, lampsWrap, octalEl);
      frag.append(row);
      regWidgets.set(def.key, {
        lamps: lampEls,
        octalEl,
        lastVal: -1,
        splitIrPc: Boolean(def.splitIrPc),
        interactive: Boolean(def.interactive)
      });
    });
    els.regRows.replaceChildren(frag);
  }

  function updateRegister(key, val, irOp = 0) {
    const w = regWidgets.get(key);
    if (!w) return;
    const masked = w.splitIrPc
      ? (((irOp & 0x3) << 16) | (val & 0xffff)) >>> 0
      : (val >>> 0) & 0x3ffff;
    if (w.lastVal === masked) return;
    w.lastVal = masked;
    w.octalEl.textContent = toOct6(w.splitIrPc ? val & 0xffff : masked);
    for (let bit = 0; bit < 18; bit++) {
      const on = ((masked >>> (17 - bit)) & 1) === 1;
      w.lamps[bit].classList.toggle("is-on", on);
    }
  }

  function refreshTappedBitChrome() {
    const acW = regWidgets.get("ac");
    if (acW) {
      for (let bit = 0; bit < 18; bit++) {
        const isSpk = bit === tappedBit;
        acW.lamps[bit].classList.toggle("is-spk", isSpk);
        acW.lamps[bit].setAttribute("aria-pressed", isSpk ? "true" : "false");
      }
    }
    els.hudBitPill.textContent = "BENCH SCOPE \u00B7 AC BIT " + tappedBit;
    const customBit = tappedBit !== SPEAKER_BIT;
    els.bitResetBtn.hidden = !customBit;
    refreshBitRuler();
  }

  function ensureAudioContext() {
    if (!audioCtx) {
      const Ctx = window.AudioContext || window.webkitAudioContext;
      if (!Ctx) return null;
      audioCtx = new Ctx();
      masterGain = audioCtx.createGain();
      masterGain.gain.value = muted ? 0 : 1;
      analyser = audioCtx.createAnalyser();
      analyser.fftSize = 2048;
      analyser.smoothingTimeConstant = 0.35;
      masterGain.connect(analyser);
      analyser.connect(audioCtx.destination);

      if (typeof analyser.getFloatTimeDomainData === "function") {
        waveBuf = new Float32Array(analyser.fftSize);
        useFloatBuf = true;
      } else {
        waveBuf = new Uint8Array(analyser.fftSize);
        useFloatBuf = false;
      }

      // 3 ms filtered impulse for tactile relay/cone step clicks
      const clickLen = Math.max(64, Math.round(audioCtx.sampleRate * 0.003));
      noiseClickBuf = audioCtx.createBuffer(1, clickLen, audioCtx.sampleRate);
      const ch = noiseClickBuf.getChannelData(0);
      for (let i = 0; i < clickLen; i++) {
        const env = Math.exp((-5 * i) / clickLen);
        ch[i] = env * Math.sin((i / clickLen) * Math.PI * 2.5);
      }
    }
    if (audioCtx.state === "suspended") {
      audioCtx.resume().catch(() => {});
    }
    return audioCtx;
  }

  function playStepClick() {
    if (!stepClicksEnabled || muted) return;
    const ctx = ensureAudioContext();
    if (!ctx || !noiseClickBuf || !masterGain) return;
    try {
      const src = ctx.createBufferSource();
      const g = ctx.createGain();
      src.buffer = noiseClickBuf;
      g.gain.value = 0.22;
      src.connect(g);
      g.connect(masterGain);
      src.start();
    } catch (_) {}
  }

  function buildAudioBuffer(pcm) {
    const ctx = ensureAudioContext();
    if (!ctx || !pcm) return null;
    const buf = ctx.createBuffer(1, pcm.floatSamples.length, pcm.rateHz);
    buf.getChannelData(0).set(pcm.floatSamples);
    return buf;
  }

  function currentTrack() {
    return tracks[currentIndex] || null;
  }

  function totalTrackSeconds() {
    const t = currentTrack();
    return t ? t.seconds : 5;
  }

  function liveAudioPositionSec() {
    const dur = totalTrackSeconds();
    if (mode !== "playing" || !audioCtx) {
      return Math.max(0, Math.min(dur, playOffsetSec));
    }
    const elapsed = (audioCtx.currentTime - playStartCtxTime) * playbackRate;
    return Math.max(0, Math.min(dur, playOffsetSec + elapsed));
  }

  function stopAudioSource(preserveOffset) {
    if (preserveOffset) {
      playOffsetSec = liveAudioPositionSec();
    }
    if (activeSource) {
      try {
        activeSource.onended = null;
        activeSource.stop();
        activeSource.disconnect();
      } catch (_) {}
      activeSource = null;
    }
  }

  function stopRafLoop() {
    if (rafId !== 0) {
      cancelAnimationFrame(rafId);
      rafId = 0;
    }
    scope.drawBaseline();
  }

  function stopAutoStep() {
    if (autoStepTimer !== 0) {
      clearInterval(autoStepTimer);
      autoStepTimer = 0;
    }
    if (mode === "autostep") mode = "step";
    els.autoStepBtn.setAttribute("aria-pressed", "false");
  }

  function syncPlayButtons() {
    const isPlaying = mode === "playing";
    els.playBtn.textContent = isPlaying ? "Pause" : "Play";
    els.playBtn.setAttribute("data-playing", isPlaying ? "true" : "false");
    els.autoStepBtn.setAttribute("aria-pressed", mode === "autostep" ? "true" : "false");
  }

  function updateDownloadLink() {
    const t = currentTrack();
    if (!t) return;
    if (downloadBlobUrl) {
      URL.revokeObjectURL(downloadBlobUrl);
      downloadBlobUrl = null;
    }
    const customized = tappedBit !== SPEAKER_BIT || userEdits.size > 0;
    if (!customized) {
      els.downloadLink.href = "./audio/" + t.id + ".wav";
      els.downloadLink.download = t.id + ".wav";
      els.downloadLink.textContent = "WAV";
      return;
    }
    if (currentPcm) {
      const wavBytes = encodeWav(currentPcm.rateHz, currentPcm.int16Samples);
      downloadBlobUrl = URL.createObjectURL(new Blob([wavBytes], { type: "audio/wav" }));
      els.downloadLink.href = downloadBlobUrl;
      els.downloadLink.download = t.id + "-bit" + tappedBit + (userEdits.size ? "-mod" : "") + ".wav";
      els.downloadLink.textContent = "WAV*";
    }
  }

  function updateScrubBar(sec) {
    const dur = totalTrackSeconds();
    const frac = dur > 0 ? Math.max(0, Math.min(1, sec / dur)) : 0;
    const pct = Math.round(frac * 100);
    els.scrubTrack.setAttribute("aria-valuenow", String(pct));
    els.scrubTrack.setAttribute("aria-valuetext", formatSec(sec) + " of " + formatSec(dur));
    els.timeReadout.textContent = formatSec(sec) + " / " + formatSec(dur);

    const haltFrac = currentSim && currentSim.haltStep !== null
      ? Math.min(1, (currentSim.haltStep * 12) / (dur * 1000000))
      : null;
    drawScrubSparkline(
      els.scrubTrack,
      els.scrubCanvas,
      currentPcm ? currentPcm.sparkline : null,
      frac,
      haltFrac
    );
  }

  function clearAsmHighlights() {
    for (let i = 0; i < activeHitRows.length; i++) {
      const r = activeHitRows[i];
      r.rowEl.classList.remove("has-heat");
      r.rowEl.style.removeProperty("--heat");
      r.rowEl.style.removeProperty("--bar");
      r.hitsEl.textContent = "";
    }
    activeHitRows = [];

    for (let i = 0; i < activeModRows.length; i++) {
      const r = activeModRows[i];
      r.wordBtn.classList.remove("is-mod");
      r.wordBtn.textContent = toOct6(r.baseWord);
    }
    activeModRows = [];

    if (activePcRow) {
      activePcRow.rowEl.classList.remove("is-pc");
      activePcRow.ptrEl.textContent = "";
      activePcRow = null;
    }
    if (activeRanRow) {
      activeRanRow.rowEl.classList.remove("is-ran");
      activeRanRow = null;
    }
  }

  function setTargetRow(addr) {
    if (activeTargetRow) {
      activeTargetRow.rowEl.classList.remove("is-target");
      activeTargetRow = null;
    }
    if (addr === null || addr === undefined) return;
    const row = asmRowsByAddr.get(addr);
    if (row) {
      row.rowEl.classList.add("is-target");
      activeTargetRow = row;
    }
  }

  function updateInspectorForRow(row, liveWordOverride = null) {
    if (!row) return;
    const word = liveWordOverride !== null
      ? liveWordOverride
      : (activeModRows.includes(row) ? parseInt(row.wordBtn.textContent, 8) : row.baseWord);
    const decoded = decodeInstr(word);
    const isCode = currentSim ? currentSim.executedAddrs.has(row.addr) : true;
    const modNote = word !== row.origFileWord
      ? " [was " + toOct6(row.origFileWord) + "]"
      : "";

    if (isCode) {
      const pulseStr = decoded.pulses.map((p) => p.pulse + " " + p.text).join(" \u2192 ");
      setInspectorMessage(
        toOct6(row.addr) + " \u00B7 " + toOct6(word) + " (" + decoded.mnemonic + ")",
        pulseStr + " \u00B7 12 \u00B5s" + modNote
      );
      setTargetRow(decoded.hasTarget ? decoded.addr : null);
    } else {
      const bState = bitAt(tappedBit, word) ? "1" : "0";
      setInspectorMessage(
        toOct6(row.addr) + " \u00B7 " + toOct6(word) + " (data)",
        "signed " + formatSignedOnesComp(word) + " \u00B7 bit" + tappedBit + "=" + bState + modNote + " \u00B7 click word to edit"
      );
      setTargetRow(null);
    }
  }

  function inspectDefaultPc(pcAddr, memWord, ranInfo) {
    if (inspectedAddr !== null) {
      const r = asmRowsByAddr.get(inspectedAddr);
      if (r) {
        updateInspectorForRow(r);
        return;
      }
    }
    const d = decodeInstr(memWord);
    const pulseStr = d.pulses.map((p) => p.pulse + " " + p.text).join(" \u2192 ");
    if (ranInfo) {
      const rd = decodeInstr(ranInfo.opWord);
      setInspectorMessage(
        "RAN " + toOct6(ranInfo.curPc) + " (" + rd.mnemonic + ")",
        "Next " + toOct6(pcAddr) + ": " + d.mnemonic + " (" + pulseStr + ")"
      );
    } else {
      setInspectorMessage(
        "PC " + toOct6(pcAddr) + " \u00B7 " + toOct6(memWord) + " (" + d.mnemonic + ")",
        pulseStr + " \u00B7 12 \u00B5s"
      );
    }
    setTargetRow(null);
  }

  function scrollPcIntoView(pcRow, resetScrollTop) {
    if (!pcRow) return;
    if (resetScrollTop) {
      els.asmView.scrollTop = 0;
      return;
    }
    if (followEnabled && els.asmView.clientHeight > 0 && !openEditor) {
      const rowTop = pcRow.rowEl.offsetTop - els.asmView.offsetTop;
      const rowBottom = rowTop + pcRow.rowEl.offsetHeight;
      const viewTop = els.asmView.scrollTop;
      const viewBottom = viewTop + els.asmView.clientHeight;
      if (rowTop < viewTop + 32 || rowBottom > viewBottom - 32) {
        els.asmView.scrollTop = Math.max(0, Math.round(rowTop - els.asmView.clientHeight * 0.35));
      }
    }
  }

  function renderMachineView({
    pcVal,
    regs,
    modsEntries,
    hits = [],
    ranInfo = null,
    stepNum,
    dutyPct,
    badgeText,
    pillState,
    pillText,
    liveOffsetSec,
    resetScrollTop = false
  }) {
    clearAsmHighlights();

    for (let i = 0; i < modsEntries.length; i++) {
      const [addr, word] = modsEntries[i];
      const row = asmRowsByAddr.get(addr);
      if (row && word !== row.baseWord) {
        row.wordBtn.textContent = toOct6(word);
        row.wordBtn.classList.add("is-mod");
        activeModRows.push(row);
      }
    }

    if (hits.length) {
      let maxHits = 1;
      for (let i = 0; i < hits.length; i++) {
        if (hits[i][1] > maxHits) maxHits = hits[i][1];
      }
      for (let i = 0; i < hits.length; i++) {
        const [addr, count] = hits[i];
        const row = asmRowsByAddr.get(addr);
        if (row && count > 0) {
          const ratio = Math.sqrt(count / maxHits);
          row.rowEl.classList.add("has-heat");
          row.rowEl.style.setProperty("--heat", (0.05 + ratio * 0.24).toFixed(3));
          row.rowEl.style.setProperty("--bar", (0.3 + ratio * 0.7).toFixed(2));
          row.hitsEl.textContent = "\u00D7" + count;
          activeHitRows.push(row);
        }
      }
    }

    if (ranInfo) {
      const ranRow = asmRowsByAddr.get(ranInfo.curPc);
      if (ranRow) {
        ranRow.rowEl.classList.add("is-ran");
        activeRanRow = ranRow;
      }
    }

    const pcRow = asmRowsByAddr.get(pcVal);
    const liveWord = pcRow ? parseInt(pcRow.wordBtn.textContent, 8) : activeProgram.origMem[pcVal];
    const pcDecoded = decodeInstr(liveWord);

    if (pcRow) {
      pcRow.rowEl.classList.add("is-pc");
      pcRow.ptrEl.textContent = "\u25B8";
      activePcRow = pcRow;
      scrollPcIntoView(pcRow, resetScrollTop);
    }

    updateRegister("ac", regs.ac);
    updateRegister("pc", pcVal, pcDecoded.op);
    updateRegister("mbr", regs.mbr);
    updateRegister("lr", regs.lr);

    els.irStat.textContent = "IR " + toBin2(pcDecoded.op) + " " + OP_NAMES[pcDecoded.op];
    els.stepCount.textContent = "STEP " + stepNum.toLocaleString("en-US");
    els.dutyStat.textContent = "B" + tappedBit + " " + dutyPct + "%";
    els.pcMnemonic.textContent = pcDecoded.mnemonic;
    els.stepBadge.textContent = badgeText;
    els.statePill.textContent = pillText;
    els.statePill.setAttribute("data-state", pillState);

    lastRenderedPc = { pc: pcVal, word: liveWord, ranInfo };
    inspectDefaultPc(pcVal, liveWord, ranInfo);
    updateScrubBar(liveOffsetSec);
  }

  function renderFrameView(fIdx) {
    if (!currentSim || !activeProgram) return;
    const clampedF = Math.max(0, Math.min(currentSim.frames.length - 1, fIdx));
    curFrameIdx = clampedF;
    const fr = currentSim.frames[clampedF];
    const dutyPct = fr.totalPulses > 0
      ? Math.round((fr.b14Pulses * 100) / fr.totalPulses)
      : (bitAt(tappedBit, fr.endRegs.ac) ? 100 : 0);

    let pillState = "idle";
    let pillText = "IDLE";
    if (fr.halted) {
      pillState = "halted";
      pillText = "HALTED";
    } else if (mode === "playing") {
      pillState = "running";
      pillText = "RUNNING";
    }

    renderMachineView({
      pcVal: fr.endRegs.pc,
      regs: fr.endRegs,
      modsEntries: fr.endMods,
      hits: fr.hits,
      stepNum: fr.endStep,
      dutyPct,
      badgeText: "LIVE",
      pillState,
      pillText,
      liveOffsetSec: liveAudioPositionSec()
    });
  }

  function renderStepView(stepRes, idleAtZero = false) {
    if (!currentSim || !activeProgram) return;
    curFrameIdx = stepRes.frameIdx;
    playOffsetSec = idleAtZero ? 0 : Math.min(totalTrackSeconds(), (stepRes.stepNum * 12) / 1000000);

    let pillState = "step";
    let pillText = "STEP";
    if (stepRes.regs.halted) {
      pillState = "halted";
      pillText = "HALTED";
    } else if (idleAtZero) {
      pillState = "idle";
      pillText = "IDLE";
    }

    renderMachineView({
      pcVal: stepRes.regs.pc,
      regs: stepRes.regs,
      modsEntries: Array.from(stepRes.mods.entries()),
      ranInfo: stepRes.justRan,
      stepNum: stepRes.stepNum,
      dutyPct: stepRes.tappedBitDuty,
      badgeText: idleAtZero ? "LIVE" : "STEP " + stepRes.stepNum.toLocaleString("en-US"),
      pillState,
      pillText,
      liveOffsetSec: playOffsetSec,
      resetScrollTop: idleAtZero
    });
  }

  function renderAtCurrentPosition() {
    if (!currentSim || !activeProgram) return;
    if (mode === "step" || mode === "autostep") {
      renderStepView(stateAtStep(activeProgram, currentSim, stepCursor, tappedBit), false);
    } else if (mode === "idle" && playOffsetSec === 0) {
      renderStepView(stateAtStep(activeProgram, currentSim, 0, tappedBit), true);
    } else {
      const f = Math.min(currentSim.frames.length - 1, Math.max(0, Math.floor(playOffsetSec * TIMELINE_FPS)));
      renderFrameView(f);
    }
  }

  function closeInlineEditor(commit) {
    if (!openEditor) return;
    const { row, inputEl } = openEditor;
    openEditor = null;
    const val = inputEl.value.trim();
    const valid = /^[0-7]{1,6}$/.test(val);

    if (commit && valid) {
      const parsed = parseInt(val, 8) & 0o777777;
      if (parsed === row.origFileWord) {
        userEdits.delete(row.addr);
      } else {
        userEdits.set(row.addr, parsed);
      }
      row.baseWord = parsed;
      row.wordBtn.textContent = toOct6(parsed);
      row.rowEl.classList.toggle("is-user-edit", userEdits.has(row.addr));
      inputEl.replaceWith(row.wordBtn);
      if (commit) applyCoreChange();
    } else {
      inputEl.replaceWith(row.wordBtn);
    }
  }

  function startInlineEdit(row) {
    if (openEditor && openEditor.row === row) return;
    closeInlineEditor(false);

    const input = document.createElement("input");
    input.type = "text";
    input.className = "asm-edit-input";
    input.maxLength = 6;
    input.spellcheck = false;
    input.value = toOct6(row.baseWord);
    input.setAttribute("aria-label", "Edit octal word at address " + toOct6(row.addr));

    openEditor = { row, inputEl: input };
    row.wordBtn.replaceWith(input);
    input.focus();
    input.select();

    input.addEventListener("input", () => {
      const ok = /^[0-7]{1,6}$/.test(input.value.trim());
      input.classList.toggle("is-invalid", !ok);
    });
    input.addEventListener("keydown", (e) => {
      if (e.key === "Enter") {
        e.preventDefault();
        closeInlineEditor(true);
      } else if (e.key === "Escape") {
        e.preventDefault();
        closeInlineEditor(false);
      }
    });
    input.addEventListener("blur", () => {
      const ok = /^[0-7]{1,6}$/.test(input.value.trim());
      closeInlineEditor(ok);
    });
  }

  function buildAsmListing(text) {
    currentSourceText = text;
    asmRowsByAddr = new Map();
    activeHitRows = [];
    activeModRows = [];
    activePcRow = null;
    activeRanRow = null;
    activeTargetRow = null;
    activeSpotlightRow = null;
    inspectedAddr = null;
    openEditor = null;

    const frag = document.createDocumentFragment();
    const lines = text.split(/\r?\n/);
    const lineRe = /^\s*([0-7]{1,6})\s+([0-7]{1,6})(?:\s*(#.*))?$/;

    for (let i = 0; i < lines.length; i++) {
      const raw = lines[i];
      const trimmed = raw.trim();
      if (!trimmed) {
        if (i < lines.length - 1) {
          const blank = document.createElement("div");
          blank.className = "asm-blank";
          frag.append(blank);
        }
        continue;
      }
      if (trimmed.startsWith("#") || trimmed.startsWith("start ")) {
        const cmt = document.createElement("div");
        cmt.className = "asm-comment";
        cmt.textContent = trimmed;
        frag.append(cmt);
        continue;
      }
      const m = lineRe.exec(raw);
      if (!m) {
        const cmt = document.createElement("div");
        cmt.className = "asm-comment";
        cmt.textContent = trimmed;
        frag.append(cmt);
        continue;
      }

      const addr = parseInt(m[1], 8);
      const origFileWord = parseInt(m[2], 8);
      const baseWord = userEdits.has(addr) ? userEdits.get(addr) : origFileWord;
      const note = m[3] ? m[3].trim() : "";

      const row = document.createElement("div");
      row.className = "asm-row";
      row.dataset.addr = String(addr);
      if (userEdits.has(addr)) row.classList.add("is-user-edit");

      const ptrEl = document.createElement("span");
      ptrEl.className = "asm-ptr";

      const addrEl = document.createElement("span");
      addrEl.className = "asm-addr";
      addrEl.textContent = toOct6(addr);

      const wordBtn = document.createElement("button");
      wordBtn.type = "button";
      wordBtn.className = "asm-word";
      wordBtn.textContent = toOct6(baseWord);
      wordBtn.title = "Click to hack octal word at " + toOct6(addr);

      const noteEl = document.createElement("span");
      noteEl.className = "asm-note";
      noteEl.textContent = note;

      const hitsEl = document.createElement("span");
      hitsEl.className = "asm-hits";

      const rowObj = {
        addr,
        origFileWord,
        baseWord,
        rowEl: row,
        ptrEl,
        wordBtn,
        hitsEl
      };

      wordBtn.addEventListener("focus", () => {
        inspectedAddr = addr;
        updateInspectorForRow(rowObj);
      });
      wordBtn.addEventListener("click", (e) => {
        e.stopPropagation();
        startInlineEdit(rowObj);
      });

      row.addEventListener("pointerenter", (e) => {
        if (e.pointerType === "touch") return;
        inspectedAddr = addr;
        updateInspectorForRow(rowObj);
      });
      row.addEventListener("click", () => {
        inspectedAddr = addr;
        updateInspectorForRow(rowObj);
      });

      row.append(ptrEl, addrEl, wordBtn, noteEl, hitsEl);
      frag.append(row);
      asmRowsByAddr.set(addr, rowObj);
    }

    els.asmView.replaceChildren(frag);
  }

  function updateResetButton() {
    if (userEdits.size > 0) {
      els.resetCoreBtn.hidden = false;
      els.resetCoreBtn.textContent = "Reset Core (" + userEdits.size + ")";
    } else {
      els.resetCoreBtn.hidden = true;
    }
  }

  function recompileSimulationAndAudio() {
    if (!baseProgram) return;
    const t = currentTrack();
    if (!t) return;
    activeProgram = cloneEditedProgram(baseProgram, userEdits);
    const { sim, pcm } = simulateAndRender(activeProgram, t.seconds, DEFAULT_RATE_HZ, tappedBit);
    currentSim = sim;
    currentPcm = pcm;
    currentAudioBuffer = audioCtx ? buildAudioBuffer(currentPcm) : null;
    updateDownloadLink();
    updateResetButton();
  }

  function applyCoreChange() {
    const wasPlaying = mode === "playing";
    const wasStep = mode === "step" || mode === "autostep";
    const savedOffset = liveAudioPositionSec();

    if (wasPlaying) stopAudioSource(false);
    recompileSimulationAndAudio();

    if (wasStep) {
      stepCursor = Math.min(stepCursor, currentSim.totalSteps);
      renderStepView(stateAtStep(activeProgram, currentSim, stepCursor, tappedBit), false);
    } else if (savedOffset === 0 && mode === "idle") {
      renderAtCurrentPosition();
    } else {
      const f = Math.min(currentSim.frames.length - 1, Math.floor(savedOffset * TIMELINE_FPS));
      renderFrameView(f);
      if (wasPlaying) startAudioFrom(savedOffset);
    }
  }

  function selectTappedBit(bit) {
    if (bit === tappedBit) return;
    tappedBit = bit;
    refreshTappedBitChrome();
    if (activeProgram) {
      applyCoreChange();
    }
  }

  function startPlaybackLoop() {
    if (rafId !== 0) return;
    const tick = () => {
      rafId = 0;
      if (mode !== "playing" || document.hidden) {
        scope.drawBaseline();
        return;
      }
      if (!reducedMotion.matches) {
        scope.drawWave(analyser, waveBuf, useFloatBuf);
      }
      if (currentSim) {
        const sec = liveAudioPositionSec();
        const f = Math.min(currentSim.frames.length - 1, Math.max(0, Math.floor(sec * TIMELINE_FPS)));
        renderFrameView(f);
      }
      rafId = requestAnimationFrame(tick);
    };
    rafId = requestAnimationFrame(tick);
  }

  function startAudioFrom(sec) {
    const t = currentTrack();
    if (!t || !currentPcm) return;
    const ctx = ensureAudioContext();
    if (!ctx || !masterGain) return;
    if (!currentAudioBuffer) currentAudioBuffer = buildAudioBuffer(currentPcm);
    if (!currentAudioBuffer) return;

    stopAudioSource(false);
    stopAutoStep();

    const dur = t.seconds;
    playOffsetSec = sec >= dur - 0.02 ? 0 : Math.max(0, sec);

    const src = ctx.createBufferSource();
    src.buffer = currentAudioBuffer;
    src.playbackRate.value = playbackRate;
    src.connect(masterGain);

    activeSource = src;
    mode = "playing";
    playStartCtxTime = ctx.currentTime;
    syncPlayButtons();

    src.onended = () => {
      if (activeSource !== src) return;
      activeSource = null;
      mode = "idle";
      playOffsetSec = dur;
      stopRafLoop();
      syncPlayButtons();
      if (currentSim) renderFrameView(currentSim.frames.length - 1);
    };

    src.start(0, playOffsetSec);
    startPlaybackLoop();
  }

  function pauseAudio() {
    stopAutoStep();
    stopAudioSource(true);
    mode = "idle";
    stopRafLoop();
    syncPlayButtons();
    renderAtCurrentPosition();
  }

  function togglePlay() {
    if (mode === "playing") {
      pauseAudio();
    } else {
      startAudioFrom(liveAudioPositionSec());
    }
  }

  function enterStepMode(nextMode = "step") {
    if (mode === "playing") {
      stopAudioSource(true);
      stopRafLoop();
    }
    if (mode !== "step" && mode !== "autostep") {
      const f = currentSim
        ? Math.min(currentSim.frames.length - 1, Math.max(0, Math.floor(playOffsetSec * TIMELINE_FPS)))
        : 0;
      stepCursor = playOffsetSec === 0 || !currentSim ? 0 : currentSim.frames[f].endStep;
    }
    mode = nextMode;
  }

  function stepInstruction(delta) {
    if (!currentSim || !activeProgram) return;
    if (mode === "idle" && playOffsetSec === 0 && delta < 0) return;
    enterStepMode(mode === "autostep" ? "autostep" : "step");
    const nextStep = Math.max(0, Math.min(currentSim.totalSteps, stepCursor + delta));
    if (nextStep === stepCursor && delta > 0) {
      stopAutoStep();
      syncPlayButtons();
      return;
    }
    stepCursor = nextStep;
    syncPlayButtons();
    const res = stateAtStep(activeProgram, currentSim, stepCursor, tappedBit);
    if (res.bitFlipped) playStepClick();
    renderStepView(res, false);
  }

  function jumpToSpotlight(sp) {
    const addr = parseInt(sp.addr, 8);
    const row = asmRowsByAddr.get(addr);
    if (activeSpotlightRow) {
      activeSpotlightRow.rowEl.classList.remove("is-spotlight");
      activeSpotlightRow = null;
    }
    els.spotlightNote.textContent = sp.addr + " \u00B7 " + sp.label + ": " + sp.note;
    els.spotlightNote.hidden = false;

    if (row) {
      row.rowEl.classList.add("is-spotlight");
      activeSpotlightRow = row;
      inspectedAddr = addr;
      updateInspectorForRow(row);
      const rowTop = row.rowEl.offsetTop - els.asmView.offsetTop;
      els.asmView.scrollTop = Math.max(0, Math.round(rowTop - els.asmView.clientHeight * 0.3));
    }
  }

  function renderSpotlights(t) {
    els.spotlightNote.hidden = true;
    els.spotlightNote.textContent = "";
    const frag = document.createDocumentFragment();
    (t.spotlights || []).forEach((sp) => {
      const btn = document.createElement("button");
      btn.type = "button";
      btn.className = "spotlight-chip";
      btn.textContent = sp.addr + " \u00B7 " + sp.label;
      btn.addEventListener("click", () => jumpToSpotlight(sp));
      frag.append(btn);
    });
    els.spotlightRow.replaceChildren(frag);
  }

  function renderPlaylist() {
    const listFrag = document.createDocumentFragment();
    const selFrag = document.createDocumentFragment();
    tracks.forEach((t, idx) => {
      const li = document.createElement("li");
      const btn = document.createElement("button");
      btn.type = "button";
      btn.className = "track-item";
      btn.dataset.index = String(idx);

      const num = document.createElement("span");
      num.className = "track-num";
      num.textContent = padTwo(idx + 1);

      const info = document.createElement("span");
      info.className = "track-info";

      const nameRow = document.createElement("span");
      nameRow.className = "track-name-row";

      const name = document.createElement("span");
      name.className = "track-name";
      name.textContent = t.file;

      const wordsPill = document.createElement("span");
      wordsPill.className = "word-badge";
      wordsPill.textContent = t.words + "w";

      nameRow.append(name, wordsPill);

      const desc = document.createElement("span");
      desc.className = "track-desc";
      desc.textContent = t.sound;

      const dur = document.createElement("span");
      dur.className = "track-dur";
      dur.textContent = t.seconds + "s";

      info.append(nameRow, desc);
      btn.append(num, info, dur);
      btn.addEventListener("click", () => selectTrack(idx, true));
      li.append(btn);
      listFrag.append(li);

      const opt = document.createElement("option");
      opt.value = String(idx);
      opt.textContent = padTwo(idx + 1) + ". " + t.file + " (" + t.words + "w \u00B7 " + t.seconds + "s)";
      selFrag.append(opt);
    });
    els.trackList.replaceChildren(listFrag);
    els.trackSelect.replaceChildren(selFrag);
    if (els.totalWords) {
      const totalWords = tracks.reduce((sum, t) => sum + (t.words || 0), 0);
      els.totalWords.textContent = totalWords.toLocaleString("en-US") + " words";
    }
  }

  function updatePlaylistSelection() {
    els.trackList.querySelectorAll(".track-item").forEach((btn, idx) => {
      if (idx === currentIndex) btn.setAttribute("aria-current", "true");
      else btn.removeAttribute("aria-current");
    });
    els.trackSelect.value = String(currentIndex);
  }

  async function loadAndBootTrack(idx, seq, autoplay) {
    const t = tracks[idx];
    let srcText = sourceCache.get(t.id);

    if (!srcText) {
      if (activeAbort) activeAbort.abort();
      const controller = new AbortController();
      activeAbort = controller;
      const timerId = setTimeout(() => controller.abort(), 12000);

      const loading = document.createElement("div");
      loading.className = "asm-loading";
      loading.textContent = "Loading examples/" + t.file + "...";
      els.asmView.replaceChildren(loading);
      setInspectorMessage("TX-0 CORE", "Fetching " + t.file + "...");

      try {
        const res = await fetch("./examples/" + t.file, { signal: controller.signal });
        if (!res.ok) throw new Error("HTTP error loading " + t.file);
        srcText = await res.text();
        sourceCache.set(t.id, srcText);
      } catch (err) {
        if (err && err.name === "AbortError") return;
        if (seq === fetchSeq && currentIndex === idx) {
          const fail = document.createElement("div");
          fail.className = "asm-loading";
          fail.textContent = "Could not load examples/" + t.file + ".";
          els.asmView.replaceChildren(fail);
        }
        return;
      } finally {
        clearTimeout(timerId);
        if (activeAbort === controller) activeAbort = null;
      }
    }

    if (seq !== fetchSeq || currentIndex !== idx) return;

    baseProgram = parseProgram(srcText);
    activeProgram = baseProgram;
    buildAsmListing(srcText);
    recompileSimulationAndAudio();
    renderAtCurrentPosition();
    if (autoplay) {
      startAudioFrom(0);
    }
  }

  function buildEditedSource(text, edits) {
    if (!edits.size) return text;
    const rowRe = /^(\s*([0-7]{1,6})\s+)([0-7]{1,6})(.*)$/;
    return text
      .split(/\r?\n/)
      .map((line) => {
        const m = rowRe.exec(line);
        if (!m) return line;
        const addr = parseInt(m[2], 8);
        return edits.has(addr) ? m[1] + toOct6(edits.get(addr)) + m[4] : line;
      })
      .join("\n");
  }

  function selectTrack(idx, autoplay) {
    if (!tracks.length) return;
    if (autoplay) ensureAudioContext();
    stopAutoStep();
    stopAudioSource(false);
    stopRafLoop();

    // Reset state cleanly before async load so stale frames never bleed across tracks.
    mode = "idle";
    playOffsetSec = 0;
    stepCursor = 0;
    curFrameIdx = 0;
    baseProgram = null;
    activeProgram = null;
    currentSim = null;
    currentPcm = null;
    currentAudioBuffer = null;
    lastRenderedPc = null;
    userEdits.clear();
    updateResetButton();

    currentIndex = (idx + tracks.length) % tracks.length;
    const t = tracks[currentIndex];

    els.trackIndex.textContent = padTwo(currentIndex + 1) + " / " + padTwo(tracks.length);
    els.trackTitle.textContent = t.file;
    els.trackWordsBadge.textContent = t.words + " words \u00B7 " + t.seconds + "s";
    els.trackWork.textContent = t.work;
    els.trackSound.textContent = t.sound;
    els.sourceFilename.textContent = "examples/" + t.file;
    renderSpotlights(t);
    updateDownloadLink();
    updateScrubBar(0);
    updatePlaylistSelection();
    syncPlayButtons();

    try {
      if (window.location.hash !== "#" + t.id) {
        history.replaceState(null, "", "#" + t.id);
      }
    } catch (_) {}

    const seq = ++fetchSeq;
    loadAndBootTrack(currentIndex, seq, autoplay);
  }

  function seekFromPointer(clientX) {
    const dur = totalTrackSeconds();
    const rect = els.scrubTrack.getBoundingClientRect();
    if (rect.width <= 0) return;
    const frac = Math.max(0, Math.min(1, (clientX - rect.left) / rect.width));
    const sec = frac * dur;

    stopAutoStep();
    if (mode === "playing") {
      startAudioFrom(sec);
    } else {
      mode = "idle";
      playOffsetSec = sec;
      stepCursor = 0;
      syncPlayButtons();
      renderAtCurrentPosition();
    }
  }

  function scrubBy(deltaSec) {
    const dur = totalTrackSeconds();
    const sec = Math.max(0, Math.min(dur, liveAudioPositionSec() + deltaSec));
    stopAutoStep();
    if (mode === "playing") {
      startAudioFrom(sec);
    } else {
      mode = "idle";
      playOffsetSec = sec;
      stepCursor = 0;
      syncPlayButtons();
      renderAtCurrentPosition();
    }
  }

  els.asmView.addEventListener("pointerleave", () => {
    inspectedAddr = null;
    if (lastRenderedPc) {
      inspectDefaultPc(lastRenderedPc.pc, lastRenderedPc.word, lastRenderedPc.ranInfo);
    } else {
      setTargetRow(null);
    }
  }, { passive: true });

  // Event bindings
  els.playBtn.addEventListener("click", togglePlay);
  els.prevBtn.addEventListener("click", () => selectTrack(currentIndex - 1, mode === "playing"));
  els.nextBtn.addEventListener("click", () => selectTrack(currentIndex + 1, mode === "playing"));
  els.trackSelect.addEventListener("change", () => selectTrack(Number(els.trackSelect.value), mode === "playing"));

  els.stepBackBtn.addEventListener("click", () => {
    stopAutoStep();
    stepInstruction(-1);
  });
  els.stepFwdBtn.addEventListener("click", () => {
    stopAutoStep();
    stepInstruction(1);
  });

  els.autoStepBtn.addEventListener("click", () => {
    if (autoStepTimer !== 0) {
      stopAutoStep();
      syncPlayButtons();
      return;
    }
    if (reducedMotion.matches) {
      stepInstruction(1);
      return;
    }
    enterStepMode("autostep");
    syncPlayButtons();
    stepInstruction(1);
    autoStepTimer = setInterval(() => {
      if (document.hidden || reducedMotion.matches) {
        stopAutoStep();
        syncPlayButtons();
        return;
      }
      stepInstruction(1);
    }, 160);
  });

  els.clickToggleBtn.addEventListener("click", () => {
    stepClicksEnabled = !stepClicksEnabled;
    els.clickToggleBtn.setAttribute("aria-pressed", stepClicksEnabled ? "true" : "false");
  });

  els.muteBtn.addEventListener("click", () => {
    muted = !muted;
    els.muteBtn.setAttribute("aria-pressed", muted ? "true" : "false");
    els.muteBtn.textContent = muted ? "Muted" : "Sound On";
    if (masterGain && audioCtx) {
      masterGain.gain.setValueAtTime(muted ? 0 : 1, audioCtx.currentTime);
    }
  });

  els.bitResetBtn.addEventListener("click", () => selectTappedBit(SPEAKER_BIT));

  els.resetCoreBtn.addEventListener("click", () => {
    if (!userEdits.size) return;
    userEdits.clear();
    if (currentSourceText) buildAsmListing(currentSourceText);
    applyCoreChange();
  });

  els.speedBtns.forEach((btn) => {
    btn.addEventListener("click", () => {
      const rate = Number(btn.dataset.rate) || 1;
      if (rate === playbackRate) return;
      if (mode === "playing") {
        playOffsetSec = liveAudioPositionSec();
        playbackRate = rate;
        startAudioFrom(playOffsetSec);
      } else {
        playbackRate = rate;
      }
      els.speedBtns.forEach((b) => b.setAttribute("aria-pressed", b === btn ? "true" : "false"));
    });
  });

  els.followToggle.addEventListener("click", () => {
    followEnabled = !followEnabled;
    els.followToggle.setAttribute("aria-pressed", followEnabled ? "true" : "false");
  });

  els.copyBtn.addEventListener("click", async () => {
    if (!currentSourceText) return;
    try {
      if (navigator.clipboard && navigator.clipboard.writeText) {
        await navigator.clipboard.writeText(buildEditedSource(currentSourceText, userEdits));
        els.copyBtn.textContent = "Copied";
        clearTimeout(copyTimer);
        copyTimer = setTimeout(() => {
          els.copyBtn.textContent = "Copy";
        }, 1400);
      }
    } catch (_) {}
  });

  let scrubbing = false;
  els.scrubTrack.addEventListener("pointerdown", (e) => {
    if (e.button !== 0 && e.pointerType === "mouse") return;
    scrubbing = true;
    try {
      els.scrubTrack.setPointerCapture(e.pointerId);
    } catch (_) {}
    seekFromPointer(e.clientX);
  });
  els.scrubTrack.addEventListener("pointermove", (e) => {
    if (!scrubbing) return;
    seekFromPointer(e.clientX);
  });
  const endScrub = (e) => {
    if (!scrubbing) return;
    scrubbing = false;
    try {
      els.scrubTrack.releasePointerCapture(e.pointerId);
    } catch (_) {}
  };
  els.scrubTrack.addEventListener("pointerup", endScrub);
  els.scrubTrack.addEventListener("pointercancel", endScrub);

  document.addEventListener("visibilitychange", () => {
    if (document.hidden) {
      stopAutoStep();
      stopRafLoop();
      syncPlayButtons();
      inspectedAddr = null;
      setTargetRow(null);
    } else if (mode === "playing") {
      startPlaybackLoop();
    }
  });

  if (typeof reducedMotion.addEventListener === "function") {
    reducedMotion.addEventListener("change", () => {
      if (reducedMotion.matches) {
        stopAutoStep();
        scope.drawBaseline();
      }
    });
  }

  if (els.guideBtn && els.guideDialog) {
    els.guideBtn.addEventListener("click", () => {
      stopAutoStep();
      syncPlayButtons();
      inspectedAddr = null;
      setTargetRow(null);
      if (typeof els.guideDialog.showModal === "function") {
        els.guideDialog.showModal();
      } else {
        els.guideDialog.setAttribute("open", "");
      }
    });
  }

  if (els.guideCloseBtn && els.guideDialog) {
    els.guideCloseBtn.addEventListener("click", () => {
      if (typeof els.guideDialog.close === "function") {
        els.guideDialog.close();
      } else {
        els.guideDialog.removeAttribute("open");
      }
    });
  }

  if (els.guideDialog) {
    els.guideDialog.addEventListener("click", (e) => {
      if (e.target === els.guideDialog && typeof els.guideDialog.close === "function") {
        els.guideDialog.close();
      }
    });
  }

  document.addEventListener("keydown", (e) => {
    if (els.guideDialog && els.guideDialog.open) return;
    if (e.metaKey || e.ctrlKey || e.altKey) return;
    const target = e.target;
    const isInput = target && target.closest && target.closest("input, textarea, select");
    const isControl = target && target.closest && target.closest("button, a, input, textarea, select, [role='slider']");
    if (e.code === "Space") {
      if (isControl) return;
      e.preventDefault();
      togglePlay();
    } else if (e.key === "ArrowDown" || e.key === "j") {
      if (isInput) return;
      e.preventDefault();
      selectTrack(currentIndex + 1, mode === "playing");
    } else if (e.key === "ArrowUp" || e.key === "k") {
      if (isInput) return;
      e.preventDefault();
      selectTrack(currentIndex - 1, mode === "playing");
    } else if (e.key === "ArrowLeft" || e.key === "ArrowRight") {
      if (isInput) return;
      e.preventDefault();
      scrubBy(e.key === "ArrowRight" ? 0.5 : -0.5);
    } else if (e.key === ".") {
      if (isInput) return;
      e.preventDefault();
      stopAutoStep();
      stepInstruction(1);
    } else if (e.key === ",") {
      if (isInput) return;
      e.preventDefault();
      stopAutoStep();
      stepInstruction(-1);
    }
  });

  if (typeof ResizeObserver === "function") {
    const ro = new ResizeObserver(() => {
      scope.drawBackground();
      if (mode !== "playing" || reducedMotion.matches) {
        scope.drawBaseline();
      }
      updateScrubBar(liveAudioPositionSec());
    });
    ro.observe(els.bezel);
    ro.observe(els.scrubTrack);
  }

  async function init() {
    buildBitRuler();
    buildRegisterBank();
    refreshTappedBitChrome();
    scope.drawBackground();
    scope.drawBaseline();

    try {
      const res = await fetch("./examples/manifest.json");
      if (!res.ok) throw new Error("Could not load manifest");
      tracks = await res.json();
    } catch (_) {
      const fail = document.createElement("div");
      fail.className = "asm-loading";
      fail.textContent = "Could not load examples/manifest.json.";
      els.asmView.replaceChildren(fail);
      return;
    }

    renderPlaylist();
    const initialHash = window.location.hash.replace(/^#/, "");
    const initialIdx = tracks.findIndex((t) => t.id === initialHash);
    selectTrack(initialIdx >= 0 ? initialIdx : 0, false);

    window.addEventListener("hashchange", () => {
      const h = window.location.hash.replace(/^#/, "");
      const idx = tracks.findIndex((t) => t.id === h);
      if (idx >= 0 && idx !== currentIndex) {
        selectTrack(idx, false);
      }
    });
  }

  init();
})();
