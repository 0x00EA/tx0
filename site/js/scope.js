// Two-canvas bench oscilloscope and scrub-bar sparkline renderer.

export function createScope(bezelEl, bgCanvas, traceCanvas) {
  const bgCtx = bgCanvas.getContext("2d");
  const traceCtx = traceCanvas.getContext("2d");

  function drawBackground() {
    if (!bgCtx) return;
    const dpr = Math.min(window.devicePixelRatio || 1, 1.5);
    const w = Math.max(1, bezelEl.offsetWidth);
    const h = Math.max(1, bezelEl.offsetHeight);
    bgCanvas.width = Math.round(w * dpr);
    bgCanvas.height = Math.round(h * dpr);
    bgCtx.setTransform(dpr, 0, 0, dpr, 0, 0);

    const grad = bgCtx.createRadialGradient(w * 0.5, h * 0.5, 10, w * 0.5, h * 0.5, w * 0.72);
    grad.addColorStop(0, "#102118");
    grad.addColorStop(1, "#060a08");
    bgCtx.fillStyle = grad;
    bgCtx.fillRect(0, 0, w, h);

    bgCtx.strokeStyle = "rgba(86, 240, 134, 0.14)";
    bgCtx.lineWidth = 1;
    bgCtx.beginPath();
    for (let c = 1; c < 8; c++) {
      const x = Math.round((w * c) / 8) + 0.5;
      bgCtx.moveTo(x, 0);
      bgCtx.lineTo(x, h);
    }
    for (let r = 1; r < 4; r++) {
      const y = Math.round((h * r) / 4) + 0.5;
      bgCtx.moveTo(0, y);
      bgCtx.lineTo(w, y);
    }
    bgCtx.stroke();

    bgCtx.strokeStyle = "rgba(86, 240, 134, 0.28)";
    bgCtx.beginPath();
    const midY = Math.round(h / 2) + 0.5;
    bgCtx.moveTo(0, midY);
    bgCtx.lineTo(w, midY);
    bgCtx.stroke();
  }

  function resizeTrace() {
    if (!traceCtx) return { w: 1, h: 1 };
    const dpr = Math.min(window.devicePixelRatio || 1, 2);
    const w = Math.max(1, bezelEl.offsetWidth);
    const h = Math.max(1, bezelEl.offsetHeight);
    const targetW = Math.round(w * dpr);
    const targetH = Math.round(h * dpr);
    if (traceCanvas.width !== targetW || traceCanvas.height !== targetH) {
      traceCanvas.width = targetW;
      traceCanvas.height = targetH;
    }
    traceCtx.setTransform(dpr, 0, 0, dpr, 0, 0);
    return { w, h };
  }

  function drawBaseline() {
    if (!traceCtx) return;
    const { w, h } = resizeTrace();
    traceCtx.clearRect(0, 0, w, h);
    traceCtx.strokeStyle = "rgba(86, 240, 134, 0.55)";
    traceCtx.lineWidth = 1.75;
    traceCtx.beginPath();
    traceCtx.moveTo(0, h * 0.5);
    traceCtx.lineTo(w, h * 0.5);
    traceCtx.stroke();
  }

  function drawWave(analyser, waveBuf, useFloatBuf) {
    if (!traceCtx || !analyser || !waveBuf) {
      drawBaseline();
      return;
    }
    const { w, h } = resizeTrace();
    traceCtx.clearRect(0, 0, w, h);
    if (useFloatBuf) {
      analyser.getFloatTimeDomainData(waveBuf);
    } else {
      analyser.getByteTimeDomainData(waveBuf);
    }

    const half = Math.floor(waveBuf.length / 2);
    let trigger = 0;
    for (let i = 1; i < half; i++) {
      const prev = useFloatBuf ? waveBuf[i - 1] : (waveBuf[i - 1] - 128) / 128;
      const curr = useFloatBuf ? waveBuf[i] : (waveBuf[i] - 128) / 128;
      if (prev < 0 && curr >= 0) {
        trigger = i;
        break;
      }
    }

    const span = Math.min(half, Math.max(256, Math.floor(w)));
    const amp = h * 0.39;
    const midY = h * 0.5;
    traceCtx.strokeStyle = "#56f086";
    traceCtx.lineWidth = 2;
    traceCtx.lineJoin = "round";
    traceCtx.beginPath();
    for (let xIdx = 0; xIdx < span; xIdx++) {
      const sIdx = trigger + xIdx;
      const sample = useFloatBuf ? waveBuf[sIdx] : (waveBuf[sIdx] - 128) / 128;
      const px = (xIdx / (span - 1)) * w;
      const py = midY - Math.max(-1, Math.min(1, sample)) * amp;
      if (xIdx === 0) traceCtx.moveTo(px, py);
      else traceCtx.lineTo(px, py);
    }
    traceCtx.stroke();
  }

  return { drawBackground, drawBaseline, drawWave };
}

// Render solid matte bars for the 60 fps tapped-bit activity sparkline, halt marker, and playhead.
export function drawScrubSparkline(trackEl, canvasEl, sparkline, progress, haltFraction) {
  const ctx = canvasEl.getContext("2d");
  if (!ctx) return;

  const dpr = Math.min(window.devicePixelRatio || 1, 2);
  const w = Math.max(1, trackEl.offsetWidth);
  const h = Math.max(1, trackEl.offsetHeight);
  const targetW = Math.round(w * dpr);
  const targetH = Math.round(h * dpr);
  if (canvasEl.width !== targetW || canvasEl.height !== targetH) {
    canvasEl.width = targetW;
    canvasEl.height = targetH;
  }
  ctx.setTransform(dpr, 0, 0, dpr, 0, 0);
  ctx.clearRect(0, 0, w, h);

  const clampedProg = Math.max(0, Math.min(1, progress));
  const playX = clampedProg * w;

  if (sparkline && sparkline.length) {
    const barCount = Math.max(24, Math.min(120, Math.floor(w / 3)));
    const barStep = w / barCount;
    const barW = Math.max(1.5, barStep - 1);
    const framesPerBar = sparkline.length / barCount;

    for (let i = 0; i < barCount; i++) {
      const fStart = Math.floor(i * framesPerBar);
      const fEnd = Math.max(fStart + 1, Math.floor((i + 1) * framesPerBar));
      let peak = 0;
      for (let f = fStart; f < fEnd && f < sparkline.length; f++) {
        if (sparkline[f] > peak) peak = sparkline[f];
      }
      const x = i * barStep;
      const barH = Math.max(2, Math.round(peak * (h - 8)));
      const y = Math.round((h - barH) * 0.5);
      const played = x + barW * 0.5 <= playX;
      ctx.fillStyle = peak === 0
        ? (played ? "#26362d" : "#1a231e")
        : (played ? "#56f086" : "#275337");
      ctx.fillRect(x, y, barW, barH);
    }
  }

  if (haltFraction !== null && haltFraction > 0 && haltFraction < 1) {
    const hx = Math.round(haltFraction * w) + 0.5;
    ctx.strokeStyle = "#e8a838";
    ctx.lineWidth = 1.5;
    ctx.beginPath();
    ctx.moveTo(hx, 2);
    ctx.lineTo(hx, h - 2);
    ctx.stroke();
  }

  ctx.fillStyle = "#ff9e2c";
  const headX = Math.max(0, Math.min(w - 2, Math.round(playX) - 1));
  ctx.fillRect(headX, 0, 2, h);
}
