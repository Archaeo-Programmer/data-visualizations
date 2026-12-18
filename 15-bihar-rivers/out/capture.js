// Frame-by-frame video capture for out/bihar.html. Paste into the page console
// (or inject), then:
//   __CAPTURE__({W:1920, H:1080, sub:2, subMonsoon:5, port:8781})         16:9
//   __CAPTURE__({W:1080, H:1080, layout:'square', set:'square', sub:2})   1:1
// Frames are POSTed to src/capture_server.py, which writes out/frames/fNNNN.jpg
// (or out/frames_<set>/ when `set` is given).
window.__CAPDONE__ = 0;
window.__CAPTURE__ = async function(opts){
  const o = Object.assign({W:1920, H:1080, stride:1, start:0, end:null,
                           sub:1, port:8781, start0:0, layout:'wide', set:''}, opts||{});
  // files are numbered from start0 (default frame 0), so chunked runs line up
  const D = window.__DBG;
  if (!D) throw new Error("renderer not ready");
  if (o.video !== false) D.videoStyle();   // no basin tints, Bihar lit
  D.playing = false;
  await document.fonts.ready;
  const SQ = o.layout === 'square';

  // The map is rendered into its own band; titles, readouts and the strip sit
  // around it, never on top of it.
  const MY = SQ ? 150 : 0;                        // map band top
  const MH = SQ ? 650 : o.H - 136;                // map band height
  const gl = document.querySelector('#gl');
  const R = D.renderer, cam = D.camera, M = D.D.meta;
  R.setPixelRatio(1);
  R.setSize(o.W, MH, false);
  cam.aspect = o.W / MH; cam.updateProjectionMatrix();

  // Fit by hand for the video aspect, mirroring the page's own resize(). The
  // Himalaya, not the ribbons, sets the vertical extent the camera must clear.
  const SIZE = 100, HEIGHT = 13, ZREF = 120, EXAG = 3.05;
  const mw = (M.bbox[2]-M.bbox[0]) / M.span * SIZE;
  const mh = (M.bbox[3]-M.bbox[1]) / M.span * SIZE;
  D.orbit.el = 1.02; D.orbit.touched = true;
  const vfov = cam.fov*Math.PI/180;
  const hfov = 2*Math.atan(Math.tan(vfov/2)*cam.aspect);
  const tMax = Math.log1p(M.terrain.zmax/ZREF)*EXAG;
  const vExt = mh*Math.sin(D.orbit.el) + (Math.max(tMax,HEIGHT)+HEIGHT*0.5)*Math.cos(D.orbit.el);
  D.orbit.dist = Math.max(100, Math.min(
    Math.max((mw/2)/Math.tan(hfov/2), (vExt/2)/Math.tan(vfov/2))*1.05, 400));

  const c = document.createElement('canvas');
  c.width = o.W; c.height = o.H;
  const x = c.getContext('2d');
  const nF = o.end == null ? M.nFrames : o.end;
  const FL = M.bihar.p90, G = M.gauges || [], NG = M.nGauges || G.length;
  const RV = M.rivers || [];
  const top = [10,20,25,40,50,60,80,100].find(v => v >= Math.max(...FL)) || 100;
  const RAMP = [[0,'#213D66'],[.35,'#3483AD'],[.65,'#5ABDB4'],[.88,'#EFB347'],[1,'#D32F25']];
  const hex = h => [1,3,5].map(i => parseInt(h.slice(i,i+2),16));
  const rampAt = t => { for (let k=1;k<RAMP.length;k++) if (t<=RAMP[k][0]){
      const [a,ca]=RAMP[k-1],[b,cb]=RAMP[k],u=(t-a)/(b-a),A=hex(ca),B=hex(cb);
      return 'rgb('+A.map((v,j)=>Math.round(v+(B[j]-v)*u)).join(',')+')'; }
    return RAMP[RAMP.length-1][1]; };
  const LEVEL = p => p >= 90 ? 'very high' : p >= 75 ? 'high' : p > 25 ? 'normal'
                   : p >= 10 ? 'low' : 'very low';
  const MUTED = '#7E8798', INK = '#E6EAF2', FAINT = '#5A6376';
  const sans = (w, s) => `${w} ${s}px "IBM Plex Sans", sans-serif`;
  const mono = (w, s) => `${w} ${s}px "IBM Plex Mono", monospace`;
  const serif = (s, it) => `${it ? 'italic ' : ''}400 ${s}px "Instrument Serif", Georgia, serif`;
  const rrect = (X, Y, w, h, r) => { x.beginPath(); x.roundRect(X, Y, w, h, r); };
  const flColor = v => v >= 50 ? '#D32F25' : v >= 20 ? '#EFB347' : '#5ABDB4';
  const STRIP_TITLE = '% OF BIHAR’S RIVERS AT VERY HIGH LEVELS';

  // ---- shared pieces
  function strip(f, mix, gx0, gw, gy, gh, fs){
    x.textAlign = 'left'; x.font = sans(500, fs); x.fillStyle = MUTED;
    x.fillText(STRIP_TITLE, gx0, gy - 12);
    if (o.credit !== '') { x.textAlign = 'right'; x.fillText(o.credit || '\u00A9 Andrew Gillreath-Brown', gx0 + gw, gy - 12); x.textAlign = 'left'; }
    const py = v => gy + gh - (v / top) * gh, pxi = i => gx0 + i / (FL.length - 1) * gw;
    x.font = mono(400, fs - 1); x.textAlign = 'right'; x.textBaseline = 'middle';
    [0, top / 2, top].forEach(v => {
      x.fillStyle = '#6B7488'; x.fillText(Math.round(v) + '%', gx0 - 10, py(v));
      x.strokeStyle = 'rgba(120,135,160,.20)'; x.lineWidth = 1;
      x.beginPath(); x.moveTo(gx0, py(v)); x.lineTo(gx0 + gw, py(v)); x.stroke();
    });
    x.textBaseline = 'top'; let yr = null;
    M.dates.forEach((ds, i) => { const y = ds.slice(0, 4);
      if (y !== yr){ yr = y; x.textAlign = i ? 'center' : 'left';
        x.fillStyle = '#6B7488'; x.fillText(y, pxi(i), gy + gh + 6); } });
    x.textBaseline = 'alphabetic';
    x.beginPath(); x.moveTo(pxi(0), py(0));
    FL.forEach((v, i) => x.lineTo(pxi(i), py(v)));
    x.lineTo(pxi(FL.length - 1), py(0)); x.closePath();
    x.fillStyle = 'rgba(214,57,43,.32)'; x.fill();
    x.beginPath(); FL.forEach((v, i) => i ? x.lineTo(pxi(i), py(v)) : x.moveTo(pxi(i), py(v)));
    x.strokeStyle = 'rgba(235,150,130,.9)'; x.lineWidth = 2; x.stroke();
    const cx = gx0 + (f + mix) / (FL.length - 1) * gw;
    x.beginPath(); x.moveTo(cx, gy - 2); x.lineTo(cx, gy + gh);
    x.strokeStyle = 'rgba(230,234,242,.9)'; x.lineWidth = 2; x.stroke();
  }
  function legend(RX, ly, lw, fs){                 // right-aligned at RX
    const lx = RX - lw;
    const lg = x.createLinearGradient(lx, 0, lx + lw, 0);
    RAMP.forEach(([p, col]) => lg.addColorStop(p, col));
    x.font = sans(500, fs + 2); x.fillStyle = MUTED; x.textAlign = 'right';
    x.fillText('FLOW VS. ' + M.baseline + ' NORMAL', RX, ly - 14);
    x.fillStyle = lg; rrect(lx, ly, lw, 10, 5); x.fill();
    x.font = sans(400, fs); x.fillStyle = MUTED;
    x.textAlign = 'left';   x.fillText('lowest', lx, ly + 28);
    x.textAlign = 'center'; x.fillText('normal', lx + lw / 2, ly + 28);
    x.textAlign = 'right';  x.fillText('top 10%', lx + lw, ly + 28);
  }
  function riverRow(r, f, nameR, dotX, wordX, y, fsName, fsWord, wordAlign){
    const p = r.pct[f], flood = r.flood[f] >= 50;
    x.textAlign = 'right'; x.font = sans(500, fsName); x.fillStyle = INK;
    x.fillText(r.name, nameR, y + 6);
    x.fillStyle = rampAt(p / 100);
    x.beginPath(); x.arc(dotX, y, 6, 0, 2 * Math.PI); x.fill();
    x.font = flood ? mono(500, fsWord) : mono(400, fsWord);
    x.fillStyle = flood ? '#E8604C' : MUTED;
    x.textAlign = wordAlign || 'right';
    x.fillText(flood ? 'IN FLOOD' : LEVEL(p), wordX, y + 5);
  }
  const gaugesWarn = f => { let n = 0;
    G.forEach(g => { const v = g.level[f]; if (v != null && v >= g.warn) n++; }); return n; };

  // ---- 16:9 layout (unchanged from the Nov 2026 render)
  function drawWide(f, mix, dateStr){
    x.textAlign = 'left'; x.fillStyle = INK; x.font = serif(60);
    x.fillText('Every river in', 54, 92);
    x.fillStyle = '#5ABDB4'; x.font = serif(60, true);
    x.fillText('Bihar', 54, 160);
    x.fillStyle = MUTED; x.font = sans(400, 19);
    x.fillText('Daily river flow compared with', 54, 196);
    x.fillText('the 30-year normal, ' + M.baseline, 54, 220);

    const RX = o.W - 54;
    x.textAlign = 'right'; x.fillStyle = INK; x.font = serif(54);
    x.fillText(dateStr, RX, 92);
    const fl = FL[f];
    x.font = mono(500, 46); x.fillStyle = flColor(fl);
    x.fillText(Math.round(fl) + '%', RX, 152);
    x.font = sans(500, 16); x.fillStyle = MUTED;
    x.fillText('OF BIHAR’S RIVERS', RX, 178);
    x.fillText('AT VERY HIGH LEVELS', RX, 198);
    x.font = sans(400, 13); x.fillStyle = FAINT;
    x.fillText('flow in the top 10% of ' + M.baseline + ' days', RX, 218);

    const warn = gaugesWarn(f);
    x.font = mono(500, 30); x.fillStyle = warn ? '#E8B33D' : '#6E7A86';
    x.fillText(warn + ' / ' + NG, RX, 266);
    x.font = sans(500, 15); x.fillStyle = MUTED;
    x.fillText('GAUGES AT OR ABOVE WARNING', RX, 290);
    x.font = sans(400, 13); x.fillStyle = FAINT;
    x.fillText('observed Jun–Oct 2022–25 only', RX, 309);

    let ry = 358;
    x.font = sans(500, 15); x.fillStyle = MUTED;
    x.fillText('MAJOR RIVERS', RX, ry);
    ry += 32;
    RV.forEach(r => { riverRow(r, f, RX - 128, RX - 110, RX, ry, 17, 14); ry += 30; });

    strip(f, mix, 112, o.W - 112 - 54, o.H - 34 - 62, 62, 14);
    legend(RX, ry + 46, 280, 13);
  }

  // ---- 1:1 layout: title row, map band, readout row, strip
  function drawSquare(f, mix, dateStr){
    const L = 44, RX = o.W - 44;
    x.textAlign = 'left'; x.fillStyle = INK; x.font = serif(52);
    x.fillText('Every river in ', L, 72);
    const tw = x.measureText('Every river in ').width;
    x.fillStyle = '#5ABDB4'; x.font = serif(52, true);
    x.fillText('Bihar', L + tw, 72);
    x.fillStyle = MUTED; x.font = sans(400, 18);
    x.fillText('Daily river flow compared with the', L, 104);
    x.fillText('30-year normal, ' + M.baseline, L, 128);

    x.textAlign = 'right'; x.fillStyle = INK; x.font = serif(46);
    x.fillText(dateStr, RX, 72);
    legend(RX, 116, 250, 13);

    // readout row under the map
    const y0 = MY + MH + 8;
    const fl = FL[f];
    x.textAlign = 'left'; x.font = mono(500, 44); x.fillStyle = flColor(fl);
    x.fillText(Math.round(fl) + '%', L, y0 + 40);
    x.font = sans(500, 14); x.fillStyle = MUTED;
    x.fillText('OF BIHAR’S RIVERS', L, y0 + 66);
    x.fillText('AT VERY HIGH LEVELS', L, y0 + 84);

    const warn = gaugesWarn(f), gx = 260;
    x.font = mono(500, 44); x.fillStyle = warn ? '#E8B33D' : '#6E7A86';
    x.fillText(warn + '/' + NG, gx, y0 + 40);
    x.font = sans(500, 14); x.fillStyle = MUTED;
    x.fillText('GAUGES AT OR', gx, y0 + 66);
    x.fillText('ABOVE WARNING', gx, y0 + 84);
    x.font = sans(400, 12); x.fillStyle = FAINT;
    x.fillText('observed Jun\u2013Oct 2022\u201325 only', gx, y0 + 102);

    // seven rivers in two columns (4 + 3)
    x.textAlign = 'left'; x.font = sans(500, 14); x.fillStyle = MUTED;
    x.fillText('MAJOR RIVERS', 470, y0 + 10);
    RV.forEach((r, i) => {
      const col = i < 4 ? 0 : 1, row = i < 4 ? i : i - 4;
      const nameR = 470 + 105 + col * 290, y = y0 + 34 + row * 24;
      riverRow(r, f, nameR, nameR + 16, nameR + 30, y, 15, 13, 'left');
    });

    strip(f, mix, 96, o.W - 96 - 44, o.H - 28 - 46, 46, 13);
  }

  // Monsoon slow-down: frames are every 4th day; each gets `sub` in-between
  // renders normally and up to `subMonsoon` in Jun-Oct, easing in over the 20
  // days before 1 June and out over the 20 days after 31 October. File numbers
  // are cumulative from frame 0, so chunked runs still line up.
  const SM = o.subMonsoon || o.sub;
  const subAt = f => {
    const d = new Date(M.dates[f] + 'T12:00:00');
    const doy = Math.round((d - new Date(d.getFullYear(), 0, 0)) / 864e5);
    const w = Math.min(Math.max((doy - 132) / 20, 0), 1) * Math.min(Math.max((324 - doy) / 20, 0), 1);
    return Math.round(o.sub + (SM - o.sub) * w);
  };
  const OFF = [0];
  for (let f = 0; f < M.nFrames; f++) OFF.push(OFF[f] + subAt(f));
  window.__CAPTOTAL__ = OFF[M.nFrames];

  let sent = 0;
  const route = o.set ? `${o.set}/` : '';
  for (let f = o.start; f < nF; f += o.stride){
   const nSub = o.stride === 1 ? subAt(f) : o.sub;
   for (let sIdx = 0; sIdx < nSub; sIdx++){
    const mix = sIdx / nSub;
    D.frame = f; D.upload(f, Math.min(f+1, M.nFrames-1), mix); D.draw();

    x.fillStyle = '#070A11'; x.fillRect(0,0,o.W,o.H);
    x.drawImage(gl, 0, MY, o.W, MH);

    const d = new Date(M.dates[f] + 'T12:00:00');
    const dateStr = d.toLocaleDateString('en-US', {month:'long', day:'numeric', year:'numeric'});
    (SQ ? drawSquare : drawWide)(f, mix, dateStr);

    const n = o.stride === 1 ? OFF[f] - OFF[o.start0] + sIdx
                             : (f - o.start0) / o.stride * o.sub + sIdx;
    await fetch(`http://127.0.0.1:${o.port}/frame/${route}${n}`, {method:'POST', body:c.toDataURL('image/jpeg',0.93)});
    sent++;
    if (sent % 100 === 0) console.log('[capture] ' + sent);
   }
  }
  window.__CAPDONE__ = sent;
  return sent;
};
