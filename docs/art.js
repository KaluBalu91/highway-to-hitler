/* The map: 3,231 towns as light on a dark road. Canvas, no libraries. */
(function () {
  'use strict';
  var T = window.TOWNS;
  var stage = document.getElementById('mapStage');
  if (!T || !stage) return;

  var C = T.c, N = C.lon.length, HW = T.hw, names = T.n;
  var cv = document.getElementById('mapC'), ov = document.getElementById('mapO');
  var ctx = cv.getContext('2d'), octx = ov.getContext('2d');
  var tip = document.getElementById('mapTip'), read = document.getElementById('mapRead'), note = document.getElementById('mapNote');
  var btns = Array.prototype.slice.call(document.querySelectorAll('#mapViews button'));
  var playBtn = document.getElementById('mapPlay'), find = document.getElementById('mapFind'), list = document.getElementById('townList');
  var still = window.matchMedia('(prefers-reduced-motion: reduce)').matches;
  var MINUS = '−';

  /* views: which column to colour by, and how bright the highway lines are */
  var VIEWS = [
    { key: 'dist', hw: 1, note: 'Brightness is closeness to a highway section under construction. The lines are those sections.' },
    { key: 'e', hw: 0.2, note: 'Sep 1930 to Mar 1933. Nothing is built yet, so the lines are dimmed. Colour is the change in support, against the average town.' },
    { key: 'p', hw: 0.4, note: 'Mar to Nov 1933. Hitler is Chancellor but little is built. Same colours, and no obvious clustering on the lines.' },
    { key: 'v', hw: 1, note: 'Nov 1933 to Aug 1934. Construction is under way. Amber is a bigger gain in support than the average town, blue a smaller one.' }
  ];
  var view = 0, userTouched = false, adj = false;
  /* "same region": subtract each district's average, so a town is compared with its own district */
  var ADJ = {};
  ['e', 'p', 'v'].forEach(function (k) {
    var sum = {}, cnt = {}, out = new Array(N), i, d;
    for (i = 0; i < N; i++) { if (C[k][i] == null) continue; d = C.dist_id[i]; sum[d] = (sum[d] || 0) + C[k][i]; cnt[d] = (cnt[d] || 0) + 1; }
    for (i = 0; i < N; i++) out[i] = C[k][i] == null ? null : C[k][i] - sum[C.dist_id[i]] / cnt[C.dist_id[i]];
    ADJ[k] = out;
  });
  var val = function (k, i) { return (adj ? ADJ : C)[k][i]; };

  /* projection: equirectangular with cos(latitude) correction, fitted to the box */
  var LON0 = 5.9, LON1 = 22.9, LAT0 = 47.3, LAT1 = 55.3, KX = Math.cos(51.3 * Math.PI / 180);
  var W = 0, H = 0, S = 1, OX = 0, OY = 0, dpr = 1;
  var px = new Float32Array(N), py = new Float32Array(N), rad = new Float32Array(N);
  var hwCv = document.createElement('canvas');

  function layout() {
    var r = stage.getBoundingClientRect();
    W = Math.max(280, Math.round(r.width)); H = Math.max(260, Math.round(r.height));
    dpr = Math.min(window.devicePixelRatio || 1, 2);
    [cv, ov, hwCv].forEach(function (c) { c.width = Math.round(W * dpr); c.height = Math.round(H * dpr); });
    cv.style.width = ov.style.width = W + 'px'; cv.style.height = ov.style.height = H + 'px';
    var pad = W < 600 ? 14 : 28, bw = (LON1 - LON0) * KX, bh = LAT1 - LAT0;
    S = Math.min((W - 2 * pad) / bw, (H - 2 * pad) / bh);
    OX = (W - bw * S) / 2; OY = (H - bh * S) / 2;
    var k = Math.min(1, W / 900) * 0.35 + 0.65;
    for (var i = 0; i < N; i++) {
      px[i] = OX + (C.lon[i] - LON0) * KX * S;
      py[i] = OY + (LAT1 - C.lat[i]) * S;
      rad[i] = (1.05 + Math.max(0, Math.log(C.pop[i] / 2000) / Math.LN10) * 1.5) * k;
    }
    /* highways, drawn once: wide soft halo + thin bright core */
    var h = hwCv.getContext('2d');
    h.setTransform(dpr, 0, 0, dpr, 0, 0); h.clearRect(0, 0, W, H);
    h.lineJoin = h.lineCap = 'round';
    function path() {
      h.beginPath();
      HW.forEach(function (seg) {
        seg.forEach(function (p, j) {
          var x = OX + (p[0] - LON0) * KX * S, y = OY + (LAT1 - p[1]) * S;
          if (j) h.lineTo(x, y); else h.moveTo(x, y);
        });
      });
    }
    path(); h.strokeStyle = 'rgba(190,200,214,.06)'; h.lineWidth = 6 * k; h.stroke();
    path(); h.strokeStyle = 'rgba(190,200,214,.16)'; h.lineWidth = 3 * k; h.stroke();
    path(); h.strokeStyle = 'rgba(206,214,226,.92)'; h.lineWidth = 1.3 * k; h.stroke();
  }

  /* colour: rgba per town */
  var NEUTRAL = [84, 92, 104], AMBER = [255, 206, 50], TEAL = [70, 190, 240], PALE = [235, 232, 225], SLATE = [38, 44, 52];
  function mix(a, b, t) { return [a[0] + (b[0] - a[0]) * t, a[1] + (b[1] - a[1]) * t, a[2] + (b[2] - a[2]) * t]; }
  function colour(key, i) {
    if (key === 'dist') {
      var t = 1 - Math.min(C.dist[i] / 90, 1), c = mix(SLATE, PALE, Math.pow(t, 1.6));
      return [c[0], c[1], c[2], 0.35 + 0.6 * Math.pow(t, 1.2)];
    }
    var v = val(key, i);
    if (v == null) return [NEUTRAL[0], NEUTRAL[1], NEUTRAL[2], 0.3];
    var u = Math.max(-1, Math.min(1, v / (adj ? 1.2 : 1.8))), m = Math.pow(Math.abs(u), 0.85);
    var cc = mix(NEUTRAL, u >= 0 ? AMBER : TEAL, m);
    return [cc[0], cc[1], cc[2], 0.55 + 0.45 * m];
  }

  var from = new Float32Array(N * 4), to = new Float32Array(N * 4), cur = new Float32Array(N * 4);
  var delay = new Float32Array(N), hwFrom = 0, hwTo = 0, hwCur = 0, t0 = 0, DUR = 800, raf = 0;
  function target(vi, dst) {
    for (var i = 0; i < N; i++) { var c = colour(VIEWS[vi].key, i); dst[4 * i] = c[0]; dst[4 * i + 1] = c[1]; dst[4 * i + 2] = c[2]; dst[4 * i + 3] = c[3]; }
  }

  function draw() {
    ctx.setTransform(dpr, 0, 0, dpr, 0, 0); ctx.clearRect(0, 0, W, H);
    ctx.globalCompositeOperation = 'source-over'; ctx.globalAlpha = hwCur;
    ctx.drawImage(hwCv, 0, 0, W, H);
    ctx.globalAlpha = 1; ctx.globalCompositeOperation = 'lighter';
    for (var i = 0; i < N; i++) {
      var a = cur[4 * i + 3]; if (a < 0.01) continue;
      ctx.fillStyle = 'rgba(' + (cur[4 * i] | 0) + ',' + (cur[4 * i + 1] | 0) + ',' + (cur[4 * i + 2] | 0) + ',' + a.toFixed(2) + ')';
      ctx.beginPath(); ctx.arc(px[i], py[i], rad[i], 0, 6.2832); ctx.fill();
    }
    ctx.globalCompositeOperation = 'source-over';
  }
  function ease(t) { return t < 0.5 ? 2 * t * t : 1 - Math.pow(-2 * t + 2, 2) / 2; }
  function frame(now) {
    var done = true, el = now - t0;
    for (var i = 0; i < N; i++) {
      var p = Math.max(0, Math.min(1, (el - delay[i]) / DUR)); if (p < 1) done = false; p = ease(p);
      for (var k = 0; k < 4; k++) { var j = 4 * i + k; cur[j] = from[j] + (to[j] - from[j]) * p; }
    }
    var hp = ease(Math.min(1, el / DUR)); hwCur = hwFrom + (hwTo - hwFrom) * hp;
    draw();
    raf = done ? 0 : requestAnimationFrame(frame);
  }
  function go(stagger) {
    cancelAnimationFrame(raf);
    from.set(cur); target(view, to); hwFrom = hwCur; hwTo = VIEWS[view].hw;
    for (var i = 0; i < N; i++) delay[i] = stagger ? (C.lon[i] - LON0) / (LON1 - LON0) * 900 : 0;
    if (still) { cur.set(to); hwCur = hwTo; draw(); return; }
    t0 = performance.now(); raf = requestAnimationFrame(frame);
  }

  /* readout: raw averages near vs far (no controls) */
  function summary() {
    var k = VIEWS[view].key, s1 = 0, n1 = 0, s2 = 0, n2 = 0, near = 0;
    for (var i = 0; i < N; i++) {
      if (C.dist[i] < 25) near++;
      var v = k === 'dist' ? null : val(k, i); if (v == null) continue;
      if (C.dist[i] < 25) { s1 += v; n1++; } else { s2 += v; n2++; }
    }
    var f = function (v) { return (v < 0 ? MINUS : '+') + Math.abs(v).toFixed(2); };
    if (k === 'dist') read.innerHTML = '<b>' + near.toLocaleString('en') + '</b> of ' + N.toLocaleString('en') + ' towns lie within 25 km of a construction site.';
    else read.innerHTML = 'Average change, towns within 25 km: <b>' + f(s1 / n1) + '</b><br>All other towns: <b>' + f(s2 / n2) + '</b> <span class="u">(standard deviations, ' + (adj ? 'against each town\'s own district average' : 'raw, no controls') + ')</span>';
    note.textContent = adj && view > 0 ? 'Each town is compared with the average of its own district, as the district fixed effects in the regressions do. Regional gaps, like the blue in the west, drop out. Unlike the regressions, the map does not also hold town size, unemployment or the earlier vote fixed.' : VIEWS[view].note;
  }

  var LABELS = [['Closeness to the highways', 'bright = near a construction site'], ['Sep 1930 to Mar 1933', 'before building'], ['Mar to Nov 1933', 'little built yet'], ['Nov 1933 to Aug 1934', 'building under way']];
  var yearEl = document.getElementById('mapYear'), selEl = document.getElementById('mapSel');
  var pin = -1, hov = -1, playing = false, ptimer = 0;

  function setView(v, byUser) {
    if (byUser) setPlaying(false);
    view = v; btns.forEach(function (b, i) { b.setAttribute('aria-pressed', i === v ? 'true' : 'false'); });
    yearEl.innerHTML = '<b>' + LABELS[v][0] + '</b><span>' + LABELS[v][1] + '</span>';
    summary(); go(false); paint();
  }
  btns.forEach(function (b, i) { b.addEventListener('click', function () { setView(i, true); }); });
  var adjBtn = document.getElementById('mapAdj');
  adjBtn.addEventListener('click', function () {
    adj = !adj; adjBtn.setAttribute('aria-pressed', adj ? 'true' : 'false'); setPlaying(false);
    summary(); go(false); paint();
  });

  /* play: steps through the three periods, every 3 s */
  function setPlaying(on, once) {
    playing = on; clearTimeout(ptimer);
    playBtn.textContent = on ? '❚❚ Pause' : '▶ Play';
    playBtn.setAttribute('aria-pressed', on ? 'true' : 'false');
    if (on) step(once);
  }
  function step(once) {
    if (once && view === 3) { setPlaying(false); return; }
    setView(view === 0 || view === 3 ? 1 : view + 1, false);
    ptimer = setTimeout(function () { step(once); }, 3000);
  }
  playBtn.addEventListener('click', function () { userTouched = true; setPlaying(!playing); });

  /* a town: hover shows it, a click or tap pins it so it stays while the period changes */
  function nearest(x, y, max) {
    var best = -1, bd = max * max;
    for (var i = 0; i < N; i++) {
      var dx = px[i] - x, dy = py[i] - y, d = dx * dx + dy * dy - rad[i] * rad[i] * 0.5;
      if (d < bd) { bd = d; best = i; }
    }
    return best;
  }
  function sd(v) { return v == null ? 'n/a' : (v < 0 ? MINUS : '+') + Math.abs(v).toFixed(2); }
  function rgb(key, i) { var c = colour(key, i); return 'rgb(' + (c[0] | 0) + ',' + (c[1] | 0) + ',' + (c[2] | 0) + ')'; }
  function paint() {
    var i = pin >= 0 ? pin : hov;
    octx.setTransform(dpr, 0, 0, dpr, 0, 0); octx.clearRect(0, 0, W, H);
    if (pin >= 0) {
      var nm = names[pin] || 'Town in district ' + C.dist_id[pin];
      selEl.innerHTML = '<strong>' + nm + '</strong> <span class="u">' + C.dist[pin].toFixed(1) + ' km from a construction site, about ' + (Math.round(C.pop[pin] / 100) * 100).toLocaleString('en') + ' inhabitants</span><div class="seltri">' +
        ['e', 'p', 'v'].map(function (k, j) {
          return '<div' + (view === j + 1 ? ' class="on"' : '') + '><i style="background:' + rgb(k, pin) + '"></i><span>' + LABELS[j + 1][0].replace(' to ', ' to ') + '</span><b>' + sd(val(k, pin)) + '</b></div>';
        }).join('') + '</div>';
    } else selEl.innerHTML = '<span class="u">Click or tap a town to pin it. It stays in place while you change the period, so you can watch its colour change.</span>';
    if (i < 0) { tip.hidden = true; return; }
    octx.strokeStyle = '#ebe8e1'; octx.lineWidth = i === pin ? 2 : 1.2; octx.beginPath(); octx.arc(px[i], py[i], rad[i] + 4, 0, 6.2832); octx.stroke();
    var k = VIEWS[view].key, line = k === 'dist' ? '' : (adj ? '<br>Against district average: <b>' : '<br>Change against the average town: <b>') + sd(val(k, i)) + '</b>';
    tip.innerHTML = '<strong>' + (names[i] || 'Town in district ' + C.dist_id[i]) + '</strong><br>' + C.dist[i].toFixed(1) + ' km from a construction site' + line;
    tip.hidden = false;
    var tw = tip.offsetWidth, th = tip.offsetHeight, x = px[i] + 14, y = py[i] - th - 10;
    if (x + tw > W - 6) x = px[i] - tw - 14; if (y < 6) y = py[i] + 14; if (x < 6) x = 6;
    tip.style.transform = 'translate(' + Math.round(x) + 'px,' + Math.round(y) + 'px)';
  }
  var downX = 0, downY = 0;
  stage.addEventListener('pointermove', function (e) {
    if (e.pointerType === 'touch' || pin >= 0) return;
    var r = stage.getBoundingClientRect(), i = nearest(e.clientX - r.left, e.clientY - r.top, 16);
    if (i !== hov) { hov = i; paint(); }
  });
  stage.addEventListener('pointerleave', function (e) { if (e.pointerType !== 'touch' && hov >= 0) { hov = -1; paint(); } });
  stage.addEventListener('pointerdown', function (e) { downX = e.clientX; downY = e.clientY; });
  stage.addEventListener('pointerup', function (e) {
    if (Math.abs(e.clientX - downX) + Math.abs(e.clientY - downY) > 8) return;
    var r = stage.getBoundingClientRect(), i = nearest(e.clientX - r.left, e.clientY - r.top, e.pointerType === 'touch' ? 26 : 16);
    pin = i === pin ? -1 : i; hov = -1; find.value = pin >= 0 && names[pin] ? names[pin] : ''; paint();
  });

  /* search by name pins the town */
  var listed = false;
  find.addEventListener('focus', function () {
    if (listed) return; listed = true;
    var seen = {}, o = [];
    names.forEach(function (n) { if (n && !seen[n]) { seen[n] = 1; o.push('<option value="' + n.replace(/"/g, '&quot;') + '">'); } });
    list.innerHTML = o.join('');
  });
  function lookup() {
    var q = find.value.trim().toLowerCase(); if (!q) { pin = -1; paint(); return; }
    var hit = -1, best = 1e9;
    for (var i = 0; i < N; i++) {
      var n = names[i].toLowerCase(); if (!n) continue;
      var sc = n === q ? 0 : n.indexOf(q) === 0 ? 1 + n.length / 100 : n.indexOf(q) > -1 ? 2 + n.length / 100 : 1e9;
      if (sc < best || (sc === best && hit >= 0 && C.pop[i] > C.pop[hit])) { best = sc; hit = i; }
    }
    if (hit >= 0 && best < 1e9) { pin = hit; hov = -1; paint(); }
  }
  find.addEventListener('change', lookup);
  find.addEventListener('keydown', function (e) { if (e.key === 'Enter') lookup(); });

  /* start when it first scrolls into view, then step through the periods once */
  layout(); summary();
  yearEl.innerHTML = '<b>' + LABELS[0][0] + '</b><span>' + LABELS[0][1] + '</span>'; paint();
  cur.fill(0);
  var started = false;
  function start() {
    if (started) return; started = true;
    go(true);
    if (!still) setTimeout(function () { if (!userTouched) setPlaying(true, true); }, 2600);
  }
  if ('IntersectionObserver' in window) {
    new IntersectionObserver(function (es, ob) { if (es[0].isIntersecting) { ob.disconnect(); start(); } }, { threshold: 0.35 }).observe(stage);
  } else start();

  var rt = 0;
  function relayout() {
    layout();
    if (started) { if (!raf) draw(); } paint();
  }
  if (window.ResizeObserver) new ResizeObserver(function () { clearTimeout(rt); rt = setTimeout(relayout, 80); }).observe(stage);
})();
