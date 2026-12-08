(function () {
  'use strict';
  var D = window.DATA;
  var $ = function (s, r) { return (r || document).querySelector(s); };
  var $$ = function (s, r) { return Array.prototype.slice.call((r || document).querySelectorAll(s)); };
  var M = '−';
  var f = function (v, d) { d = d == null ? 3 : d; return (v < 0 ? M : '') + Math.abs(v).toFixed(d); };
  var pf = function (p) { return p < 0.001 ? 'p < 0.001' : 'p = ' + p.toFixed(p < 0.01 ? 3 : 2); };
  var lin = function (d0, d1, r0, r1) { return function (v) { return r0 + (v - d0) / (d1 - d0) * (r1 - r0); }; };
  var clamp = function (v, a, b) { return Math.max(a, Math.min(b, v)); };
  var L = 16, R = 16;

  function txt(x, y, s, o) {
    o = o || {};
    return '<text x="' + x.toFixed(1) + '" y="' + y.toFixed(1) + '" font-size="' + (o.size || 13) + '" text-anchor="' + (o.anchor || 'start') +
      '" fill="' + (o.fill || 'var(--concrete)') + '" font-weight="' + (o.weight || 400) + '"' +
      (o.family ? ' font-family="' + o.family + '"' : '') + '>' + s + '</text>';
  }
  var DISP = 'Barlow Condensed, Arial Narrow, sans-serif';

  function mount(sel, draw) {
    var el = $(sel), o = { el: el, s: {} };
    o.run = function () {
      var W = Math.max(290, Math.floor(el.clientWidth));
      el.innerHTML = draw(W, o.s);
    };
    if (window.ResizeObserver) { new ResizeObserver(o.run).observe(el); }
    o.run();
    return o;
  }
  function svg(W, H, inner) {
    return '<svg viewBox="0 0 ' + W + ' ' + H + '" width="' + W + '" height="' + H + '" aria-hidden="true">' + inner + '</svg>';
  }
  function grid(x, ticks, y0, y1, labelY, fmt) {
    return ticks.map(function (v) {
      return '<line x1="' + x(v).toFixed(1) + '" x2="' + x(v).toFixed(1) + '" y1="' + y0 + '" y2="' + y1 + '" stroke="' + (v === 0 ? 'var(--ash)' : 'var(--kerb)') + '" stroke-width="1"/>' +
        txt(x(v), labelY, fmt(v), { size: 12, anchor: 'middle', fill: 'var(--ash)' });
    }).join('');
  }
  function ci(x, cy, lo, hi, color, w) {
    return '<line x1="' + x(lo).toFixed(1) + '" x2="' + x(hi).toFixed(1) + '" y1="' + cy + '" y2="' + cy + '" stroke="' + color + '" stroke-width="' + (w || 3) + '" stroke-linecap="round"/>';
  }

  /* hero number from the data */
  (function () {
    var pp = D.t3.map(function (r) { return Math.abs(r.pp); });
    $('#heroNum').textContent = Math.min.apply(null, pp).toFixed(1) + ' to ' + Math.max.apply(null, pp).toFixed(1);
  })();

  function fade(o, hi) {
    o.s.hi = hi;
    $$('[data-o]', o.el).forEach(function (g) { g.style.opacity = hi === -1 || hi === +g.dataset.o ? 1 : 0.22; });
  }

  /* Chapter 1: three periods */
  var periods = ['Sep 1930 to Mar 1933', 'Mar 1933 to Nov 1933', 'Nov 1933 to Aug 1934'];
  var tags = ['before building', 'little built yet', 'building under way'];
  var A = mount('#plotA', function (W, s) {
    var hi = s.hi == null ? -1 : s.hi, P = window.F5PTS || [], ph = 88, gap = 54, H = 3 * (ph + gap) + 30;
    var xs = [].concat.apply([], P.map(function (p) { return p.map(function (q) { return q[0]; }); }));
    var x = lin(Math.min.apply(null, xs) - 3, Math.max.apply(null, xs) + 3, L + 6, W - R);
    var out = '';
    D.fig5.forEach(function (r, i) {
      var pts = P[i] || [], top = 8 + i * (ph + gap) + 24, y = lin(0.24, -0.24, top, top + ph);
      var on = hi === -1 || hi === i, col = i === 2 ? 'var(--paint)' : 'var(--ash)', per = r.slope * 100;
      var mx = 0, my = 0; pts.forEach(function (q) { mx += q[0] / pts.length; my += q[1] / pts.length; });
      var xa = Math.min.apply(null, pts.map(function (q) { return q[0]; })), xb = Math.max.apply(null, pts.map(function (q) { return q[0]; }));
      var yAt = function (kmv) { return y(my + r.slope * (kmv - mx)); };
      out += '<g data-o="' + i + '" style="opacity:' + (on ? 1 : 0.22) + '"><title>' + periods[i] + ': slope ' + f(per, 2) + ' per 100 km, ' + pf(r.p) + '</title>' +
        txt(L, top - 12, periods[i], { size: 15, weight: 600 }) +
        txt(W - R, top - 12, tags[i], { size: 12, anchor: 'end', fill: 'var(--ash)' }) +
        '<line x1="' + L + '" x2="' + (W - R) + '" y1="' + y(0).toFixed(1) + '" y2="' + y(0).toFixed(1) + '" stroke="var(--kerb)" stroke-width="1"/>';
      pts.forEach(function (q) { out += '<circle cx="' + x(q[0]).toFixed(1) + '" cy="' + y(q[1]).toFixed(1) + '" r="3.6" fill="' + col + '" fill-opacity="' + (i === 2 ? 0.9 : 0.6) + '"/>'; });
      out += '<line x1="' + x(xa).toFixed(1) + '" x2="' + x(xb).toFixed(1) + '" y1="' + yAt(xa).toFixed(1) + '" y2="' + yAt(xb).toFixed(1) + '" stroke="' + (i === 2 ? 'var(--concrete)' : 'var(--ash)') + '" stroke-width="2.2" stroke-linecap="round"/>' +
        txt(W - R, top + ph + 16, 'slope ' + f(per, 2) + ' per 100 km, ' + pf(r.p), { size: 12, anchor: 'end', fill: i === 2 ? 'var(--paint)' : 'var(--ash)', weight: i === 2 ? 600 : 400 }) +
        '</g>';
    });
    out += txt(L, H - 4, '← nearer a construction site', { size: 12, fill: 'var(--ash)' });
    out += txt(W - R, H - 4, 'farther →', { size: 12, anchor: 'end', fill: 'var(--ash)' });
    return svg(W, H, out);
  });

  /* Chapter 2: specifications */
  var specNames = ['Distance only', '+ town size, unemployment, earlier vote', '+ district fixed effects', '+ religion, class, industry'];
  var B = mount('#plotB', function (W, s) {
    var k = s.k == null ? 0 : s.k, H = 14 + 4 * 62 + 46;
    var x = lin(-0.14, 0.02, L, W - R);
    var out = grid(x, [-0.12, -0.09, -0.06, -0.03, 0], 8, H - 36, H - 18, function (v) { return f(v, 2); });
    D.t3.forEach(function (r, i) {
      var cy = 14 + i * 62 + 42, on = i === k, col = on ? 'var(--paint)' : 'var(--ash)';
      out += '<g data-k="' + i + '" opacity="' + (on ? 1 : 0.4) + '" style="cursor:pointer"><title>' + specNames[i] + ': ' + f(r.beta, 4) + ' (SE ' + r.se.toFixed(4) + '), adjusted R squared ' + r.adjR2.toFixed(3) + '</title>' +
        '<rect x="0" y="' + (cy - 38) + '" width="' + W + '" height="62" fill="transparent"/>' +
        txt(L, cy - 24, specNames[i], { size: 13, weight: on ? 600 : 400 }) +
        txt(W - R, cy - 24, 'Adj. R² ' + Math.round(r.adjR2 * 100) + '%', { size: 12, anchor: 'end', fill: 'var(--ash)' }) +
        ci(x, cy, r.beta - 1.96 * r.se, r.beta + 1.96 * r.se, col) +
        '<circle cx="' + x(r.beta).toFixed(1) + '" cy="' + cy + '" r="' + (on ? 7 : 5) + '" fill="' + col + '"/>' +
        txt(x(r.beta), cy + 22, f(r.beta, 3), { size: 13, anchor: 'middle', weight: 600, fill: col }) + '</g>';
    });
    return svg(W, H, out);
  });
  function updateKm() {
    var t = +$('#km').value, km = Math.pow(100, t / 100), k = B.s.k || 0, r = D.t3[k];
    $('#kmOut').textContent = (km < 10 ? km.toFixed(1) : Math.round(km)) + ' km';
    if (t >= 100) { $('#kmRes').innerHTML = 'At 100 km the town is the reference point, so the difference is zero.'; return; }
    var gain = Math.abs(r.pp) * (1 - t / 100), rel = 1.96 * r.se / Math.abs(r.beta);
    $('#kmRes').innerHTML = 'A town <b>' + (km < 10 ? km.toFixed(1) : Math.round(km)) + ' km</b> from a construction site gained about <b>' + gain.toFixed(1) +
      ' points</b> more vote share than a town 100 km away (95% range ' + (gain * (1 - rel)).toFixed(1) + ' to ' + (gain * (1 + rel)).toFixed(1) + '). Based on: ' + specNames[k].toLowerCase() + '.';
  }
  function setK(k) {
    B.s.k = k;
    $$('.tabs [data-k]').forEach(function (b) { b.setAttribute('aria-pressed', String(+b.dataset.k === k)); });
    B.run(); updateKm();
  }
  $$('.tabs [data-k]').forEach(function (b) { b.addEventListener('click', function () { setK(+b.dataset.k); }); });
  $('#plotB').addEventListener('click', function (e) { var g = e.target.closest('[data-k]'); if (g) setK(+g.dataset.k); });
  $('#km').addEventListener('input', updateKm);
  updateKm();

  /* Chapter 3: OLS versus IV */
  var C = mount('#plotC', function (W, s) {
    var hi = s.hi == null ? -1 : s.hi, H = 2 * 112 + 54;
    var x = lin(-0.2, 0.03, L, W - R);
    var out = grid(x, [-0.15, -0.1, -0.05, 0], 8, H - 38, H - 20, function (v) { return f(v, 2); });
    var rows = [['Basic controls', D.key[0].ols, D.t5[5]], ['All controls and district effects', D.key[1].ols, D.t5[6]]];
    rows.forEach(function (r, i) {
      var y0 = 8 + i * 112, iv = r[2], op = hi === -1 || hi === i ? 1 : 0.25;
      out += '<g data-o="' + i + '" style="opacity:' + op + '"><title>' + r[0] + ': IV ' + f(iv.beta, 3) + ' (SE ' + iv.se.toFixed(3) + '), OLS ' + f(r[1], 3) + '</title>' +
        txt(L, y0 + 16, r[0], { size: 14, weight: 600 }) +
        txt(clamp(x(iv.beta), L + 50, W - R - 50), y0 + 40, 'IV ' + f(iv.beta, 3), { size: 14, anchor: 'middle', weight: 600, fill: 'var(--paint)' }) +
        ci(x, y0 + 54, iv.beta - 1.96 * iv.se, iv.beta + 1.96 * iv.se, 'var(--paint)') +
        '<circle cx="' + x(iv.beta).toFixed(1) + '" cy="' + (y0 + 54) + '" r="7" fill="var(--paint)"/>' +
        '<circle cx="' + x(r[1]).toFixed(1) + '" cy="' + (y0 + 84) + '" r="6" fill="none" stroke="var(--signal)" stroke-width="3"/>' +
        txt(x(r[1]) + 12, y0 + 89, 'OLS ' + f(r[1], 3), { size: 14, weight: 600, fill: 'var(--signal)' }) + '</g>';
    });
    return svg(W, H, out);
  });
  function updateC() {
    var i = C.s.hi == null || C.s.hi < 0 ? 0 : C.s.hi, t5 = D.t5;
    var cards = [
      ['First stage F', Math.round(t5[3 + i].F).toString().replace(/\B(?=(\d{3})+$)/g, ','), 'Above 10 is the usual rule of thumb for a strong instrument.'],
      ['Placebo, earlier votes', t5[2].beta.toFixed(4), 'Standard error ' + t5[2].se.toFixed(4) + '. No effect before construction.'],
      ['Instrument on later votes', f(t5[i].beta, 3), 'Standard error ' + t5[i].se.toFixed(3) + '. Negative, as the road effect predicts.']
    ];
    $('#checksC').innerHTML = cards.map(function (c) { return '<div class="check-card">' + c[0] + '<strong>' + c[1] + '</strong>' + c[2] + '</div>'; }).join('');
  }
  function setH(h) {
    fade(C, h);
    $$('.tabs [data-h]').forEach(function (b) { b.setAttribute('aria-pressed', String(+b.dataset.h === h)); });
    updateC();
  }
  $$('.tabs [data-h]').forEach(function (b) { b.addEventListener('click', function () { setH(+b.dataset.h); }); });
  updateC();

  /* Chapter 4: jobs or propaganda */
  function wrap(str, n) {
    var words = str.split(' '), lines = [], cur = '';
    words.forEach(function (w) { if ((cur + ' ' + w).trim().length > n) { lines.push(cur); cur = w; } else { cur = (cur + ' ' + w).trim(); } });
    if (cur) lines.push(cur);
    return lines;
  }
  var Dm = mount('#plotD', function (W, s) {
    var hi = s.hi == null ? -1 : s.hi, H = 320;
    var bw = Math.min(180, W * 0.34), bh = 78, yA = H - bh - 16;
    var A_ = { x: L, y: yA }, C_ = { x: W - R - bw, y: yA }, B_ = { x: (W - bw) / 2, y: 12 };
    var a = D.a4;
    function box(p, label, color) {
      var lines = wrap(label, Math.floor(bw / 7.4)), y = p.y + bh / 2 - (lines.length - 1) * 9 + 5;
      return '<rect x="' + p.x + '" y="' + p.y + '" width="' + bw + '" height="' + bh + '" rx="6" fill="var(--asphalt)" stroke="' + color + '" stroke-width="2"/>' +
        lines.map(function (l, i) { return txt(p.x + bw / 2, y + i * 18, l, { size: 14, anchor: 'middle', weight: 600 }); }).join('');
    }
    function chip(cx, cy, head, num, color) {
      return '<rect x="' + (cx - 29) + '" y="' + (cy - 21) + '" width="58" height="42" rx="5" fill="var(--tarmac)" stroke="' + color + '" stroke-width="1.5"/>' +
        txt(cx, cy - 3, head, { size: 17, anchor: 'middle', weight: 700, fill: color, family: DISP }) +
        txt(cx, cy + 14, num, { size: 12, anchor: 'middle', fill: 'var(--ash)' });
    }
    function edge(x1, y1, x2, y2, color, w, dash, marker, idx) {
      return '<line x1="' + x1.toFixed(1) + '" y1="' + y1.toFixed(1) + '" x2="' + x2.toFixed(1) + '" y2="' + y2.toFixed(1) + '" stroke="' + color + '" stroke-width="' + w + '"' + (dash ? ' stroke-dasharray="7 6"' : '') + ' marker-end="url(#' + marker + ')" data-o="' + idx + '" style="opacity:' + op(idx) + '"/>';
    }
    var op = function (i) { return hi === -1 || hi === i ? 1 : 0.2; };
    var defs = '<defs>' + [['aP', 'var(--paint)'], ['aS', 'var(--signal)'], ['aG', 'var(--ash)']].map(function (m) {
      return '<marker id="' + m[0] + '" viewBox="0 0 10 10" refX="9" refY="5" markerWidth="7" markerHeight="7" orient="auto-start-reverse"><path d="M0 0L10 5L0 10z" fill="' + m[1] + '"/></marker>';
    }).join('') + '</defs>';
    var ax = A_.x + bw / 2, cx = C_.x + bw / 2, bxl = B_.x + bw * 0.25, bxr = B_.x + bw * 0.75, by = B_.y + bh;
    var out = defs +
      edge(A_.x + bw + 2, yA + bh / 2, C_.x - 6, yA + bh / 2, 'var(--paint)', 4, false, 'aP', 2) +
      edge(bxr, by + 2, cx, yA - 6, 'var(--signal)', 3, false, 'aS', 0) +
      edge(ax, yA - 2, bxl, by + 6, 'var(--ash)', 2.5, true, 'aG', 1) +
      '<g id="wk"></g>' +
      '<g data-o="2" style="opacity:' + op(2) + '"><title>Highway proximity to votes: see chapters 1 to 3</title>' + chip(W / 2, yA + bh / 2, 'Yes', 'ch. 1 to 3', 'var(--paint)') + '</g>' +
      '<g data-o="0" style="opacity:' + op(0) + '"><title>' + a[0].label + ': ' + f(a[0].beta, 3) + ' (SE ' + a[0].se.toFixed(3) + '), ' + pf(a[0].p) + '</title>' + chip((bxr + cx) / 2 + 4, (by + yA) / 2, 'Yes', f(a[0].beta, 2), 'var(--signal)') + '</g>' +
      '<g data-o="1" style="opacity:' + op(1) + '"><title>' + a[1].label + ': ' + f(a[1].beta, 5) + ' (SE ' + a[1].se.toFixed(5) + '), ' + pf(a[1].p) + '</title>' + chip((ax + bxl) / 2 - 4, (by + yA) / 2, 'No', f(a[1].beta, 4), 'var(--ash)') + '</g>' +
      box(A_, 'Closer to a highway under construction', 'var(--paint)') +
      box(B_, 'Change in unemployment', 'var(--ash)') +
      box(C_, 'Support for the regime rises more', 'var(--paint)');
    s.geo = [
      { x1: bxr, y1: by + 2, x2: cx, y2: yA - 6 },
      { x1: ax, y1: yA - 2, x2: bxl, y2: by + 6 },
      { x1: A_.x + bw + 2, y1: yA + bh / 2, x2: C_.x - 6, y2: yA + bh / 2 }
    ];
    return svg(W, H, out);
  });

  /* Workers on the arrows: dots walk along each link. How many make it across shows whether the link is there. */
  (function () {
    var cfg = [
      { n: 8, v: 0.17, col: 'var(--signal)', leak: false },
      { n: 5, v: 0.13, col: 'var(--concrete)', leak: true },
      { n: 10, v: 0.21, col: 'var(--paint)', leak: false }
    ];
    var calm = window.matchMedia('(prefers-reduced-motion: reduce)').matches, seen = true, raf = 0;
    function frame(now) {
      raf = 0;
      var g = $('#wk', Dm.el), geo = Dm.s.geo;
      if (g && geo) {
        if (g.getAttribute('data-n') !== '1') {
          g.setAttribute('data-n', '1');
          g.innerHTML = cfg.map(function (c, e) {
            var h = ''; for (var i = 0; i < c.n; i++) h += '<circle r="4.2" fill="' + c.col + '" data-e="' + e + '" data-i="' + i + '"/>';
            return h;
          }).join('');
        }
        var hi = Dm.s.hi == null ? -1 : Dm.s.hi, t = now / 1000;
        Array.prototype.forEach.call(g.children, function (c) {
          var e = +c.getAttribute('data-e'), i = +c.getAttribute('data-i'), k = cfg[e], q = geo[e];
          var p = calm ? (i + 0.5) / k.n : ((i / k.n) + t * k.v) % 1;
          var a = Math.min(1, p / 0.08, (1 - p) / 0.08);
          if (k.leak) a = Math.max(0, Math.min(1, (0.5 - p) / 0.25)) * Math.min(1, p / 0.06);
          a *= hi === -1 || hi === e ? 1 : 0.12;
          c.setAttribute('cx', (q.x1 + (q.x2 - q.x1) * p).toFixed(1));
          c.setAttribute('cy', (q.y1 + (q.y2 - q.y1) * p).toFixed(1));
          c.setAttribute('opacity', a.toFixed(2));
        });
      }
      if (!calm && seen && !document.hidden) raf = requestAnimationFrame(frame);
    }
    function kick() { if (!raf) raf = requestAnimationFrame(frame); }
    if ('IntersectionObserver' in window) new IntersectionObserver(function (es) { seen = es[0].isIntersecting; if (seen) kick(); }, { threshold: 0.1 }).observe(Dm.el);
    document.addEventListener('visibilitychange', kick);
    if (window.ResizeObserver) new ResizeObserver(kick).observe(Dm.el);
    kick();
  })();

  /* Chapter 5: leave one district out */
  var names = { '49': 'Chemnitz area', '22': 'Münster' };
  var dn = function (d) { return names[d] ? 'District ' + d + ' (' + names[d] + ')' : 'District ' + d; };
  var loo = D.loo.slice().sort(function (a, b) { return a.beta - b.beta; });
  var full = D.t3[3];
  var E = mount('#plotE', function (W, s) {
    var sel = s.sel, H = 280, Lm = 48, top = 24, bot = H - 52, n = loo.length;
    var y = lin(0.005, -0.065, top, bot);
    var xr = function (i) { return Lm + (i + 0.5) / n * (W - Lm - R); };
    var r = clamp((W - Lm - R) / n / 2 - 0.4, 2.5, 5);
    var lo = full.beta - 1.96 * full.se, hi = full.beta + 1.96 * full.se;
    var out = '<rect x="' + Lm + '" y="' + y(hi).toFixed(1) + '" width="' + (W - Lm - R) + '" height="' + (y(lo) - y(hi)).toFixed(1) + '" fill="var(--signal)" opacity=".12"/>';
    [-0.06, -0.04, -0.02, 0].forEach(function (v) {
      out += '<line x1="' + Lm + '" x2="' + (W - R) + '" y1="' + y(v).toFixed(1) + '" y2="' + y(v).toFixed(1) + '" stroke="' + (v === 0 ? 'var(--ash)' : 'var(--kerb)') + '"/>' +
        txt(Lm - 8, y(v) + 4, f(v, 2), { size: 12, anchor: 'end', fill: 'var(--ash)' });
    });
    out += txt(W - R, y(0) - 6, 'no effect', { size: 12, anchor: 'end', fill: 'var(--ash)' });
    out += '<line x1="' + Lm + '" x2="' + (W - R) + '" y1="' + y(full.beta).toFixed(1) + '" y2="' + y(full.beta).toFixed(1) + '" stroke="var(--signal)" stroke-width="2" stroke-dasharray="6 5"/>';
    out += txt(W - R - 4, y(lo) - 8, 'All districts ' + f(full.beta, 3) + ', 95% range shaded', { size: 12, anchor: 'end', fill: 'var(--signal)', weight: 600 });
    loo.forEach(function (d, i) {
      var on = d.d === sel;
      out += '<g data-d="' + d.d + '" style="cursor:pointer"><title>' + dn(d.d) + ' left out: ' + f(d.beta, 4) + ', ' + pf(d.p) + '</title>' +
        '<circle cx="' + xr(i).toFixed(1) + '" cy="' + y(d.beta).toFixed(1) + '" r="' + (r + 4) + '" fill="transparent"/>' +
        '<circle cx="' + xr(i).toFixed(1) + '" cy="' + y(d.beta).toFixed(1) + '" r="' + (on ? r + 2.5 : r) + '" fill="' + (on ? 'var(--paint)' : 'var(--ash)') + '" fill-opacity="' + (on ? 1 : 0.8) + '"' + (on ? ' stroke="var(--concrete)" stroke-width="2"' : '') + '/></g>';
      if (on) { out += txt(clamp(xr(i), Lm + 40, W - R - 40), y(d.beta) - 14, dn(d.d), { size: 12, anchor: 'middle', weight: 600, fill: 'var(--paint)' }); }
    });
    out += txt(Lm + (W - Lm - R) / 2, H - 22, '71 districts, sorted by estimate', { size: 12, anchor: 'middle', fill: 'var(--ash)' });
    out += txt(Lm + (W - Lm - R) / 2, H - 6, 'Height: coefficient without that district', { size: 12, anchor: 'middle', fill: 'var(--ash)' });
    return svg(W, H, out);
  });
  var sel = $('#distSel');
  D.loo.slice().sort(function (a, b) { return +a.d - +b.d; }).forEach(function (d) {
    var o = document.createElement('option'); o.value = d.d; o.textContent = dn(d.d); sel.appendChild(o);
  });
  function setD(d) {
    E.s.sel = d; sel.value = d;
    var r = D.loo.filter(function (x) { return x.d === d; })[0];
    $('#jumpNeg').setAttribute('aria-pressed', String(d === loo[0].d));
    $('#jumpZero').setAttribute('aria-pressed', String(d === loo[loo.length - 1].d));
    $('#looRes').innerHTML = '<b>' + dn(d) + ' left out:</b> coefficient <b>' + f(r.beta, 4) + '</b> (SE ' + r.se.toFixed(4) + ', ' + pf(r.p) + ', ' + r.N.toLocaleString('en-US') + ' towns). Full sample: ' + f(full.beta, 4) + '.' + (r.p >= 0.05 ? ' <b>Not significant at the 5% level.</b>' : '');
    E.run();
  }
  sel.addEventListener('change', function () { setD(sel.value); });
  $('#jumpNeg').addEventListener('click', function () { setD(loo[0].d); });
  $('#jumpZero').addEventListener('click', function () { setD(loo[loo.length - 1].d); });
  $('#plotE').addEventListener('click', function (e) { var c = e.target.closest('[data-d]'); if (c) setD(c.dataset.d); });
  (function () {
    var neg = loo.filter(function (d) { return d.beta < 0; }).length, s5 = loo.filter(function (d) { return d.p < 0.05; }).length, s1 = loo.filter(function (d) { return d.p < 0.01; }).length;
    var lo = loo[loo.length - 1], hi = loo[0];
    $('#looSummary').innerHTML = '<b>What we find.</b> All ' + neg + ' estimates stay negative, and ' + s5 + ' are significant at the 5% level (' + s1 + ' at 1%). The exception is the ' + names[lo.d] +
      ' district: without it the coefficient falls to ' + f(lo.beta, 3) + ' (' + pf(lo.p) + '). Without the ' + names[hi.d] + ' it grows to ' + f(hi.beta, 3) + '.';
    setD(lo.d);
  })();

  /* Replication scorecard */
  (function () {
    var T3 = ['Distance only', '+ basic controls', '+ district effects', '+ all controls'];
    var T5 = ['Reduced form, basic controls', 'Reduced form, all controls', 'Placebo on earlier votes', 'First stage, basic controls', 'First stage, all controls', 'IV, basic controls', 'IV, all controls'];
    var rows = [];
    D.t3.forEach(function (r, i) { rows.push(['Table 3A, col ' + (i + 1) + ': ' + T3[i], r]); });
    D.t5.forEach(function (r, i) { rows.push(['Table 5, col ' + (i + 1) + ': ' + T5[i], r]); });
    D.a4.forEach(function (r) { rows.push(['Table ' + r.label, r]); });
    var fm = function (v, d) { return (v < 0 ? M : '') + String(Math.abs(Number(v.toPrecision(d)))); };
    $('#scoreTable tbody').innerHTML = rows.map(function (r) {
      return '<tr><td>' + r[0] + '</td><td class="r">' + fm(r[1].paper, 4) + '</td><td class="r">' + fm(r[1].beta, 4) + '</td><td class="r ok">' + (r[1].ok ? 'yes' : 'no') + '</td></tr>';
    }).join('');
    var ok = rows.filter(function (r) { return r[1].ok; }).length;
    $('#matchSummary').textContent = ok + ' of ' + rows.length + ' coefficients match the paper to the number of digits it reports.';
  })();

  /* Scroll-driven steps (wide screens only) and nav */
  var wide = window.matchMedia('(min-width: 900px)');
  var wired = [];
  function wire(id, fn) {
    var steps = $$('#' + id + ' .step');
    wired.push({ sec: $('#' + id), steps: steps, ps: steps.map(function (s) { return s.querySelector('p'); }), fn: fn, last: -1 });
  }
  function updateSteps() {
    wired.forEach(function (w) {
      var r = w.sec.getBoundingClientRect();
      if (r.bottom < 0 || r.top > innerHeight) return;
      var idx = 0;
      w.ps.forEach(function (p, i) { if (p.getBoundingClientRect().top <= innerHeight * 0.5) idx = i; });
      if (idx === w.last) return;
      w.last = idx;
      w.steps.forEach(function (s, i) { s.classList.toggle('on', i === idx); });
      if (wide.matches) w.fn(w.steps[idx]);
    });
  }
  wire('timing', function (st) { fade(A, +st.dataset.hi); });
  wire('size', function (st) { setK(+st.dataset.spec); });
  wire('cause', function (st) { setH(+st.dataset.hi); });
  wire('why', function (st) { fade(Dm, +st.dataset.hi); });
  wire('stress', function () {});

  var nav = $('#nav'), links = $$('.links a'), secs = links.map(function (a) { return $(a.getAttribute('href')); });
  var tick = false;
  function onScroll() {
    tick = false;
    var max = document.documentElement.scrollHeight - innerHeight;
    nav.style.setProperty('--p', (max > 0 ? Math.min(100, scrollY / max * 100) : 0).toFixed(1) + '%');
    updateSteps();
    var cur = -1;
    secs.forEach(function (s, i) { if (s && s.getBoundingClientRect().top < 140) cur = i; });
    links.forEach(function (a, i) { a.classList.toggle('on', i === cur); });
  }
  addEventListener('scroll', function () { if (!tick) { tick = true; requestAnimationFrame(onScroll); } }, { passive: true });
  onScroll();
})();
