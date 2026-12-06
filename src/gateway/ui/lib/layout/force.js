'use strict';
Cart.lib = Cart.lib || {};
var L = Cart.lib.layout = Cart.lib.layout || {};

var raf = typeof requestAnimationFrame === 'function' ? function (f) { return requestAnimationFrame(f); }
  : function (f) { return setTimeout(function () { f(now()); }, 16); };
var caf = typeof cancelAnimationFrame === 'function' ? function (id) { cancelAnimationFrame(id); } : function (id) { clearTimeout(id); };
function now() { return typeof performance !== 'undefined' && performance.now ? performance.now() : Date.now(); }

function hashSeed(s) {
  var h = 2166136261;
  s = String(s);
  for (var i = 0; i < s.length; i++) { h ^= s.charCodeAt(i); h = Math.imul(h, 16777619); }
  return h >>> 0;
}

function rng(seed) {
  var a = (typeof seed === 'number' ? seed : hashSeed(seed)) >>> 0;
  return function () {
    a = (a + 0x6D2B79F5) >>> 0;
    var t = a;
    t = Math.imul(t ^ (t >>> 15), t | 1);
    t ^= t + Math.imul(t ^ (t >>> 7), t | 61);
    return ((t ^ (t >>> 14)) >>> 0) / 4294967296;
  };
}

var DEFAULTS = {
  seed: 'cart', charge: -180, linkDistance: 70, linkStrength: null, gravity: 0.04, collidePad: 3,
  collideStrength: 0.7, theta: 0.9, distanceMin: 1, alphaMin: 0.003, alphaDecay: null, velocityDecay: 0.4,
  barnesHutAbove: 300, initialRadius: 12, frameBudget: 10, radius: 8
};

function Quad(x0, y0, s) {
  this.x0 = x0; this.y0 = y0; this.s = s;
  this.m = 0; this.cx = 0; this.cy = 0;
  this.bodies = null; this.kids = null;
}

function buildTree(n, X, Y) {
  var x0 = Infinity, y0 = Infinity, x1 = -Infinity, y1 = -Infinity;
  for (var i = 0; i < n; i++) {
    if (X[i] < x0) x0 = X[i]; if (X[i] > x1) x1 = X[i];
    if (Y[i] < y0) y0 = Y[i]; if (Y[i] > y1) y1 = Y[i];
  }
  var root = new Quad(x0 - 1, y0 - 1, Math.max(x1 - x0, y1 - y0) + 2);
  function place(q, j, x, y, depth) {
    var half = q.s / 2;
    var east = x >= q.x0 + half ? 1 : 0, south = y >= q.y0 + half ? 1 : 0, k = east + 2 * south;
    var c = q.kids[k] || (q.kids[k] = new Quad(q.x0 + east * half, q.y0 + south * half, half));
    insert(c, j, x, y, depth + 1);
  }
  function insert(q, j, x, y, depth) {
    q.cx = (q.cx * q.m + x) / (q.m + 1);
    q.cy = (q.cy * q.m + y) / (q.m + 1);
    q.m += 1;
    if (!q.kids) {
      if (!q.bodies) { q.bodies = [j]; return; }
      if (depth >= 24) { q.bodies.push(j); return; }
      var old = q.bodies;
      q.bodies = null;
      q.kids = [null, null, null, null];
      for (var k = 0; k < old.length; k++) place(q, old[k], X[old[k]], Y[old[k]], depth);
    }
    place(q, j, x, y, depth);
  }
  for (var b = 0; b < n; b++) insert(root, b, X[b], Y[b], 0);
  return root;
}

function create(nodes, links, options) {
  var o = Object.assign({}, DEFAULTS, options || {});
  var n = nodes.length;
  var X = new Float64Array(n), Y = new Float64Array(n), VX = new Float64Array(n), VY = new Float64Array(n);
  var FX = new Float64Array(n), FY = new Float64Array(n), R = new Float64Array(n);
  var count = new Int32Array(n);
  var rand = rng(o.seed);
  var alpha = o.alpha === undefined ? 1 : o.alpha, alphaTarget = 0;
  var alphaDecay = o.alphaDecay || 1 - Math.pow(o.alphaMin, 1 / 300);
  var theta2 = o.theta * o.theta, dmin2 = o.distanceMin * o.distanceMin;
  var ls = [];
  var frame = null, onFrame = null, onEnd = null;

  links.forEach(function (l) {
    if (l.source === l.target || l.source < 0 || l.target < 0 || l.source >= n || l.target >= n) return;
    count[l.source]++; count[l.target]++;
    ls.push(l);
  });
  var LS = new Int32Array(ls.length), LT = new Int32Array(ls.length), LD = new Float64Array(ls.length),
    LK = new Float64Array(ls.length), LB = new Float64Array(ls.length);
  ls.forEach(function (l, k) {
    LS[k] = l.source; LT[k] = l.target;
    LD[k] = l.distance || o.linkDistance;
    LK[k] = l.strength || o.linkStrength || 1 / Math.min(count[l.source], count[l.target]);
    LB[k] = count[l.source] / (count[l.source] + count[l.target]);
  });

  var placed = new Uint8Array(n);
  for (var i = 0; i < n; i++) {
    var nd = nodes[i];
    R[i] = nd.r || o.radius;
    FX[i] = isFinite(nd.fx) ? nd.fx : NaN;
    FY[i] = isFinite(nd.fy) ? nd.fy : NaN;
    if (isFinite(nd.x) && isFinite(nd.y)) { X[i] = nd.x; Y[i] = nd.y; placed[i] = 1; }
    if (!isNaN(FX[i])) { X[i] = FX[i]; Y[i] = FY[i]; placed[i] = 1; }
  }
  var anyPlaced = false;
  for (i = 0; i < n; i++) if (placed[i]) { anyPlaced = true; break; }
  var golden = Math.PI * (3 - Math.sqrt(5)), spiral = 0;
  for (var pass = 0; pass < 2; pass++) {
    for (var k = 0; k < ls.length; k++) {
      var a = LS[k], b = LT[k];
      if (placed[a] === 1 && !placed[b]) { X[b] = X[a] + (rand() - 0.5) * LD[k]; Y[b] = Y[a] + (rand() - 0.5) * LD[k]; placed[b] = 2; }
      else if (placed[b] === 1 && !placed[a]) { X[a] = X[b] + (rand() - 0.5) * LD[k]; Y[a] = Y[b] + (rand() - 0.5) * LD[k]; placed[a] = 2; }
    }
    if (!anyPlaced) break;
    for (i = 0; i < n; i++) if (placed[i] === 2) placed[i] = 1;
  }
  for (i = 0; i < n; i++) {
    if (placed[i]) continue;
    var radius = o.initialRadius * Math.sqrt(0.5 + spiral), angle = spiral * golden;
    spiral++;
    X[i] = radius * Math.cos(angle) + (rand() - 0.5);
    Y[i] = radius * Math.sin(angle) + (rand() - 0.5);
  }

  function forceLinks() {
    for (var k = 0; k < LS.length; k++) {
      var s = LS[k], t = LT[k];
      var dx = X[t] + VX[t] - X[s] - VX[s], dy = Y[t] + VY[t] - Y[s] - VY[s];
      if (dx === 0 && dy === 0) { dx = (rand() - 0.5) * 1e-6; dy = (rand() - 0.5) * 1e-6; }
      var l = Math.sqrt(dx * dx + dy * dy);
      l = (l - LD[k]) / l * alpha * LK[k];
      dx *= l; dy *= l;
      VX[t] -= dx * LB[k]; VY[t] -= dy * LB[k];
      VX[s] += dx * (1 - LB[k]); VY[s] += dy * (1 - LB[k]);
    }
  }

  function chargeBrute(k) {
    for (var i = 0; i < n; i++) {
      for (var j = i + 1; j < n; j++) {
        var dx = X[j] - X[i], dy = Y[j] - Y[i];
        if (dx === 0 && dy === 0) { dx = (rand() - 0.5) * 1e-3; dy = (rand() - 0.5) * 1e-3; }
        var l = dx * dx + dy * dy;
        if (l < dmin2) l = Math.sqrt(dmin2 * l);
        var f = k / l;
        VX[i] += dx * f; VY[i] += dy * f;
        VX[j] -= dx * f; VY[j] -= dy * f;
      }
    }
  }

  function chargeQuad(q, i, k) {
    if (!q || q.m === 0) return;
    var dx = q.cx - X[i], dy = q.cy - Y[i], l = dx * dx + dy * dy;
    if (q.kids) {
      if (q.s * q.s / theta2 < l) {
        if (l < dmin2) l = Math.sqrt(dmin2 * l);
        var f = k * q.m / l;
        VX[i] += dx * f; VY[i] += dy * f;
        return;
      }
      for (var c = 0; c < 4; c++) chargeQuad(q.kids[c], i, k);
      return;
    }
    for (var b = 0; b < q.bodies.length; b++) {
      var j = q.bodies[b];
      if (j === i) continue;
      dx = X[j] - X[i]; dy = Y[j] - Y[i];
      if (dx === 0 && dy === 0) { dx = (rand() - 0.5) * 1e-3; dy = (rand() - 0.5) * 1e-3; }
      l = dx * dx + dy * dy;
      if (l < dmin2) l = Math.sqrt(dmin2 * l);
      VX[i] += dx * k / l; VY[i] += dy * k / l;
    }
  }

  function forceCharge() {
    var k = o.charge * alpha;
    if (n <= o.barnesHutAbove) { chargeBrute(k); return; }
    var root = buildTree(n, X, Y);
    for (var i = 0; i < n; i++) chargeQuad(root, i, k);
  }

  function forceGravity() {
    var g = o.gravity * alpha;
    for (var i = 0; i < n; i++) { VX[i] -= X[i] * g; VY[i] -= Y[i] * g; }
  }

  function forceCollide() {
    var maxR = 0;
    for (var i = 0; i < n; i++) if (R[i] > maxR) maxR = R[i];
    var cell = 2 * maxR + o.collidePad;
    var grid = new Map();
    for (i = 0; i < n; i++) {
      var key = Math.floor(X[i] / cell) + ',' + Math.floor(Y[i] / cell);
      var list = grid.get(key);
      if (!list) grid.set(key, list = []);
      list.push(i);
    }
    for (i = 0; i < n; i++) {
      var gx = Math.floor(X[i] / cell), gy = Math.floor(Y[i] / cell);
      for (var ox = -1; ox <= 1; ox++) {
        for (var oy = -1; oy <= 1; oy++) {
          var cellList = grid.get((gx + ox) + ',' + (gy + oy));
          if (!cellList) continue;
          for (var c = 0; c < cellList.length; c++) {
            var j = cellList[c];
            if (j <= i) continue;
            var dx = X[i] + VX[i] - X[j] - VX[j], dy = Y[i] + VY[i] - Y[j] - VY[j];
            var r = R[i] + R[j] + o.collidePad, l = dx * dx + dy * dy;
            if (l >= r * r) continue;
            if (l === 0) { dx = (rand() - 0.5) * 1e-3; dy = (rand() - 0.5) * 1e-3; l = dx * dx + dy * dy; }
            l = Math.sqrt(l);
            var push = (r - l) / l * o.collideStrength;
            var wi = R[j] * R[j] / (R[i] * R[i] + R[j] * R[j]);
            VX[i] += dx * push * wi; VY[i] += dy * push * wi;
            VX[j] -= dx * push * (1 - wi); VY[j] -= dy * push * (1 - wi);
          }
        }
      }
    }
  }

  function step() {
    alpha += (alphaTarget - alpha) * alphaDecay;
    forceLinks();
    forceCharge();
    forceGravity();
    forceCollide();
    var decay = 1 - o.velocityDecay;
    for (var i = 0; i < n; i++) {
      if (!isNaN(FX[i])) { X[i] = FX[i]; Y[i] = FY[i]; VX[i] = 0; VY[i] = 0; continue; }
      VX[i] *= decay; VY[i] *= decay;
      X[i] += VX[i]; Y[i] += VY[i];
    }
  }

  function sync() {
    for (var i = 0; i < n; i++) { nodes[i].x = X[i]; nodes[i].y = Y[i]; nodes[i].pinned = !isNaN(FX[i]); }
  }
  sync();

  function settled() { return alpha < o.alphaMin && alphaTarget === 0; }

  function tick(count) {
    for (var c = 0; c < (count || 1); c++) {
      step();
      if (settled()) break;
    }
    sync();
    return alpha;
  }

  function loop() {
    frame = null;
    var t0 = now();
    do { step(); } while (!settled() && now() - t0 < o.frameBudget);
    sync();
    if (onFrame) onFrame(alpha);
    if (settled()) {
      var end = onEnd;
      onEnd = null;
      if (end) end();
      return;
    }
    frame = raf(loop);
  }

  var sim = {
    nodes: nodes,
    size: n,
    tick: tick,
    alpha: function () { return alpha; },
    running: function () { return frame !== null; },
    settled: settled,
    start: function (frameFn, endFn) {
      if (frameFn) onFrame = frameFn;
      if (endFn !== undefined) onEnd = endFn;
      if (frame === null && n) frame = raf(loop);
      return sim;
    },
    stop: function () { if (frame !== null) caf(frame); frame = null; return sim; },
    reheat: function (a) { alpha = Math.max(alpha, a === undefined ? 0.3 : a); return sim; },
    target: function (t) { alphaTarget = t || 0; return sim; },
    pin: function (i, x, y) {
      FX[i] = x === undefined ? X[i] : x; FY[i] = y === undefined ? Y[i] : y;
      X[i] = FX[i]; Y[i] = FY[i]; VX[i] = 0; VY[i] = 0;
      nodes[i].x = X[i]; nodes[i].y = Y[i]; nodes[i].pinned = true;
      return sim;
    },
    unpin: function (i) { FX[i] = NaN; FY[i] = NaN; nodes[i].pinned = false; return sim; },
    isPinned: function (i) { return !isNaN(FX[i]); },
    position: function (i) { return {x: X[i], y: Y[i]}; },
    energy: function () {
      var e = 0;
      for (var i = 0; i < n; i++) e += VX[i] * VX[i] + VY[i] * VY[i];
      return n ? e / n : 0;
    }
  };
  return sim;
}

function bbox(points, pad) {
  pad = pad || 0;
  var x0 = Infinity, y0 = Infinity, x1 = -Infinity, y1 = -Infinity;
  points.forEach(function (p) {
    var r = p.r || 0, w = (p.w || 0) / 2, h = (p.h || 0) / 2;
    if (p.x - r - w < x0) x0 = p.x - r - w;
    if (p.x + r + w > x1) x1 = p.x + r + w;
    if (p.y - r - h < y0) y0 = p.y - r - h;
    if (p.y + r + h > y1) y1 = p.y + r + h;
  });
  if (!isFinite(x0)) return {x: -100, y: -100, w: 200, h: 200};
  return {x: x0 - pad, y: y0 - pad, w: x1 - x0 + 2 * pad, h: y1 - y0 + 2 * pad};
}

function fit(box, viewW, viewH, pad) {
  pad = pad || 0;
  var w = Math.max(box.w + 2 * pad, 1), h = Math.max(box.h + 2 * pad, 1);
  var aspect = viewW > 0 && viewH > 0 ? viewW / viewH : 1.6;
  if (w / h < aspect) w = h * aspect; else h = w / aspect;
  var cx = box.x + box.w / 2, cy = box.y + box.h / 2;
  return {x: cx - w / 2, y: cy - h / 2, w: w, h: h};
}

function runSteps(steps, budget) {
  var cancelled = false, i = 0, handle = null;
  var promise = new Promise(function (resolve, reject) {
    function frameFn() {
      handle = null;
      if (cancelled) return;
      var t0 = now();
      try {
        while (i < steps.length && (i === 0 || now() - t0 < (budget || 12))) steps[i++]();
      } catch (e) { reject(e); return; }
      if (i < steps.length) handle = raf(frameFn);
      else resolve();
    }
    handle = raf(frameFn);
  });
  return {promise: promise, cancel: function () { cancelled = true; if (handle !== null) caf(handle); }};
}

L.force = {create: create, DEFAULTS: DEFAULTS};
L.rng = rng;
L.hashSeed = hashSeed;
L.bbox = bbox;
L.fit = fit;
L.raf = raf;
L.caf = caf;
L.now = now;
L.runSteps = runSteps;
