'use strict';
Cart.lib = Cart.lib || {};
var L = Cart.lib.layout = Cart.lib.layout || {};

var DEFAULTS = {
  orientation: 'down', merge: true, maxNodes: 2000, rankSep: 56, nodeSep: 18, dummySize: 6,
  sweeps: 6, coordPasses: 6, edgeStyle: 'bezier', nodeSize: null, countCrossingsBelow: 4000
};

function normChild(c) { return typeof c === 'string' ? {id: c} : c; }

function tarjan(n, adj) {
  var index = new Int32Array(n).fill(-1), low = new Int32Array(n), onStack = new Uint8Array(n);
  var comp = new Int32Array(n).fill(-1), size = [];
  var stack = [], calls = [], next = 0, c = 0;
  for (var s = 0; s < n; s++) {
    if (index[s] >= 0) continue;
    index[s] = low[s] = next++; stack.push(s); onStack[s] = 1; calls.push([s, 0]);
    while (calls.length) {
      var top = calls[calls.length - 1], v = top[0];
      if (top[1] < adj[v].length) {
        var w = adj[v][top[1]++];
        if (index[w] < 0) { index[w] = low[w] = next++; stack.push(w); onStack[w] = 1; calls.push([w, 0]); }
        else if (onStack[w] && index[w] < low[v]) low[v] = index[w];
      } else {
        calls.pop();
        if (calls.length) { var u = calls[calls.length - 1][0]; if (low[v] < low[u]) low[u] = low[v]; }
        if (low[v] === index[v]) {
          var k = 0, x;
          do { x = stack.pop(); onStack[x] = 0; comp[x] = c; k++; } while (x !== v);
          size.push(k);
          c++;
        }
      }
    }
  }
  return {comp: comp, size: size, count: c};
}

function backEdges(n, adj, comp, size) {
  var color = new Uint8Array(n), back = [];
  for (var s = 0; s < n; s++) {
    if (color[s] || size[comp[s]] < 2) continue;
    var calls = [[s, 0]];
    color[s] = 1;
    while (calls.length) {
      var top = calls[calls.length - 1], v = top[0];
      if (top[1] < adj[v].length) {
        var w = adj[v][top[1]++];
        if (comp[w] !== comp[v]) continue;
        if (color[w] === 1) back.push([v, w]);
        else if (color[w] === 0) { color[w] = 1; calls.push([w, 0]); }
      } else {
        color[v] = 2;
        calls.pop();
      }
    }
  }
  return back;
}

function countInversions(arr, size) {
  var tree = new Int32Array(size + 1), inv = 0;
  for (var i = arr.length - 1; i >= 0; i--) {
    for (var j = arr[i]; j > 0; j -= j & -j) inv += tree[j];
    for (var k = arr[i] + 1; k <= size; k += k & -k) tree[k]++;
  }
  return inv;
}

function pav(targets, weights) {
  var blocks = [];
  for (var i = 0; i < targets.length; i++) {
    blocks.push({sum: targets[i] * weights[i], w: weights[i], n: 1});
    while (blocks.length > 1) {
      var b = blocks[blocks.length - 1], a = blocks[blocks.length - 2];
      if (a.sum / a.w <= b.sum / b.w) break;
      a.sum += b.sum; a.w += b.w; a.n += b.n;
      blocks.pop();
    }
  }
  var out = [];
  blocks.forEach(function (b) { for (var k = 0; k < b.n; k++) out.push(b.sum / b.w); });
  return out;
}

function Layout(roots, childrenFn, options) {
  var o = this.o = Object.assign({}, DEFAULTS, options || {});
  this.roots = roots;
  this.childrenFn = childrenFn;
  this.down = o.orientation !== 'right';
}

Layout.prototype.expand = function () {
  var self = this, o = this.o;
  var nodes = [], byKey = new Map(), edges = [], seen = new Map(), counter = 0;
  function make(id, dup) {
    var key = o.merge ? id : id + '\u0001' + (counter++);
    var node = {key: key, id: id, dup: !!dup, truncated: false, selfLoop: false, order: nodes.length, kids: 0};
    nodes.push(node);
    byKey.set(key, node);
    return node;
  }
  var stack = [];
  var rootIds = [];
  this.roots.forEach(function (r) { if (rootIds.indexOf(r) < 0) rootIds.push(r); });
  for (var r = rootIds.length - 1; r >= 0; r--) stack.push({id: rootIds[r], parent: null, edge: null});
  while (stack.length) {
    var item = stack.pop();
    var node;
    if (o.merge) {
      node = byKey.get(item.id);
      if (node) { if (item.parent) edges.push(Object.assign({}, item.edge, {from: item.parent.key, to: node.key})); continue; }
      if (nodes.length >= o.maxNodes) { if (item.parent) item.parent.truncated = true; continue; }
      node = make(item.id, false);
      if (item.parent) edges.push(Object.assign({}, item.edge, {from: item.parent.key, to: node.key}));
    } else {
      if (nodes.length >= o.maxNodes) { if (item.parent) item.parent.truncated = true; continue; }
      var dup = seen.has(item.id);
      node = make(item.id, dup);
      if (item.parent) edges.push(Object.assign({}, item.edge, {from: item.parent.key, to: node.key}));
      if (dup) { seen.get(item.id).duplicated = true; continue; }
      seen.set(item.id, node);
    }
    var kids = (self.childrenFn(item.id) || []).map(normChild);
    node.kids = kids.length;
    for (var k = kids.length - 1; k >= 0; k--) {
      if (kids[k].id === item.id) { node.selfLoop = true; continue; }
      stack.push({id: kids[k].id, parent: node, edge: kids[k]});
    }
  }
  nodes.forEach(function (nd, i) { nd.index = i; nd.indegree = 0; nd.outdegree = 0; });
  edges.forEach(function (e) {
    e.iu = byKey.get(e.from).index; e.iv = byKey.get(e.to).index;
    nodes[e.iu].outdegree++; nodes[e.iv].indegree++;
  });
  nodes.forEach(function (nd) {
    nd.shared = o.merge && nd.indegree > 1;
    var sz = o.nodeSize ? o.nodeSize(nd) : null;
    nd.w = sz && sz.w ? sz.w : 80;
    nd.h = sz && sz.h ? sz.h : 24;
  });
  this.nodes = nodes; this.edges = edges; this.byKey = byKey;
};

Layout.prototype.acyclic = function () {
  var n = this.nodes.length, adj = [], i;
  for (i = 0; i < n; i++) adj.push([]);
  this.edges.forEach(function (e) { adj[e.iu].push(e.iv); });
  var t = tarjan(n, adj);
  var back = backEdges(n, adj, t.comp, t.size);
  var isBack = {};
  back.forEach(function (b) { isBack[b[0] + ',' + b[1]] = true; });
  this.edges.forEach(function (e) {
    e.reversed = !!isBack[e.iu + ',' + e.iv];
    e.ia = e.reversed ? e.iv : e.iu;
    e.ib = e.reversed ? e.iu : e.iv;
  });
  this.sccCount = t.count;
  this.cyclic = back.length > 0;
};

Layout.prototype.rank = function () {
  var n = this.nodes.length, indeg = new Int32Array(n), out = [], rank = new Int32Array(n), i;
  for (i = 0; i < n; i++) out.push([]);
  this.edges.forEach(function (e) { indeg[e.ib]++; out[e.ia].push(e.ib); });
  var queue = [];
  for (i = 0; i < n; i++) if (!indeg[i]) queue.push(i);
  for (var q = 0; q < queue.length; q++) {
    var v = queue[q];
    out[v].forEach(function (w) {
      if (rank[v] + 1 > rank[w]) rank[w] = rank[v] + 1;
      if (--indeg[w] === 0) queue.push(w);
    });
  }
  this.nodes.forEach(function (nd, k) { nd.rank = rank[k]; });
};

Layout.prototype.proper = function () {
  var o = this.o, self = this;
  var V = [];
  this.nodes.forEach(function (nd) {
    V.push({node: nd, rank: nd.rank, dummy: false, up: [], downN: [], pos: nd.order, along: self.down ? nd.w : nd.h, across: self.down ? nd.h : nd.w});
  });
  this.edges.forEach(function (e) {
    var chain = [e.ia];
    var ra = self.nodes[e.ia].rank, rb = self.nodes[e.ib].rank;
    for (var r = ra + 1; r < rb; r++) {
      V.push({node: null, rank: r, dummy: true, up: [], downN: [], pos: self.nodes[e.ia].order + 0.5, along: o.dummySize, across: 0, edge: e});
      chain.push(V.length - 1);
    }
    chain.push(e.ib);
    for (var k = 0; k + 1 < chain.length; k++) {
      V[chain[k]].downN.push(chain[k + 1]);
      V[chain[k + 1]].up.push(chain[k]);
    }
    e.chain = chain;
  });
  var layers = [];
  V.forEach(function (v, i) { (layers[v.rank] = layers[v.rank] || []).push(i); });
  for (var r = 0; r < layers.length; r++) layers[r] = layers[r] || [];
  layers.forEach(function (layer) {
    layer.sort(function (a, b) { return V[a].pos - V[b].pos || a - b; });
    layer.forEach(function (v, i) { V[v].pos = i; });
  });
  this.V = V; this.layers = layers;
};

Layout.prototype.crossings = function () {
  var V = this.V, total = 0;
  for (var r = 0; r + 1 < this.layers.length; r++) {
    var pairs = [];
    this.layers[r].forEach(function (u) { V[u].downN.forEach(function (w) { pairs.push([V[u].pos, V[w].pos]); }); });
    pairs.sort(function (a, b) { return a[0] - b[0] || a[1] - b[1]; });
    total += countInversions(pairs.map(function (p) { return p[1]; }), this.layers[r + 1].length);
  }
  return total;
};

Layout.prototype.sweep = function (downward) {
  var V = this.V, layers = this.layers;
  var start = downward ? 1 : layers.length - 2, end = downward ? layers.length : -1, dir = downward ? 1 : -1;
  for (var r = start; r !== end; r += dir) {
    var layer = layers[r];
    var bary = new Map();
    layer.forEach(function (v) {
      var ns = downward ? V[v].up : V[v].downN;
      if (!ns.length) { bary.set(v, V[v].pos); return; }
      var s = 0;
      ns.forEach(function (w) { s += V[w].pos; });
      bary.set(v, s / ns.length);
    });
    layer.sort(function (a, b) { return bary.get(a) - bary.get(b) || V[a].pos - V[b].pos; });
    layer.forEach(function (v, i) { V[v].pos = i; });
  }
};

Layout.prototype.snapshotOrder = function () { return this.layers.map(function (l) { return l.slice(); }); };

Layout.prototype.restoreOrder = function (saved) {
  var V = this.V;
  this.layers = saved.map(function (l) { return l.slice(); });
  this.layers.forEach(function (layer) { layer.forEach(function (v, i) { V[v].pos = i; }); });
};

Layout.prototype.initCoords = function () {
  var V = this.V, sep = this.o.nodeSep;
  this.layers.forEach(function (layer) {
    var x = 0;
    layer.forEach(function (v) { V[v].x = x + V[v].along / 2; x += V[v].along + sep; });
  });
};

Layout.prototype.coordPass = function (mode) {
  var V = this.V, sep = this.o.nodeSep;
  this.layers.forEach(function (layer) {
    if (!layer.length) return;
    var targets = [], weights = [], offsets = [], off = 0;
    layer.forEach(function (v, i) {
      if (i) off += V[layer[i - 1]].along / 2 + sep + V[v].along / 2;
      offsets.push(off);
      var ns = mode === 'up' ? V[v].up : mode === 'down' ? V[v].downN : V[v].up.concat(V[v].downN);
      var t = V[v].x;
      if (ns.length) {
        var s = 0;
        ns.forEach(function (w) { s += V[w].x; });
        t = s / ns.length;
      }
      targets.push(t - off);
      weights.push(V[v].dummy ? 2 : (ns.length ? 1 : 0.2));
    });
    var fitted = pav(targets, weights);
    layer.forEach(function (v, i) { V[v].x = fitted[i] + offsets[i]; });
  });
};

Layout.prototype.finish = function () {
  var self = this, V = this.V, o = this.o;
  var minX = Infinity, maxX = -Infinity;
  V.forEach(function (v) {
    if (v.x - v.along / 2 < minX) minX = v.x - v.along / 2;
    if (v.x + v.along / 2 > maxX) maxX = v.x + v.along / 2;
  });
  if (!isFinite(minX)) { minX = 0; maxX = 0; }
  var rankPos = [], acc = 0;
  this.layers.forEach(function (layer, r) {
    var depth = 0;
    layer.forEach(function (v) { if (V[v].across > depth) depth = V[v].across; });
    rankPos[r] = acc + depth / 2;
    acc += depth + o.rankSep;
  });
  function map(u, w) { return self.down ? {x: u, y: w} : {x: w, y: u}; }
  V.forEach(function (v) {
    var p = map(v.x - minX, rankPos[v.rank] || 0);
    v.px = p.x; v.py = p.y;
    if (v.node) { v.node.x = p.x; v.node.y = p.y; }
  });
  this.edges.forEach(function (e) {
    var pts = e.chain.map(function (vi, k) {
      var v = V[vi];
      if (v.dummy) return {x: v.px, y: v.py};
      var half = v.across / 2 * (k === 0 ? 1 : -1);
      return self.down ? {x: v.px, y: v.py + half} : {x: v.px + half, y: v.py};
    });
    if (e.reversed) pts.reverse();
    e.points = pts;
    e.path = pathFor(pts, self.down, o.edgeStyle);
    delete e.chain;
  });
  var span = maxX - minX, depthTotal = Math.max(0, acc - o.rankSep);
  this.width = this.down ? span : depthTotal;
  this.height = this.down ? depthTotal : span;
};

function fmt(v) { return Math.round(v * 10) / 10; }

function pathFor(pts, down, style) {
  if (!pts.length) return '';
  var out = 'M' + fmt(pts[0].x) + ',' + fmt(pts[0].y);
  for (var i = 1; i < pts.length; i++) {
    var p = pts[i - 1], q = pts[i];
    if (style === 'straight') { out += ' L' + fmt(q.x) + ',' + fmt(q.y); continue; }
    if (style === 'ortho') {
      if (down) { var my = (p.y + q.y) / 2; out += ' L' + fmt(p.x) + ',' + fmt(my) + ' L' + fmt(q.x) + ',' + fmt(my) + ' L' + fmt(q.x) + ',' + fmt(q.y); }
      else { var mx = (p.x + q.x) / 2; out += ' L' + fmt(mx) + ',' + fmt(p.y) + ' L' + fmt(mx) + ',' + fmt(q.y) + ' L' + fmt(q.x) + ',' + fmt(q.y); }
      continue;
    }
    if (down) {
      var dy = (q.y - p.y) / 2;
      out += ' C' + fmt(p.x) + ',' + fmt(p.y + dy) + ' ' + fmt(q.x) + ',' + fmt(q.y - dy) + ' ' + fmt(q.x) + ',' + fmt(q.y);
    } else {
      var dx = (q.x - p.x) / 2;
      out += ' C' + fmt(p.x + dx) + ',' + fmt(p.y) + ' ' + fmt(q.x - dx) + ',' + fmt(q.y) + ' ' + fmt(q.x) + ',' + fmt(q.y);
    }
  }
  return out;
}

Layout.prototype.steps = function () {
  var self = this, o = this.o;
  var best = null, bestC = Infinity;
  var steps = [
    function () { self.expand(); },
    function () { self.acyclic(); },
    function () { self.rank(); },
    function () { self.proper(); },
    function () {
      self.countable = self.edges.length + self.V.length < o.countCrossingsBelow;
      if (self.countable) { bestC = self.crossings(); best = self.snapshotOrder(); }
    }
  ];
  for (var s = 0; s < o.sweeps; s++) {
    (function (k) {
      steps.push(function () {
        self.sweep(k % 2 === 0);
        if (self.countable) {
          var c = self.crossings();
          if (c < bestC) { bestC = c; best = self.snapshotOrder(); }
        }
      });
    })(s);
  }
  steps.push(function () { if (best) self.restoreOrder(best); self.crossingCount = self.countable ? bestC : null; self.initCoords(); });
  for (var p = 0; p < o.coordPasses; p++) {
    (function (k) { steps.push(function () { self.coordPass(k === o.coordPasses - 1 ? 'both' : (k % 2 === 0 ? 'up' : 'down')); }); })(p);
  }
  steps.push(function () { self.finish(); });
  return steps;
};

Layout.prototype.result = function () {
  return {
    nodes: this.nodes, edges: this.edges, width: this.width || 0, height: this.height || 0,
    orientation: this.down ? 'down' : 'right', cyclic: !!this.cyclic, crossings: this.crossingCount,
    byKey: this.byKey, merge: this.o.merge
  };
};

function graphFromRoots(roots, childrenFn, options) {
  var lay = new Layout(roots, childrenFn, options);
  lay.steps().forEach(function (s) { s(); });
  return lay.result();
}

function graphFromRootsAsync(roots, childrenFn, options, budget) {
  var lay = new Layout(roots, childrenFn, options);
  var run = L.runSteps(lay.steps(), budget || 12);
  return {promise: run.promise.then(function () { return lay.result(); }), cancel: run.cancel};
}

L.layered = {graphFromRoots: graphFromRoots, graphFromRootsAsync: graphFromRootsAsync, tarjan: tarjan, pathFor: pathFor, DEFAULTS: DEFAULTS};
