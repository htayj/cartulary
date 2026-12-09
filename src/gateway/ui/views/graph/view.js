'use strict';
var d = Cart.dom, h = d.h, P = Cart.present, S = Cart.store, L = Cart.lib.layout, R = L.relations;

var VIEW = 'graph';
var LARGE_GRAPH_THRESHOLD = 250;
var SUBSET_BYPASS_CAP = 300;
var BACKBONE_CAP = 120;
var BULK_TYPE_THRESHOLD = 150;
var FADE_EGO_BELOW = 600;
var EDGE_LABELS_MAX = 400;
var EDGE_PILLS_AUTO = 80;
var FOCUS_PILLS_MAX = 120;
var FAN = 26;
var PILL_CHARS = 30;
var DERIV_PRODUCT_MAX = 64;
var FAMILIES = ['concept', 'relation', 'invariant', 'operation', 'synthesis', 'other'];
var TAXONOMY = ['supertype', 'subsumes', 'is-a', 'instance-of', 'subclass-of', 'kind-of'];
var live = {instance: null};
var markerSeq = 0;

function familyOf(pred) {
  if (/^relation:/.test(pred)) return 'relation';
  if (/^(align|deriv):/.test(pred) || pred === 'derived-from' || pred === 'derives-from') return 'synthesis';
  var hit = null;
  S.PILLARS.forEach(function (kind) {
    if (!hit && S.PILLAR_FACETS[kind].some(function (alts) { return alts.indexOf(pred) >= 0; })) hit = kind;
  });
  if (!hit && TAXONOMY.indexOf(pred) >= 0) hit = 'concept';
  return hit || 'other';
}

function regular(sides, r, rot) {
  var pts = [];
  for (var i = 0; i < sides; i++) {
    var a = rot + i * 2 * Math.PI / sides;
    pts.push((r * Math.cos(a)).toFixed(1) + ',' + (r * Math.sin(a)).toFixed(1));
  }
  return d.svg('polygon', {points: pts.join(' '), 'class': 'shape'});
}

function shapeEl(kind, r) {
  switch (kind) {
    case 'relation': case 'predicate': case 'attribute': return regular(4, r * 1.25, 0);
    case 'invariant': case 'rule': return regular(6, r * 1.1, 0);
    case 'operation': return d.svg('rect', {x: -r * 0.9, y: -r * 0.9, width: r * 1.8, height: r * 1.8, rx: 2, 'class': 'shape'});
    case 'lifecycle-state': case 'event': return regular(3, r * 1.3, -Math.PI / 2);
    case 'scenario': return regular(5, r * 1.15, -Math.PI / 2);
    case 'component': return d.svg('rect', {x: -r * 1.25, y: -r * 0.75, width: r * 2.5, height: r * 1.5, rx: 3, 'class': 'shape'});
    case 'individual': return d.svg('circle', {r: r * 0.8, 'class': 'shape'});
    default: return d.svg('circle', {r: r, 'class': 'shape'});
  }
}

function derivationSem(m, dv, s, t) {
  var v = R.predicateVerbs(m, 'deriv:' + dv.operator);
  return {id: 'deriv:' + dv.id + ':' + s + '>' + t, from: s, to: t, s: s, t: t, kind: 'assoc', verb: v.forward, inverseVerb: v.inverse,
    card: '', inverseCard: '', label: v.forward, inverseLabel: v.inverse, pred: 'deriv:' + dv.operator, name: dv.operator,
    relator: null, fact: null, obj: dv, objType: 'derivation', mutability: null, live: dv.status !== 'superseded', collapsed: false};
}

function universe(m, cluster, collapse) {
  var nodes = new Map(), edges = [];
  var idx = R.index(m);
  var stats = {collapsed: 0, suppressed: 0};
  function node(qid) {
    var n = nodes.get(qid);
    if (n) return n;
    var e = m.entity(qid), own = m.entities.has(qid);
    n = {qid: qid, e: e, own: own, imported: !own, kind: L.kindOf(e), degree: 0, label: m.label(qid)};
    nodes.set(qid, n);
    return n;
  }
  function addSem(sem, extra) {
    node(sem.from); node(sem.to);
    edges.push(Object.assign({s: sem.from, t: sem.to, pred: sem.pred, kind: 'fact', obj: sem, type: 'semantic-edge', sem: sem,
      relKind: sem.kind, live: sem.live !== false, disputed: !!sem.disputed}, extra || {}));
  }
  m.entities.forEach(function (e) { if (!(collapse && idx.hidesNode(e.qid))) node(e.qid); });
  var retracting = Cart.cmd.pendingRetractions(cluster);
  m.facts.forEach(function (f) {
    if (!S.objectQid(f)) return;
    if (collapse && idx.collapsesFact(f)) return;
    if (collapse && S.isLive(f) && idx.redundant(f)) { stats.suppressed++; return; }
    addSem(R.factEdge(m, f), {pendingRetract: retracting.has(f.id)});
  });
  if (collapse) idx.relators.forEach(function (sem) { stats.collapsed++; addSem(sem, {kind: 'relation'}); });
  m.alignments.forEach(function (a) {
    var sem = R.alignmentEdge(m, a);
    if (sem) addSem(sem, {kind: 'align'});
  });
  m.derivations.forEach(function (dv) {
    var src = dv.source_entities || [], tgt = dv.target_entities || [];
    if (src.length * tgt.length > DERIV_PRODUCT_MAX) return;
    src.forEach(function (s) {
      tgt.forEach(function (t) { addSem(derivationSem(m, dv, s, t), {kind: 'deriv'}); });
    });
  });
  Cart.cmd.pendingFacts(cluster).forEach(function (f) {
    if (!(f.object && typeof f.object.entity === 'string')) return;
    var sem = R.factEdge(m, Object.assign({status: 'active'}, f));
    sem.pending = true;
    addSem(sem, {kind: 'pending', pending: true, live: true});
  });
  var preds = new Map();
  edges.forEach(function (e, i) {
    e.i = i;
    e.family = familyOf(e.pred);
    preds.set(e.pred, (preds.get(e.pred) || 0) + 1);
    if (e.live) { nodes.get(e.s).degree++; nodes.get(e.t).degree++; }
  });
  return {nodes: nodes, edges: edges, preds: preds, stats: stats};
}

function defaultFilters() {
  return {kinds: {}, preds: {}, family: 'all', type: '', imported: true, retracted: false, unlinked: true, ego: 'all', labels: 'auto',
    collapse: true, edgeLabels: 'auto', edgeKinds: {}};
}

function loadFilters() {
  var f = d.storeJson('cart.graph.filters');
  var out = Object.assign(defaultFilters(), f && typeof f === 'object' ? f : {});
  out.type = '';
  return out;
}

function typeCounts(nodes) {
  var counts = new Map();
  var iter = nodes && typeof nodes.forEach === 'function' ? nodes : [];
  iter.forEach(function (n) {
    var t = n && n.e && n.e.type;
    if (t) counts.set(t, (counts.get(t) || 0) + 1);
  });
  return Array.from(counts.keys()).sort(function (a, b) {
    var da = counts.get(a), db = counts.get(b);
    return (da - db) || (a < b ? -1 : a > b ? 1 : 0);
  }).map(function (t) { return {type: t, count: counts.get(t)}; });
}

function selectBackbone(nodes, edges, opts) {
  opts = opts || {};
  var cap = opts.cap || BACKBONE_CAP;
  var selected = opts.selected || null;
  var vdeg = new Map();
  var typeSize = new Map();
  nodes.forEach(function (n) {
    vdeg.set(n.qid, 0);
    var t = n.e && n.e.type;
    if (t) typeSize.set(t, (typeSize.get(t) || 0) + 1);
  });
  edges.forEach(function (e) {
    if (vdeg.has(e.s)) vdeg.set(e.s, vdeg.get(e.s) + 1);
    if (e.t !== e.s && vdeg.has(e.t)) vdeg.set(e.t, vdeg.get(e.t) + 1);
  });
  function tierOf(n) {
    if (selected && n.qid === selected) return 0;
    var t = n.e && n.e.type;
    var isBulk = !!(t && (typeSize.get(t) || 0) > BULK_TYPE_THRESHOLD);
    var deg = vdeg.get(n.qid) || 0;
    if (!isBulk && deg > 0) return 1;
    if (isBulk && deg >= 2) return 2;
    if (!isBulk) return 3;
    return 4;
  }
  var ranked = nodes.slice().sort(function (a, b) {
    var ta = tierOf(a), tb = tierOf(b);
    if (ta !== tb) return ta - tb;
    var da = vdeg.get(a.qid) || 0, db = vdeg.get(b.qid) || 0;
    if (da !== db) return db - da;
    if (a.degree !== b.degree) return b.degree - a.degree;
    return a.qid < b.qid ? -1 : a.qid > b.qid ? 1 : 0;
  });
  var keptNodes = ranked.slice(0, cap);
  var kept = new Set(keptNodes.map(function (n) { return n.qid; }));
  var keptEdges = edges.filter(function (e) { return kept.has(e.s) && kept.has(e.t); });
  return {nodes: keptNodes, edges: keptEdges, kept: kept};
}

function isSubsetForCluster(subset, clusterId) {
  return !!(subset && Array.isArray(subset.qids) && subset.qids.length > 0 &&
    (!subset.cluster || !clusterId || subset.cluster === clusterId));
}

function applySubsetFilter(nodes, edges, subset, clusterId) {
  if (!isSubsetForCluster(subset, clusterId)) {
    return {nodes: nodes, edges: edges, subset: null};
  }
  var keep = new Set(subset.qids);
  var subNodes = nodes.filter(function (n) { return keep.has(n.qid); });
  var shown = new Set(subNodes.map(function (n) { return n.qid; }));
  var subEdges = edges.filter(function (e) { return shown.has(e.s) && shown.has(e.t); });
  return {
    nodes: subNodes,
    edges: subEdges,
    subset: {
      count: subNodes.length,
      requested: subset.qids.length,
      total: subset.total || subset.qids.length,
      label: subset.label || ('Query (' + subNodes.length + ' matches)')
    }
  };
}

function applyLargeGraphGuard(nodes, edges, opts) {
  opts = opts || {};
  var threshold = opts.threshold || LARGE_GRAPH_THRESHOLD;
  var cap = opts.cap || BACKBONE_CAP;
  if (opts.showAllOverride) return {nodes: nodes, edges: edges, guard: null};
  if (opts.subsetActive && nodes.length <= SUBSET_BYPASS_CAP) return {nodes: nodes, edges: edges, guard: null};
  if (opts.typeFilter || (opts.ego && opts.ego !== 'all') || opts.searchActive) return {nodes: nodes, edges: edges, guard: null};
  if (nodes.length <= threshold) return {nodes: nodes, edges: edges, guard: null};
  var total = nodes.length;
  var byId = new Map();
  nodes.forEach(function (n) { byId.set(n.qid, n); });
  if (opts.selected && byId.has(opts.selected)) {
    var nbrs = new Set([opts.selected]);
    edges.forEach(function (e) {
      if (e.s === opts.selected && byId.has(e.t)) nbrs.add(e.t);
      if (e.t === opts.selected && byId.has(e.s)) nbrs.add(e.s);
    });
    var egoNodes = nodes.filter(function (n) { return nbrs.has(n.qid); });
    if (egoNodes.length > cap) {
      egoNodes.sort(function (a, b) {
        if (a.qid === opts.selected) return -1;
        if (b.qid === opts.selected) return 1;
        return (b.degree - a.degree) || (a.qid < b.qid ? -1 : 1);
      });
      egoNodes = egoNodes.slice(0, cap);
      nbrs = new Set(egoNodes.map(function (n) { return n.qid; }));
    }
    var egoEdges = edges.filter(function (e) { return nbrs.has(e.s) && nbrs.has(e.t); });
    return {nodes: egoNodes, edges: egoEdges, guard: {mode: 'ego', total: total, shown: egoNodes.length, center: opts.selected}};
  }
  var bb = selectBackbone(nodes, edges, {cap: cap, selected: opts.selected});
  return {nodes: bb.nodes, edges: bb.edges, guard: {mode: 'backbone', total: total, shown: bb.nodes.length}};
}

function mountGraph(el, ctx) {
  var m = ctx.model;
  var filters = loadFilters();
  var U = null;
  var vis = null;
  var sim = null;
  var pos = new Map();
  var stored = d.storeJson(L.storageKey(VIEW, ctx.cluster, 'layout')) || {};
  var frozen = !!stored.frozen;
  var pins = new Set(stored.pins || []);
  var selected = null, connectFrom = null, connectMode = false, hover = null;
  var searchHits = [], searchIdx = -1;
  var nodeEls = [], edgeEls = [], simNodes = [], indexOf = new Map();
  var autoFitPending = true;
  var showAllOverride = false;
  var mid = 'g-arrow-' + (++markerSeq);

  Object.keys(stored.pos || {}).forEach(function (q) { var p = stored.pos[q]; pos.set(q, {x: p[0], y: p[1]}); });

  if (!filters.edgeKinds || typeof filters.edgeKinds !== 'object') filters.edgeKinds = {};
  var selectedEdge = null;
  var pillEls = [];

  var svg = d.svg('svg', {'class': 'gsvg', role: 'img', 'aria-label': 'Entity graph of ' + m.id, preserveAspectRatio: 'xMidYMid meet'});
  var defs = d.svg('defs', null, L.edgeMarkers(mid));
  var gEdges = d.svg('g', {'class': 'g-edges'});
  var gLabels = d.svg('g', {'class': 'g-elabels'});
  var gNodes = d.svg('g', {'class': 'g-nodes'});
  var rubber = d.svg('line', {'class': 'rubber', x1: 0, y1: 0, x2: 0, y2: 0, visibility: 'hidden'});
  d.add(svg, defs, gEdges, gLabels, gNodes, rubber);

  var badge = h('span', {'class': 'gbadge mut', 'aria-live': 'polite'});
  var subsetEl = h('span', {'class': 'gsubset', hidden: true, 'aria-live': 'polite'});
  var guardEl = h('span', {'class': 'gguard', hidden: true, 'aria-live': 'polite'});
  var status = h('span', {'class': 'gstatus mut'});
  var drawer = h('aside', {'class': 'gdrawer', 'aria-label': 'Selected entity', hidden: true});
  var empty = h('div', {'class': 'gempty mut', hidden: true});
  var stage = h('div', {'class': 'gstage'}, svg, empty);

  var pz = L.panZoom(svg, {
    maxFitScale: 1.5,
    onChange: function () { labelZoomClass(); },
    onBackgroundClick: function () { if (connectMode) cancelConnect(); }
  });

  function saveFilters() { d.storeJson('cart.graph.filters', filters); }

  function saveLayout() {
    var out = {frozen: frozen, pins: Array.from(pins), pos: {}};
    pos.forEach(function (p, q) { if (frozen || pins.has(q)) out.pos[q] = [Math.round(p.x * 10) / 10, Math.round(p.y * 10) / 10]; });
    d.storeJson(L.storageKey(VIEW, ctx.cluster, 'layout'), out);
  }

  function center() {
    if (selected && U.nodes.has(selected)) return selected;
    var best = null;
    U.nodes.forEach(function (n) { if (!best || n.degree > best.degree) best = n; });
    return best ? best.qid : null;
  }

  function computeVisible() {
    var kindsOff = filters.kinds, predsOff = filters.preds;
    var typeFilter = filters.type || '';
    var activeSubset = (Cart.state && Cart.state.graphSubset) || null;
    var subsetOn = isSubsetForCluster(activeSubset, ctx.cluster);
    var subsetMeta = null;
    var nodes = [];
    var edges = [];
    if (subsetOn) {
      var allNodes = [];
      U.nodes.forEach(function (n) { allNodes.push(n); });
      var rawEdges = U.edges.filter(function (e) {
        if (predsOff[e.pred]) return false;
        if (filters.edgeKinds[e.relKind]) return false;
        if (filters.family !== 'all' && e.family !== filters.family) return false;
        if (!e.live && !filters.retracted) return false;
        return true;
      });
      var subRes = applySubsetFilter(allNodes, rawEdges, activeSubset, ctx.cluster);
      nodes = subRes.nodes;
      edges = subRes.edges;
      subsetMeta = subRes.subset;
    } else {
      var nodeOk = function (n) {
        return !kindsOff[n.kind] && (filters.imported || !n.imported) && (!typeFilter || (n.e && n.e.type === typeFilter));
      };
      edges = U.edges.filter(function (e) {
        if (predsOff[e.pred]) return false;
        if (filters.edgeKinds[e.relKind]) return false;
        if (filters.family !== 'all' && e.family !== filters.family) return false;
        if (!e.live && !filters.retracted) return false;
        return nodeOk(U.nodes.get(e.s)) && nodeOk(U.nodes.get(e.t));
      });
      var linked = new Set();
      edges.forEach(function (e) { linked.add(e.s); linked.add(e.t); });
      U.nodes.forEach(function (n) {
        if (!nodeOk(n)) return;
        if (!filters.unlinked && !linked.has(n.qid) && n.qid !== selected) return;
        nodes.push(n);
      });
    }
    var faded = null, egoCenter = null, guard = null;
    if (filters.ego !== 'all') {
      egoCenter = center();
      var hops = Number(filters.ego) || 1;
      var adj = new Map();
      edges.forEach(function (e) {
        (adj.get(e.s) || adj.set(e.s, []).get(e.s)).push(e.t);
        (adj.get(e.t) || adj.set(e.t, []).get(e.t)).push(e.s);
      });
      var ego = new Set(egoCenter ? [egoCenter] : []), frontier = egoCenter ? [egoCenter] : [];
      for (var k = 0; k < hops; k++) {
        var next = [];
        frontier.forEach(function (q) { (adj.get(q) || []).forEach(function (o) { if (!ego.has(o)) { ego.add(o); next.push(o); } }); });
        frontier = next;
      }
      if (nodes.length > FADE_EGO_BELOW) {
        nodes = nodes.filter(function (n) { return ego.has(n.qid); });
        edges = edges.filter(function (e) { return ego.has(e.s) && ego.has(e.t); });
      } else {
        faded = ego;
      }
    } else if (!showAllOverride && !typeFilter && nodes.length > LARGE_GRAPH_THRESHOLD && !(subsetOn && nodes.length <= SUBSET_BYPASS_CAP)) {
      var qText = search.value.trim();
      if (qText && searchHits.length > 0 && searchHits.length <= LARGE_GRAPH_THRESHOLD) {
        var hitSet = new Set(searchHits);
        var fullCount = nodes.length;
        nodes = nodes.filter(function (n) { return hitSet.has(n.qid); });
        edges = edges.filter(function (e) { return hitSet.has(e.s) && hitSet.has(e.t); });
        guard = {mode: 'search', total: fullCount, shown: nodes.length};
      } else {
        var guarded = applyLargeGraphGuard(nodes, edges, {
          showAllOverride: showAllOverride, typeFilter: typeFilter, ego: filters.ego,
          subsetActive: subsetOn, searchActive: false, selected: selected
        });
        nodes = guarded.nodes;
        edges = guarded.edges;
        guard = guarded.guard;
      }
    }
    var shown = new Set(nodes.map(function (n) { return n.qid; }));
    edges = edges.filter(function (e) { return shown.has(e.s) && shown.has(e.t); });
    return {nodes: nodes, edges: edges, faded: faded, egoCenter: egoCenter, guard: guard, subset: subsetMeta};
  }

  function radiusOf(n) { return Math.min(18, 6 + Math.sqrt(n.degree) * 1.6); }

  function hubThreshold(nodes) {
    var ds = nodes.map(function (n) { return n.degree; }).sort(function (a, b) { return b - a; });
    return ds.length ? Math.max(2, ds[Math.floor(ds.length * 0.15)] || 0) : 0;
  }

  function labelMode() {
    if (filters.labels !== 'auto') return filters.labels;
    return vis && vis.nodes.length > 150 ? 'hubs' : 'all';
  }

  function nodeEl(n, i) {
    var r = radiusOf(n);
    var fs = L.facetSummary(m, n.qid);
    var cls = 'gn k-' + n.kind + (n.imported ? ' imported' : '') + ' ring-' + fs.state;
    var g = P(n.qid, 'entity', {svg: true, tag: 'g', 'class': cls});
    g.setAttribute('data-i', String(i));
    var ringR = r + 4, children = [];
    if (fs.state === 'partial') {
      var c = 2 * Math.PI * ringR;
      children.push(d.svg('circle', {r: ringR, 'class': 'ring-bg'}));
      children.push(d.svg('circle', {r: ringR, 'class': 'ring', 'stroke-dasharray': (c * fs.done / fs.total).toFixed(1) + ' ' + c.toFixed(1),
        transform: 'rotate(-90)'}));
    } else if (fs.state !== 'none' && fs.state !== 'imported') {
      children.push(d.svg('circle', {r: ringR, 'class': 'ring'}));
    }
    children.push(shapeEl(n.kind, r));
    children.push(d.svg('circle', {r: 2.2, cy: -r - 1, 'class': 'pinmark'}));
    var text = n.label.length > 28 ? n.label.slice(0, 27) + '…' : n.label;
    children.push(d.svg('text', {'class': 'glabel', y: r + 12, 'text-anchor': 'middle'}, text));
    d.add(g, children);
    return g;
  }

  function edgeEl(e) {
    var cls = 'ge sem-edge rk-' + e.relKind + ' f-' + e.family + (e.live ? '' : ' ghost') + (e.disputed ? ' disputed' : '') +
      (e.pending ? ' pending' : '') + (e.pendingRetract ? ' pending retracting' : '') + (e.kind !== 'fact' ? ' ' + e.kind : '');
    var path = P(e.obj, e.type, {svg: true, tag: 'path', 'class': cls});
    R.markEdge(path, mid, e.relKind, {bad: e.disputed});
    return path;
  }

  function assignFan(edges) {
    var groups = new Map();
    edges.forEach(function (e) {
      var key = R.pairKey(e.s, e.t);
      (groups.get(key) || groups.set(key, []).get(key)).push(e);
    });
    groups.forEach(function (list) {
      var n = list.length;
      list.forEach(function (e, k) {
        if (e.s === e.t) { e.__off = k; return; }
        var off = (k - (n - 1) / 2) * FAN;
        e.__off = e.s < e.t ? off : -off;
      });
    });
  }

  function geom(e) {
    var a = simNodes[indexOf.get(e.s)], b = simNodes[indexOf.get(e.t)];
    if (a === b) {
      var k = 1 + (e.__off || 0) * 0.45, r = a.r;
      var top = a.y - r, lift = 44 * k;
      return {d: 'M' + (a.x - 5).toFixed(1) + ',' + top.toFixed(1) + 'C' + (a.x - 30 * k).toFixed(1) + ',' + (top - lift).toFixed(1) +
        ' ' + (a.x + 30 * k).toFixed(1) + ',' + (top - lift).toFixed(1) + ' ' + (a.x + 5).toFixed(1) + ',' + top.toFixed(1),
      lx: a.x, ly: top - lift * 0.75, loop: true};
    }
    var dx = b.x - a.x, dy = b.y - a.y, len = Math.sqrt(dx * dx + dy * dy) || 1;
    var off = e.__off || 0;
    var cx = (a.x + b.x) / 2 - dy / len * off * 2, cy = (a.y + b.y) / 2 + dx / len * off * 2;
    var ra = Math.min(a.r, len / 3), rb = Math.min(b.r + 1, len / 3);
    var ax = cx - a.x, ay = cy - a.y, al = Math.sqrt(ax * ax + ay * ay) || 1;
    var bx = cx - b.x, by = cy - b.y, bl = Math.sqrt(bx * bx + by * by) || 1;
    var sx = a.x + ax / al * ra, sy = a.y + ay / al * ra, ex = b.x + bx / bl * rb, ey = b.y + by / bl * rb;
    var pathD = off
      ? 'M' + sx.toFixed(1) + ',' + sy.toFixed(1) + 'Q' + cx.toFixed(1) + ',' + cy.toFixed(1) + ' ' + ex.toFixed(1) + ',' + ey.toFixed(1)
      : 'M' + sx.toFixed(1) + ',' + sy.toFixed(1) + 'L' + ex.toFixed(1) + ',' + ey.toFixed(1);
    return {d: pathD, lx: off ? 0.25 * a.x + 0.5 * cx + 0.25 * b.x : (a.x + b.x) / 2, ly: off ? 0.25 * a.y + 0.5 * cy + 0.25 * b.y : (a.y + b.y) / 2,
      ax: a.x, ay: a.y, cx: off ? cx : (a.x + b.x) / 2, cy: off ? cy : (a.y + b.y) / 2, bx: b.x, by: b.y};
  }

  function pillPoint(path, focusQ) {
    var g = path.__g, e = path.__e;
    if (!g || g.loop || !focusQ || (e.s !== focusQ && e.t !== focusQ)) return {x: g ? g.lx : 0, y: g ? g.ly : 0};
    var t = e.s === focusQ ? 0.62 : 0.38, u = 1 - t;
    return {x: u * u * g.ax + 2 * u * t * g.cx + t * t * g.bx, y: u * u * g.ay + 2 * u * t * g.cy + t * t * g.by};
  }

  function rebuild(opts) {
    opts = opts || {};
    if (sim) { sim.stop(); syncPositions(); }
    if (!U) U = universe(m, ctx.cluster, filters.collapse !== false);
    vis = computeVisible();
    assignFan(vis.edges);
    if (selectedEdge && !vis.edges.some(function (e) { return e.sem.id === selectedEdge.id; })) selectedEdge = null;
    d.clear(gEdges); d.clear(gNodes); d.clear(gLabels);
    nodeEls = []; edgeEls = []; simNodes = []; indexOf = new Map(); pillEls = [];
    renderControls();
    if (!vis.nodes.length) {
      empty.hidden = false;
      d.replace(empty, U.nodes.size ? 'No entities match the current filters.' : 'This cluster has no entities yet.');
      updateBadge();
      sim = null;
      return;
    }
    empty.hidden = true;
    vis.nodes.forEach(function (n, i) {
      indexOf.set(n.qid, i);
      var p = pos.get(n.qid);
      var sn = {id: n.qid, r: radiusOf(n) + 3};
      if (p) { sn.x = p.x; sn.y = p.y; }
      if (pins.has(n.qid) && p) { sn.fx = p.x; sn.fy = p.y; }
      simNodes.push(sn);
      var g = nodeEl(n, i);
      nodeEls.push(g);
      gNodes.appendChild(g);
    });
    var links = [], seenPair = {};
    vis.edges.forEach(function (e) {
      var line = edgeEl(e);
      line.__e = e;
      line.__k = edgeEls.length;
      edgeEls.push(line);
      gEdges.appendChild(line);
      var a = indexOf.get(e.s), b = indexOf.get(e.t), key = a < b ? a + ',' + b : b + ',' + a;
      if (a !== b && !seenPair[key] && e.live) { seenPair[key] = 1; links.push({source: a, target: b}); }
    });
    var n = simNodes.length;
    sim = L.force.create(simNodes, links, {seed: ctx.cluster, alpha: opts.alpha === undefined ? (pos.size ? 0.4 : 1) : opts.alpha,
      charge: n > 800 ? -120 : -180, linkDistance: n > 800 ? 50 : 70});
    applyClasses();
    renderPills();
    updateBadge();
    paint();
    if (frozen) {
      if (autoFitPending) fitView(false);
      setStatus('Layout frozen.');
      return;
    }
    if (n <= 200 && !pos.size) sim.tick(80);
    paint();
    if (autoFitPending) fitView(false);
    runSim();
  }

  function runSim() {
    if (!sim || frozen) return;
    setStatus('Laying out ' + sim.size + ' nodes…');
    sim.start(function () {
      paint();
      if (autoFitPending && !pz.userMoved()) fitView(false);
    }, function () {
      syncPositions();
      paint();
      if (autoFitPending && !pz.userMoved()) fitView(false);
      autoFitPending = false;
      setStatus('Layout settled.');
    });
  }

  function syncPositions() {
    simNodes.forEach(function (sn) { if (isFinite(sn.x)) pos.set(sn.id, {x: sn.x, y: sn.y}); });
  }

  function paint() {
    for (var i = 0; i < simNodes.length; i++) {
      var sn = simNodes[i];
      nodeEls[i].setAttribute('transform', 'translate(' + sn.x.toFixed(1) + ',' + sn.y.toFixed(1) + ')');
      nodeEls[i].classList.toggle('pinned', !!sn.pinned);
    }
    for (var k = 0; k < edgeEls.length; k++) {
      var path = edgeEls[k], g = geom(path.__e);
      path.setAttribute('d', g.d);
      path.__g = g;
    }
    var focusQ = hover || selected;
    for (var j = 0; j < pillEls.length; j++) {
      var pe = pillEls[j], pt = pillPoint(edgeEls[pe.__k], focusQ);
      pe.setAttribute('transform', 'translate(' + pt.x.toFixed(1) + ',' + pt.y.toFixed(1) + ')');
    }
  }

  function focusMode() {
    if (!vis) return false;
    var mode = filters.edgeLabels || 'auto';
    return mode === 'hover' || (mode === 'auto' && vis.edges.length > EDGE_PILLS_AUTO);
  }

  function pillSet() {
    if (!vis) return [];
    var mode = filters.edgeLabels || 'auto';
    if (mode === 'off') return selectedEdge ? edgeEls.filter(function (p) { return p.__e.sem.id === selectedEdge.id; }) : [];
    if (mode === 'always' && vis.edges.length <= EDGE_LABELS_MAX) return edgeEls;
    if (mode === 'auto' && vis.edges.length <= EDGE_PILLS_AUTO) return edgeEls;
    var focus = hover || selected;
    return edgeEls.filter(function (p) {
      var e = p.__e;
      return (focus && (e.s === focus || e.t === focus)) || (selectedEdge && e.sem.id === selectedEdge.id);
    }).slice(0, FOCUS_PILLS_MAX);
  }

  function renderPills() {
    d.clear(gLabels);
    pillEls = [];
    pillSet().forEach(function (path) {
      var e = path.__e;
      var g = P(e.obj, e.type, {svg: true, tag: 'g', 'class': 'gepill'});
      R.pill(R.clip(e.sem.label, PILL_CHARS), e.relKind, g);
      g.__k = path.__k;
      g.__e = e;
      if (selectedEdge && e.sem.id === selectedEdge.id) g.classList.add('on');
      pillEls.push(g);
      gLabels.appendChild(g);
    });
    if (sim) paint();
  }

  function neighborsOf(q) {
    var out = new Set([q]);
    if (!vis || !q) return out;
    vis.edges.forEach(function (e) { if (e.s === q) out.add(e.t); if (e.t === q) out.add(e.s); });
    return out;
  }

  function applyClasses() {
    if (!vis) return;
    var mode = labelMode(), hub = mode === 'hubs' ? hubThreshold(vis.nodes) : 0;
    var focusQ = hover || selected;
    var near = neighborsOf(focusQ);
    var dimming = !!focusQ && focusMode();
    var hits = new Set(searchHits);
    vis.nodes.forEach(function (n, i) {
      var g = nodeEls[i];
      var showLabel = mode === 'all' || (mode === 'hubs' && n.degree >= hub) || near.has(n.qid) || hits.has(n.qid);
      g.classList.toggle('nolabel', !showLabel);
      g.classList.toggle('selected', n.qid === selected);
      g.classList.toggle('near', !!focusQ && near.has(n.qid) && n.qid !== focusQ);
      g.classList.toggle('hovered', n.qid === hover);
      g.classList.toggle('faded', !!vis.faded && !vis.faded.has(n.qid));
      g.classList.toggle('hit', hits.has(n.qid));
      g.classList.toggle('chosen', ctx.selection.has(n.qid));
      g.classList.toggle('connect-from', n.qid === connectFrom);
    });
    edgeEls.forEach(function (line) {
      var e = line.__e;
      line.classList.toggle('faded', !!vis.faded && !(vis.faded.has(e.s) && vis.faded.has(e.t)));
      line.classList.toggle('near', !!focusQ && (e.s === focusQ || e.t === focusQ));
      line.classList.toggle('esel', !!selectedEdge && e.sem.id === selectedEdge.id);
    });
    svg.classList.toggle('dimming', dimming);
    svg.classList.toggle('connecting', connectMode);
  }

  function labelZoomClass() {
    if (!pz) return;
    var k = pz.scale();
    svg.classList.toggle('zoomed-out', filters.labels === 'auto' && k < 0.45);
  }

  function updateBadge() {
    var totalNodes = U ? U.nodes.size : 0, totalEdges = U ? U.edges.length : 0;
    var vn = vis ? vis.nodes.length : 0, ve = vis ? vis.edges.length : 0;
    var st = U ? U.stats : null;
    d.replace(badge, vn + ' / ' + totalNodes + ' nodes · ' + ve + ' / ' + totalEdges + ' edges' + (pins.size ? ' · ' + pins.size + ' pinned' : '') +
      (st && st.collapsed ? ' · ' + st.collapsed + ' relators collapsed' + (st.suppressed ? ', ' + st.suppressed + ' redundant hidden' : '') : ''));
    renderSubset();
    renderGuard();
  }

  function renderSubset() {
    if (vis && vis.subset) {
      var n = vis.subset.count;
      subsetEl.hidden = false;
      d.replace(subsetEl,
        h('span', {'class': 'pill gsubset-pill', title: vis.subset.label || ''},
          'Query subset: ' + n + ' ' + (n === 1 ? 'node' : 'nodes'), ' ',
          d.button('Clear', function () {
            if (Cart.state) Cart.state.graphSubset = null;
            autoFitPending = true;
            rebuild({alpha: 0.6});
          }, {'class': 'act gsubset-btn', 'aria-label': 'Clear query subset'})));
    } else {
      subsetEl.hidden = true;
      d.clear(subsetEl);
    }
  }

  function renderGuard() {
    if (vis && vis.guard) {
      var g = vis.guard;
      var msg = g.mode === 'ego'
        ? 'Auto-focus: ' + g.shown + ' / ' + g.total.toLocaleString() + ' (1-hop around ' + R.clip(m.label(g.center), 22) + ')'
        : g.mode === 'search'
          ? 'Search view: ' + g.shown + ' / ' + g.total.toLocaleString() + ' matches'
          : 'Auto-focus: ' + g.shown + ' / ' + g.total.toLocaleString() + ' structural hubs';
      guardEl.hidden = false;
      d.replace(guardEl,
        h('span', {'class': 'pill gguard-pill'}, msg), ' ',
        d.button('Show all ' + g.total.toLocaleString() + ' nodes', function () {
          showAllOverride = true;
          autoFitPending = true;
          rebuild({alpha: 0.6});
        }, {'class': 'act gguard-btn'}));
    } else if (showAllOverride && vis && vis.nodes.length > LARGE_GRAPH_THRESHOLD) {
      guardEl.hidden = false;
      d.replace(guardEl,
        h('span', {'class': 'pill gguard-pill'}, 'Showing all ' + vis.nodes.length.toLocaleString() + ' nodes'), ' ',
        d.button('Auto-focus', function () {
          showAllOverride = false;
          autoFitPending = true;
          rebuild({alpha: 0.6});
        }, {'class': 'act gguard-btn'}));
    } else {
      guardEl.hidden = true;
      d.clear(guardEl);
    }
  }

  function setStatus(s) { d.replace(status, s || ''); }

  function fitView(user) {
    if (!simNodes.length) return;
    var pts = simNodes;
    if (vis && vis.faded) pts = simNodes.filter(function (sn) { return vis.faded.has(sn.id); });
    pz.fit(L.bbox(pts.length ? pts : simNodes, 10), 30, user);
  }

  function centerOn(q, zoomIn) {
    var i = indexOf.get(q);
    if (i === undefined) return;
    var sn = simNodes[i];
    var w = pz.get().w;
    pz.centerOn(sn.x, sn.y, zoomIn ? Math.min(w, 600) : undefined, true);
  }

  function selectNode(q, opts) {
    opts = opts || {};
    if (!U.nodes.has(q)) { if (!opts.silent) Cart.toast('Not in graph', q, 'warn'); return; }
    var prev = selected;
    selected = q;
    selectedEdge = null;
    var needsRebuild = (filters.ego !== 'all' || (vis && vis.guard)) && prev !== q;
    var node = U.nodes.get(q);
    if (!indexOf.has(q)) {
      if (filters.kinds[node.kind]) { filters.kinds[node.kind] = false; needsRebuild = true; }
      if (!filters.imported && node.imported) { filters.imported = true; needsRebuild = true; }
      if (filters.type && (!node.e || node.e.type !== filters.type)) { filters.type = ''; needsRebuild = true; }
    }
    if (needsRebuild || !indexOf.has(q)) rebuild({alpha: 0.5});
    else { applyClasses(); renderPills(); }
    renderDrawer();
    if (opts.center) centerOn(q, true);
    if (!opts.silent) ctx.setFocus(q, 'entity');
  }

  function clearSelection() {
    selected = null;
    selectedEdge = null;
    drawer.hidden = true;
    if (filters.ego !== 'all' || (vis && vis.guard)) rebuild({alpha: 0.4});
    else { applyClasses(); renderPills(); }
  }

  function setPinned(q, on) {
    var i = indexOf.get(q);
    if (on) {
      pins.add(q);
      if (i !== undefined && sim) sim.pin(i);
    } else {
      pins.delete(q);
      if (i !== undefined && sim) { sim.unpin(i); if (!frozen) { sim.reheat(0.2); runSim(); } }
    }
    syncPositions();
    saveLayout();
    paint();
    updateBadge();
    if (selected === q) renderDrawer();
  }

  function startConnect(from) {
    connectMode = true;
    connectFrom = from || null;
    applyClasses();
    syncButtons();
    setStatus(connectFrom ? 'Connect: click the object entity (Esc cancels).' : 'Connect: click the subject entity, then the object (Esc cancels).');
  }

  function cancelConnect() {
    connectMode = false;
    connectFrom = null;
    rubber.setAttribute('visibility', 'hidden');
    applyClasses();
    syncButtons();
    setStatus('');
  }

  function connect(a, b) {
    cancelConnect();
    if (!a || !b || a === b) return;
    L.tellEdge(ctx, {subject: a, object: b, view: VIEW, title: 'Tell relation ' + m.label(a) + ' → ' + m.label(b)}).catch(function () {});
  }

  function clickNode(q) {
    if (connectMode) {
      if (!connectFrom) { connectFrom = q; applyClasses(); setStatus('Connect from ' + m.label(q) + ': click the object entity.'); return; }
      connect(connectFrom, q);
      return;
    }
    selectNode(q);
  }

  function egoAt(q) {
    selected = q;
    filters.type = '';
    filters.ego = filters.ego === 'all' ? '1' : filters.ego;
    saveFilters();
    rebuild({alpha: 0.5});
    renderDrawer();
    ctx.setFocus(q, 'entity');
  }

  function factValue(f) {
    if (S.isAbsentFact(f)) return P(f, 'fact', {label: 'none (verified)', 'class': 'attr-absent', title: Cart.attrs ? Cart.attrs.absentTitle(f) : 'Verified absent'});
    var q = S.objectQid(f);
    return q ? P(q, 'entity') : P(f, 'fact', {label: d.literalText(f.object.literal)});
  }

  function selectEdge(sem) {
    selectedEdge = sem;
    selected = null;
    applyClasses();
    renderPills();
    renderDrawer();
  }

  function edgeRow(label, value) { return value === null || value === undefined || value === '' ? null : h('tr', null, h('th', null, label), h('td', null, value)); }

  function renderEdgeDrawer() {
    var sem = selectedEdge;
    drawer.hidden = false;
    var meta = R.KIND_META[sem.kind] || R.KIND_META.assoc;
    var anchors = sem.relator ? m.anchorsOfEntity(sem.relator) : sem.fact ? m.anchorsOfFact(sem.fact) : [];
    var lit = function (v) { return v === null || v === undefined ? null : typeof v === 'string' ? v : JSON.stringify(v); };
    d.replace(drawer,
      h('div', {'class': 'gd-head'}, h('span', {'class': 'gd-kind rk-' + sem.kind, title: meta.title}, meta.glyph + ' ' + sem.kind), ' ',
        h('strong', null, sem.verb),
        d.button('×', function () { clearSelection(); }, {'class': 'act gd-x', 'aria-label': 'Close drawer'})),
      h('p', {'class': 'gd-route'}, P(sem.from, 'entity'), h('span', {'class': 'gd-verb'}, ' —' + sem.label + '→ '), P(sem.to, 'entity')),
      h('p', {'class': 'gd-route mut'}, 'inverse: ', P(sem.to, 'entity'), ' —' + sem.inverseLabel + '→ ', P(sem.from, 'entity')),
      h('table', {'class': 'grid gd-facts'}, h('tbody', null,
        edgeRow('relator', sem.relator ? P(sem.relator, 'entity') : null),
        edgeRow('name', sem.relator ? sem.name : null),
        edgeRow('predicate', sem.fact ? P(sem.pred, 'predicate') : sem.relator ? null : sem.pred),
        edgeRow('relation-kind', (sem.relationKind && sem.relationKind !== sem.kind ? sem.relationKind + ' → ' : '') + sem.kind),
        edgeRow('cardinality', sem.cardinality ? sem.cardinality + (sem.card && sem.card !== sem.cardinality ? ' (drawn ' + sem.card + ')' : '') : null),
        edgeRow('mutability', lit(sem.mutability)),
        edgeRow('domain → range', sem.relator ? h('span', null, P(sem.domain, 'entity'), ' → ', P(sem.range, 'entity')) : null),
        edgeRow('inverse slug', sem.inverseSlug),
        edgeRow('fact', sem.fact && sem.fact.id ? P(sem.fact, 'fact', {label: d.shortId(sem.fact.id) + ' (' + (sem.fact.status || 'pending') + ')'}) : null),
        edgeRow('status', sem.fact && sem.fact.status !== 'active' ? sem.fact.status : null))),
      anchors.length ? h('div', {'class': 'gd-anchors'}, h('span', {'class': 'mut'}, 'anchors: '),
        Cart.prose.join(anchors.slice(0, 8).map(function (a) { return P(a, 'anchor', {label: a.anchor_key}); })),
        anchors.length > 8 ? h('span', {'class': 'mut'}, ' +' + (anchors.length - 8)) : null) : null,
      h('div', {'class': 'gd-actions'},
        sem.relator && ctx.isEnabled('inspector') ? d.button('Open relator in Inspector', function () { ctx.navigate('inspector', sem.relator, 'entity'); }) : null,
        sem.fact && !sem.relator && ctx.isEnabled('inspector') ? d.button('Inspect subject', function () { ctx.navigate('inspector', sem.fact.subject, 'entity'); }) : null,
        ctx.isEnabled('compass') ? d.button('Compass: ' + R.clip(m.label(sem.from), 18), function () { ctx.navigate('compass', sem.from, 'entity'); }) : null,
        ctx.isEnabled('compass') ? d.button('Compass: ' + R.clip(m.label(sem.to), 18), function () { ctx.navigate('compass', sem.to, 'entity'); }) : null,
        d.button('Select ' + R.clip(m.label(sem.from), 14), function () { selectNode(sem.from, {center: true}); }),
        d.button('Select ' + R.clip(m.label(sem.to), 14), function () { selectNode(sem.to, {center: true}); })));
  }

  function renderDrawer() {
    if (selectedEdge) { renderEdgeDrawer(); return; }
    if (!selected) { drawer.hidden = true; return; }
    var q = selected, n = U.nodes.get(q), e = n ? n.e : null;
    drawer.hidden = false;
    var fs = L.facetSummary(m, q);
    var facts = (n && n.own ? m.factsAbout(q) : []).slice().sort(function (a, b) { return a.predicate < b.predicate ? -1 : a.predicate > b.predicate ? 1 : 0; });
    var missing = n && n.own ? m.missingFacets(q) : {pillar: [], schema: []};
    var incoming = (m.byObject.get(q) || []).length;
    var writable = n && n.own && m.mode !== 'synthesize';
    d.replace(drawer,
      h('div', {'class': 'gd-head'}, h('strong', null, P(q, 'entity')), ' ',
        h('span', {'class': 'meta meta-' + (n ? n.kind : 'general')}, n ? n.kind : '?'),
        n && n.imported ? h('span', {'class': 'mut'}, ' imported') : null,
        d.button('×', function () { clearSelection(); }, {'class': 'act gd-x', 'aria-label': 'Close drawer'})),
      e && e.summary ? h('p', {'class': 'gd-sum'}, e.summary) : null,
      h('div', {'class': 'gd-facets mut'}, fs.total ? 'facets ' + fs.done + '/' + fs.total + ' (' + fs.state + ')' : fs.state === 'stub' ? 'stub entity' : 'no tracked facets'),
      missing.pillar.length || missing.schema.length ? h('div', {'class': 'gd-missing'}, 'missing: ',
        Cart.prose.join(missing.pillar.concat(missing.schema).map(function (p) {
          return P({qid: q, predicate: p, cluster: ctx.cluster}, 'missing-facet', {label: p});
        }))) : null,
      facts.length ? h('table', {'class': 'grid gd-facts'}, h('tbody', null, facts.slice(0, 14).map(function (f) {
        return h('tr', {'class': f.status === 'disputed' ? 'disputed' : null}, h('td', null, P(f.predicate, 'predicate')), h('td', null, factValue(f)));
      }))) : h('p', {'class': 'mut'}, n && n.own ? 'No live facts.' : 'Defined in another cluster.'),
      facts.length > 14 ? h('p', {'class': 'mut'}, '… ' + (facts.length - 14) + ' more in the Inspector') : null,
      h('p', {'class': 'mut'}, incoming + ' incoming fact(s)'),
      h('div', {'class': 'gd-actions'},
        writable ? d.button('Quick tell…', function () { Cart.cmd.quickAssert(ctx.cluster, q, null, {view: VIEW}).catch(function () {}); }) : null,
        writable ? d.button('Connect from here', function () { startConnect(q); }) : null,
        d.button(pins.has(q) ? 'Unpin' : 'Pin', function () { setPinned(q, !pins.has(q)); }),
        d.button('Ego', function () { egoAt(q); }, {title: 'Show the 1-hop neighbourhood'}),
        d.button(ctx.selection.has(q) ? 'Deselect' : 'Select', function () { ctx.select(q, !ctx.selection.has(q)); renderDrawer(); },
          {title: 'Shared selection used by Cards and other views'})),
      h('div', {'class': 'gd-open'}, h('span', {'class': 'mut'}, 'Open in '), L.navButtons(ctx, q, 'entity', ['inspector', 'compass', 'containment', 'cards', 'hierarchy', 'jtms'])));
  }

  var search = h('input', {type: 'search', size: 18, placeholder: 'find entity…', 'aria-label': 'Find entity'});
  var runSearch = d.debounce(function () {
    var v = search.value.trim().toLowerCase();
    searchHits = [];
    searchIdx = -1;
    if (v) U.nodes.forEach(function (n) {
      if (n.label.toLowerCase().indexOf(v) >= 0 || n.qid.toLowerCase().indexOf(v) >= 0) searchHits.push(n.qid);
    });
    searchHits.sort(function (a, b) {
      var la = U.nodes.get(a).label.toLowerCase(), lb = U.nodes.get(b).label.toLowerCase();
      return (la === v ? 0 : 1) - (lb === v ? 0 : 1) || U.nodes.get(b).degree - U.nodes.get(a).degree;
    });
    if (!showAllOverride && !filters.type && filters.ego === 'all' && U.nodes.size > LARGE_GRAPH_THRESHOLD &&
        ((v && searchHits.length > 0 && searchHits.length <= LARGE_GRAPH_THRESHOLD) || (vis && vis.guard && vis.guard.mode === 'search'))) {
      autoFitPending = true;
      rebuild({alpha: 0.5});
    } else {
      applyClasses();
    }
    setStatus(v ? searchHits.length + ' match(es); Enter jumps' : '');
  }, 150);
  search.addEventListener('input', runSearch);
  search.addEventListener('keydown', function (ev) {
    if (ev.key !== 'Enter') return;
    ev.preventDefault();
    if (!searchHits.length) { Cart.toast('No match', search.value, 'warn'); return; }
    searchIdx = (searchIdx + 1) % searchHits.length;
    selectNode(searchHits[searchIdx], {center: true});
  });

  var controls = h('div', {'class': 'gcontrols'});

  function pillFor(kind, count) {
    var off = !!filters.kinds[kind];
    return h('button', {type: 'button', 'class': 'gpill k-' + kind + (off ? ' off' : ''), 'aria-pressed': String(!off),
      title: (off ? 'Show ' : 'Hide ') + kind,
      onclick: function () { filters.kinds[kind] = !off; saveFilters(); rebuild(); }},
    d.svg('svg', {width: 12, height: 12, viewBox: '-7 -7 14 14', 'class': 'gswatch'}, shapeEl(kind, 5)), ' ', kind, h('span', {'class': 'mut'}, ' ' + count));
  }

  function predicateMenu() {
    var preds = Array.from(U.preds.keys()).sort();
    var off = preds.filter(function (p) { return filters.preds[p]; }).length;
    var box = h('details', {'class': 'gpreds'}, h('summary', null, 'Predicates' + (off ? ' (' + off + ' hidden)' : '')),
      h('div', {'class': 'gpreds-body'},
        h('div', {'class': 'bar'}, d.button('All', function () { filters.preds = {}; saveFilters(); rebuild(); }),
          d.button('None', function () { preds.forEach(function (p) { filters.preds[p] = true; }); saveFilters(); rebuild(); })),
        preds.map(function (p) {
          var cb = h('input', {type: 'checkbox', checked: !filters.preds[p], onchange: function () {
            if (cb.checked) delete filters.preds[p]; else filters.preds[p] = true;
            saveFilters(); rebuild();
          }});
          return h('label', {'class': 'menu-row'}, cb, ' ', p, h('span', {'class': 'mut'}, ' ' + U.preds.get(p) + ' · ' + familyOf(p)));
        })));
    box.open = !!filterBar.querySelector('details.gpreds[open]');
    return box;
  }

  function sel(options, value, label, onchange) {
    return d.field(label, d.select(options, value, {onchange: function (ev) { onchange(ev.target.value); }}));
  }

  function check(label, value, onchange, title) {
    var cb = h('input', {type: 'checkbox', checked: value, onchange: function () { onchange(cb.checked); }});
    return h('label', {'class': 'field', title: title || null}, cb, ' ', label);
  }

  var freezeBtn = d.button('Freeze', function () {
    frozen = !frozen;
    if (frozen) { if (sim) sim.stop(); syncPositions(); setStatus('Layout frozen and saved.'); }
    else { if (sim) sim.reheat(0.3); runSim(); }
    saveLayout(); syncButtons();
  }, {title: 'Stop the simulation and keep positions for this cluster'});
  var connectBtn = d.button('Connect edge', function () { if (connectMode) cancelConnect(); else startConnect(null); },
    {title: 'Tell a relation between two entities (or Shift+drag between nodes)'});
  var typeSel = h('select', {'aria-label': 'Schema type filter', onchange: function (ev) {
    filters.type = ev.target.value;
    autoFitPending = true;
    rebuild({alpha: 0.6});
  }});
  var egoSel = d.select([['all', 'All'], ['1', '1-hop'], ['2', '2-hop']], filters.ego, {'aria-label': 'Ego mode',
    onchange: function (ev) { filters.ego = ev.target.value; saveFilters(); rebuild({alpha: 0.5}); }});
  var labelSel = d.select([['auto', 'auto'], ['all', 'all'], ['hubs', 'hubs'], ['none', 'none']], filters.labels, {'aria-label': 'Label density',
    onchange: function (ev) { filters.labels = ev.target.value; saveFilters(); applyClasses(); labelZoomClass(); }});
  var edgeLabelSel = d.select([['auto', 'auto'], ['always', 'always'], ['hover', 'hover'], ['off', 'off']], filters.edgeLabels || 'auto',
    {'aria-label': 'Edge label mode', title: 'auto: verb pills on every edge up to ' + EDGE_PILLS_AUTO + ' visible edges, otherwise on the hovered or selected node\'s edges',
      onchange: function (ev) { filters.edgeLabels = ev.target.value; saveFilters(); applyClasses(); renderPills(); }});
  var topBar = h('div', {'class': 'bar grow'},
    search, d.field('Type', typeSel), d.field('Ego', egoSel), d.field('Labels', labelSel), d.field('Edges', edgeLabelSel),
    d.button('\u2212', function () { pz.zoom(1.25); }, {'aria-label': 'Zoom out'}),
    d.button('+', function () { pz.zoom(0.8); }, {'aria-label': 'Zoom in'}),
    d.button('Fit', function () { fitView(true); }),
    d.button('Reset', function () {
      pos.clear(); pins.clear(); frozen = false; autoFitPending = true; pz.resetUserMoved();
      saveLayout(); syncButtons(); rebuild({alpha: 1});
    }, {title: 'Forget positions and pins, re-run the layout'}),
    freezeBtn, connectBtn,
    d.button('PNG', function () { L.exportPng(svg, m.id + '-graph.png', 2).catch(function (e) { Cart.toast('Export failed', d.fail(e), 'bad'); }); }),
    d.button('SVG', function () { L.exportSvg(svg, m.id + '-graph.svg'); }),
    badge, subsetEl, guardEl, status);
  var filterBar = h('div', {'class': 'bar gfilters'});
  d.add(controls, topBar, filterBar);

  function syncTypeSelect() {
    var types = typeCounts(U.nodes);
    if (filters.type && !types.some(function (t) { return t.type === filters.type; })) filters.type = '';
    d.clear(typeSel);
    d.add(typeSel, h('option', {value: '', selected: !filters.type}, 'all types'));
    types.forEach(function (t) {
      d.add(typeSel, h('option', {value: t.type, selected: filters.type === t.type}, t.type + ' (' + t.count + ')'));
    });
    typeSel.disabled = !types.length;
  }

  function syncButtons() {
    d.replace(freezeBtn, frozen ? 'Unfreeze' : 'Freeze');
    freezeBtn.setAttribute('aria-pressed', String(frozen));
    d.replace(connectBtn, connectMode ? 'Cancel connect' : 'Connect edge');
    connectBtn.setAttribute('aria-pressed', String(connectMode));
    egoSel.value = filters.ego;
    labelSel.value = filters.labels;
    edgeLabelSel.value = filters.edgeLabels || 'auto';
    if (U) syncTypeSelect();
  }

  function legendBar() {
    var counts = {};
    U.edges.forEach(function (e) { counts[e.relKind] = (counts[e.relKind] || 0) + 1; });
    return h('span', {'class': 'sem-legend', role: 'group', 'aria-label': 'Edge kinds'}, R.KINDS.map(function (k) {
      var meta = R.KIND_META[k], off = !!filters.edgeKinds[k];
      return h('button', {type: 'button', 'class': 'rk-' + k + (off ? ' off' : ''), 'aria-pressed': String(!off),
        title: (off ? 'Show ' : 'Hide ') + meta.title + (counts[k] ? '' : ' (none in this cluster)'),
        onclick: function () {
          if (off) delete filters.edgeKinds[k]; else filters.edgeKinds[k] = true;
          saveFilters(); rebuild();
        }}, h('span', {'class': 'sem-g'}, meta.glyph), ' ', meta.label, R.legendGlyph(mid, k), h('span', {'class': 'mut'}, String(counts[k] || 0)));
    }));
  }

  function renderControls() {
    if (!U) return;
    syncButtons();
    var counts = {};
    U.nodes.forEach(function (n) { counts[n.kind] = (counts[n.kind] || 0) + 1; });
    var anyImported = false;
    U.nodes.forEach(function (n) { if (n.imported) anyImported = true; });
    d.replace(filterBar,
      check('Collapse relations', filters.collapse !== false, function (v) {
        filters.collapse = v; saveFilters(); U = null; rebuild({alpha: 0.4});
        if (selected && !U.nodes.has(selected)) { selected = null; drawer.hidden = true; } else renderDrawer();
      }, 'Draw each reified :relation entity as one labelled edge between its domain and range, and hide structural-relations edges it makes redundant'),
      legendBar(),
      L.KNOWN_KINDS.concat(['stub', 'other']).filter(function (k) { return counts[k]; }).map(function (k) { return pillFor(k, counts[k]); }),
      sel([['all', 'all families']].concat(FAMILIES.map(function (f) { return [f, f]; })), filters.family, 'Family', function (v) {
        filters.family = v; saveFilters(); rebuild();
      }),
      predicateMenu(),
      anyImported ? check('imported', filters.imported, function (v) { filters.imported = v; saveFilters(); rebuild(); }) : null,
      check('retracted', filters.retracted, function (v) { filters.retracted = v; saveFilters(); rebuild(); }, 'Show retracted and superseded edges ghosted'),
      check('unlinked', filters.unlinked, function (v) { filters.unlinked = v; saveFilters(); rebuild(); }, 'Show entities with no visible edges'));
  }

  var drag = null;
  svg.addEventListener('pointerdown', function (ev) {
    if (ev.button !== 0 || Cart.context.top()) return;
    var g = ev.target.closest ? ev.target.closest('.gn') : null;
    if (!g || !sim) return;
    var i = Number(g.getAttribute('data-i'));
    drag = {i: i, id: ev.pointerId, x: ev.clientX, y: ev.clientY, moved: false, connect: ev.shiftKey && m.mode !== 'synthesize'};
    if (svg.setPointerCapture) svg.setPointerCapture(ev.pointerId);
  });
  svg.addEventListener('pointermove', function (ev) {
    if (!drag || ev.pointerId !== drag.id) {
      var g = ev.target.closest ? ev.target.closest('.gn') : null;
      var q = g ? simNodes[Number(g.getAttribute('data-i'))].id : null;
      if (q !== hover) { hover = q; if (focusMode() || filters.edgeLabels === 'off') { applyClasses(); renderPills(); } }
      return;
    }
    if (!drag.moved && Math.abs(ev.clientX - drag.x) + Math.abs(ev.clientY - drag.y) < 4) return;
    drag.moved = true;
    var w = pz.toWorld(ev.clientX, ev.clientY);
    var sn = simNodes[drag.i];
    if (drag.connect) {
      rubber.setAttribute('x1', sn.x.toFixed(1)); rubber.setAttribute('y1', sn.y.toFixed(1));
      rubber.setAttribute('x2', w.x.toFixed(1)); rubber.setAttribute('y2', w.y.toFixed(1));
      rubber.setAttribute('visibility', 'visible');
      return;
    }
    sim.pin(drag.i, w.x, w.y);
    if (!frozen) { sim.target(0.25); runSim(); }
    paint();
  });
  function endDrag(ev) {
    if (!drag || ev.pointerId !== drag.id) return;
    var dr = drag;
    drag = null;
    if (!dr.moved) return;
    L.suppressNextClick();
    var q = simNodes[dr.i].id;
    if (dr.connect) {
      rubber.setAttribute('visibility', 'hidden');
      var hit = document.elementFromPoint(ev.clientX, ev.clientY);
      var g = hit && hit.closest ? hit.closest('.gn') : null;
      if (g && svg.contains(g)) connect(q, simNodes[Number(g.getAttribute('data-i'))].id);
      return;
    }
    if (sim) sim.target(0);
    pins.add(q);
    syncPositions();
    saveLayout();
    updateBadge();
  }
  svg.addEventListener('pointerup', endDrag);
  svg.addEventListener('pointercancel', endDrag);
  svg.addEventListener('dblclick', function (ev) {
    var g = ev.target.closest ? ev.target.closest('.gn') : null;
    if (!g) return;
    ev.preventDefault();
    var q = simNodes[Number(g.getAttribute('data-i'))].id;
    if (pins.has(q)) setPinned(q, false);
  });
  function onKey(ev) {
    if (ev.key === 'Escape' && connectMode && !Cart.context.top()) cancelConnect();
  }
  document.addEventListener('keydown', onKey);

  d.replace(el, h('div', {'class': 'graphview'}, controls, h('div', {'class': 'gbody'}, stage, drawer)));

  function start() {
    U = universe(m, ctx.cluster, filters.collapse !== false);
    if (ctx.focus && Cart.presentation.isa(ctx.focus.type, 'entity') && U.nodes.has(ctx.focus.obj)) selected = ctx.focus.obj;
    rebuild();
    if (selected) { renderDrawer(); centerOn(selected, false); }
  }
  start();
  ctx.onSelection(function () { applyClasses(); if (selected) renderDrawer(); });

  var api = {
    has: function (q) { return !!(U && U.nodes.has(q)); },
    click: clickNode,
    ego: egoAt,
    pin: function (q) { setPinned(q, !pins.has(q)); },
    isPinned: function (q) { return pins.has(q); },
    connectFrom: function (q) { startConnect(q); },
    edge: function (sem) { selectEdge(sem); }
  };
  live.instance = api;

  return {
    focus: function (obj, type) {
      if (Cart.presentation.isa(type, 'entity') && U && U.nodes.has(obj)) selectNode(obj, {silent: true, center: true});
    },
    refresh: function (nm) {
      m = nm;
      syncPositions();
      U = null;
      rebuild({alpha: 0.2});
      if (selected && !U.nodes.has(selected)) { selected = null; drawer.hidden = true; }
      else renderDrawer();
    },
    unmount: function () {
      if (sim) sim.stop();
      pz.destroy();
      document.removeEventListener('keydown', onKey);
      if (live.instance === api) live.instance = null;
    }
  };
}

L.graph = {
  LARGE_GRAPH_THRESHOLD: LARGE_GRAPH_THRESHOLD,
  SUBSET_BYPASS_CAP: SUBSET_BYPASS_CAP,
  BACKBONE_CAP: BACKBONE_CAP,
  BULK_TYPE_THRESHOLD: BULK_TYPE_THRESHOLD,
  typeCounts: typeCounts,
  isSubsetForCluster: isSubsetForCluster,
  applySubsetFilter: applySubsetFilter,
  selectBackbone: selectBackbone,
  applyLargeGraphGuard: applyLargeGraphGuard
};

L.registerView({
  id: VIEW, label: 'Graph', group: 'explore', order: 80, needs: ['jsonl'],
  mount: mountGraph
});

function inGraph(q, ctx) { return ctx.view === VIEW && !!live.instance && live.instance.has(q); }

Cart.translator({name: 'Inspect edge', from: 'semantic-edge', gesture: 'left', view: VIEW, priority: 6,
  test: function (e, ctx) { return ctx.view === VIEW && !!live.instance; },
  doc: function (e) { return 'Show ' + e.verb + ' (' + e.kind + ') in the edge drawer'; },
  run: function (e) { live.instance.edge(e); }});

Cart.translator({name: 'Select in graph', from: 'entity', gesture: 'left', view: VIEW, priority: 4,
  test: inGraph, doc: function (q) { return 'Select ' + Cart.presentation.describe(q, 'entity') + ' and show it in the drawer'; },
  run: function (q) { live.instance.click(q); }});
Cart.translator({name: 'Ego-focus in graph', from: 'entity', gesture: 'middle', view: VIEW, priority: 4,
  test: inGraph, doc: 'Show this entity\'s neighbourhood',
  run: function (q) { live.instance.ego(q); }});
Cart.translator({name: 'Pin / unpin node', from: 'entity', view: VIEW, priority: 2,
  test: inGraph, run: function (q) { live.instance.pin(q); }});
Cart.translator({name: 'Connect edge from here…', from: 'entity', view: VIEW, priority: 2,
  test: function (q, ctx) { return inGraph(q, ctx) && !!ctx.model && ctx.model.mode !== 'synthesize'; },
  run: function (q) { live.instance.connectFrom(q); }});
Cart.translator({name: 'Show in Graph', from: 'entity', view: VIEW, priority: 0,
  test: function (q, ctx) { return ctx.view !== VIEW; },
  run: function (q, ctx) { ctx.navigate(VIEW, q, 'entity'); }});
