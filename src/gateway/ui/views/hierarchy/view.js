'use strict';
var d = Cart.dom, h = d.h, P = Cart.present, S = Cart.store, L = Cart.lib.layout;

var VIEW = 'hierarchy';
var CHILD_TO_PARENT = ['supertype', 'subsumed-by', 'is-a', 'isa', 'instance-of', 'subclass-of', 'kind-of', 'subtype-of', 'specializes'];
var PARENT_TO_CHILD = ['subsumes', 'has-subtype', 'has-instance'];
var DERIVED_FROM = ['derived-from', 'derives-from'];
var COLLAPSE_ABOVE = 400;
var COLLAPSE_DEPTH = 2;
var EDGE_LABELS_MAX = 300;
var live = {instance: null};
var markerSeq = 0;

var PRESETS = [['taxonomy', 'Taxonomy'], ['lineage', 'Derivation lineage'], ['predicate', 'Any predicate']];

function defaults() {
  return {preset: 'taxonomy', pred: '', invert: false, orientation: 'down', merge: true, edgeStyle: 'bezier',
    labels: false, isolated: false, types: true, alignments: true};
}

function loadSettings() {
  var s = d.storeJson('cart.hierarchy.settings');
  return Object.assign(defaults(), s && typeof s === 'object' ? s : {});
}

function GraphData(m) {
  this.m = m;
  this.nodes = new Map();
  this.out = new Map();
  this.parents = new Map();
}

GraphData.prototype.entity = function (qid) {
  var n = this.nodes.get(qid);
  if (n) return n;
  var e = this.m.entity(qid);
  n = {id: qid, kind: 'entity', obj: qid, ptype: 'entity', label: this.m.label(qid), meta: L.kindOf(e),
    imported: !this.m.entities.has(qid), ghost: false, cls: ''};
  this.nodes.set(qid, n);
  return n;
};

GraphData.prototype.type = function (name) {
  var id = 'type:' + name;
  var n = this.nodes.get(id);
  if (!n) this.nodes.set(id, n = {id: id, kind: 'type', obj: name, ptype: 'type', label: name, meta: 'type', ghost: false, cls: 'type'});
  return n;
};

GraphData.prototype.edge = function (from, to, info) {
  if (from === to) return;
  var list = this.out.get(from);
  if (!list) this.out.set(from, list = []);
  if (list.some(function (x) { return x.id === to && x.label === info.label; })) return;
  list.push(Object.assign({id: to}, info));
  var ps = this.parents.get(to);
  if (!ps) this.parents.set(to, ps = new Set());
  ps.add(from);
};

GraphData.prototype.finish = function (includeIsolated, rootRank) {
  var self = this;
  var roots = [], isolated = [];
  this.nodes.forEach(function (n, id) {
    var hasParent = self.parents.has(id), hasKids = (self.out.get(id) || []).length > 0;
    if (hasParent) return;
    if (!hasKids) { isolated.push(id); if (!includeIsolated) return; }
    roots.push(id);
  });
  roots.sort(function (a, b) {
    var ra = rootRank ? rootRank(a) : 0, rb = rootRank ? rootRank(b) : 0;
    if (ra !== rb) return ra - rb;
    var la = self.nodes.get(a).label.toLowerCase(), lb = self.nodes.get(b).label.toLowerCase();
    return la < lb ? -1 : la > lb ? 1 : 0;
  });
  this.roots = roots;
  this.isolated = isolated;
  this.out.forEach(function (list) {
    list.sort(function (a, b) {
      var la = self.nodes.get(a.id).label.toLowerCase(), lb = self.nodes.get(b.id).label.toLowerCase();
      return la < lb ? -1 : la > lb ? 1 : 0;
    });
  });
  return this;
};

function liveEntityFacts(m, preds, cluster) {
  var out = [];
  preds.forEach(function (p) {
    (m.byPredicate.get(p) || []).forEach(function (f) { if (S.objectQid(f)) out.push({f: f, pending: false}); });
  });
  Cart.cmd.pendingFacts(cluster).forEach(function (f) {
    if (preds.indexOf(f.predicate) >= 0 && f.object && typeof f.object.entity === 'string') out.push({f: f, pending: true});
  });
  return out;
}

function taxonomy(m, s, cluster) {
  var g = new GraphData(m);
  m.entities.forEach(function (e) { g.entity(e.qid); });
  var retracting = Cart.cmd.pendingRetractions(cluster);
  function info(rec, kind) {
    var f = rec.f;
    return {label: f.predicate, cls: (rec.pending ? 'pending' : '') + (f.id && retracting.has(f.id) ? ' retracting' : '') + (kind ? ' ' + kind : ''),
      obj: f, ptype: rec.pending ? 'pending-fact' : 'fact'};
  }
  liveEntityFacts(m, CHILD_TO_PARENT, cluster).forEach(function (rec) {
    var f = rec.f, parent = f.object.entity;
    g.entity(parent); g.entity(f.subject);
    g.edge(parent, f.subject, info(rec));
  });
  liveEntityFacts(m, PARENT_TO_CHILD, cluster).forEach(function (rec) {
    var f = rec.f, child = f.object.entity;
    g.entity(child); g.entity(f.subject);
    g.edge(f.subject, child, info(rec));
  });
  m.alignments.forEach(function (a) {
    if (a.alignment_rel !== 'subsumes' || !a.left || !a.right) return;
    g.entity(a.left); g.entity(a.right);
    g.edge(a.left, a.right, {label: 'subsumes', cls: 'align', obj: a, ptype: 'alignment'});
  });
  if (s.types && m.schema.size) {
    m.schema.forEach(function (card, type) {
      g.type(type);
      if (card.parent_type) { g.type(card.parent_type); g.edge('type:' + card.parent_type, 'type:' + type, {label: 'parent_type', cls: 'schema'}); }
    });
    m.entities.forEach(function (e) {
      if (!e.type) return;
      g.type(e.type);
      g.edge('type:' + e.type, e.qid, {label: 'type', cls: 'schema'});
    });
  }
  var rootFacts = new Set((m.byPredicate.get('root') || []).map(function (f) { return f.subject; }));
  return g.finish(s.isolated, function (id) { return id.indexOf('type:') === 0 ? 0 : rootFacts.has(id) ? 1 : 2; });
}

function lineage(m, s, cluster) {
  var g = new GraphData(m);
  var lineageOf = new Map();
  m.derivations.forEach(function (dv) {
    var id = 'deriv:' + dv.id;
    var n = {id: id, kind: 'derivation', obj: dv, ptype: 'derivation', label: dv.operator + (dv.lineage_id ? ' · ' + d.shortId(dv.lineage_id) : ''),
      meta: 'derivation', ghost: dv.status === 'superseded', cls: 'op' + (dv.status === 'stale-needs-review' ? ' stale' : '')};
    g.nodes.set(id, n);
    lineageOf.set(id, dv.lineage_id || dv.id);
    (dv.source_entities || []).forEach(function (q) { g.entity(q); g.edge(q, id, {label: 'source', cls: n.ghost ? 'ghost' : '', obj: dv, ptype: 'derivation'}); });
    (dv.target_entities || []).forEach(function (q) { g.entity(q); g.edge(id, q, {label: dv.operator, cls: n.ghost ? 'ghost' : '', obj: dv, ptype: 'derivation'}); });
  });
  liveEntityFacts(m, DERIVED_FROM, cluster).forEach(function (rec) {
    var f = rec.f;
    g.entity(f.subject); g.entity(f.object.entity);
    g.edge(f.object.entity, f.subject, {label: f.predicate, cls: rec.pending ? 'pending' : '', obj: f, ptype: rec.pending ? 'pending-fact' : 'fact'});
  });
  if (s.alignments) {
    m.alignments.forEach(function (a) {
      if (!a.left || !a.right) return;
      g.entity(a.left); g.entity(a.right);
      g.edge(a.left, a.right, {label: a.alignment_rel, cls: 'align', obj: a, ptype: 'alignment'});
    });
  }
  var lineageRank = new Map(), next = 0;
  return g.finish(s.isolated, function (id) {
    var l = lineageOf.get(id);
    if (l === undefined) return 1e9;
    if (!lineageRank.has(l)) lineageRank.set(l, next++);
    return lineageRank.get(l);
  });
}

function byPredicate(m, s, cluster) {
  var g = new GraphData(m);
  if (!s.pred) return g.finish(false);
  liveEntityFacts(m, [s.pred], cluster).forEach(function (rec) {
    var f = rec.f, a = f.subject, b = f.object.entity;
    g.entity(a); g.entity(b);
    var info = {label: f.predicate, cls: rec.pending ? 'pending' : '', obj: f, ptype: rec.pending ? 'pending-fact' : 'fact'};
    if (s.invert) g.edge(b, a, info); else g.edge(a, b, info);
  });
  if (s.isolated) m.entities.forEach(function (e) { g.entity(e.qid); });
  return g.finish(s.isolated);
}

function taxonomyPredicate(m) {
  var best = 'supertype', count = -1;
  CHILD_TO_PARENT.concat(PARENT_TO_CHILD).forEach(function (p) {
    var c = (m.byPredicate.get(p) || []).length;
    if (c > count) { best = p; count = c; }
  });
  return count > 0 ? best : 'supertype';
}

function mountHierarchy(el, ctx) {
  var m = ctx.model;
  var s = loadSettings();
  var G = null, R = null, job = null;
  var collapsed = new Set(), autoCollapsed = false;
  var selected = null, focusId = null;
  var needFit = true;
  var mid = 'h-arrow-' + (++markerSeq);
  var keyEls = new Map();

  var svg = d.svg('svg', {'class': 'hsvg', role: 'img', 'aria-label': 'Hierarchy of ' + m.id, preserveAspectRatio: 'xMidYMid meet'});
  d.add(svg, d.svg('defs', null, d.svg('marker', {id: mid, viewBox: '0 -4 8 8', refX: 8, refY: 0, markerWidth: 7, markerHeight: 7, orient: 'auto'},
    d.svg('path', {d: 'M0,-4L8,0L0,4Z', 'class': 'arrowhead'}))));
  var gEdges = d.svg('g', {'class': 'h-edges'}), gLabels = d.svg('g', {'class': 'h-elabels'}), gNodes = d.svg('g', {'class': 'h-nodes'});
  d.add(svg, gEdges, gLabels, gNodes);
  var pz = L.panZoom(svg, {maxFitScale: 1.6, onBackgroundClick: function () { if (focusId) setFocus(null); }});
  var status = h('span', {'class': 'hstatus mut', 'aria-live': 'polite'});
  var detail = h('div', {'class': 'hdetail'});
  var empty = h('div', {'class': 'hempty mut', hidden: true});
  var predBox = h('span', {'class': 'hpred'});
  var optBox = h('span', {'class': 'hopts'});

  function save() { d.storeJson('cart.hierarchy.settings', s); }
  function setStatus(t) { d.replace(status, t || ''); }

  function build() {
    if (s.preset === 'lineage') return lineage(m, s, ctx.cluster);
    if (s.preset === 'predicate') return byPredicate(m, s, ctx.cluster);
    return taxonomy(m, s, ctx.cluster);
  }

  function autoCollapse() {
    autoCollapsed = true;
    if (G.nodes.size <= COLLAPSE_ABOVE) return;
    var depth = new Map(), queue = G.roots.slice();
    queue.forEach(function (r) { depth.set(r, 0); });
    for (var i = 0; i < queue.length; i++) {
      var id = queue[i], dd = depth.get(id);
      var kids = G.out.get(id) || [];
      if (dd >= COLLAPSE_DEPTH && kids.length) { collapsed.add(id); continue; }
      kids.forEach(function (k) { if (!depth.has(k.id)) { depth.set(k.id, dd + 1); queue.push(k.id); } });
    }
  }

  function nodeSize(nd) {
    var n = G.nodes.get(nd.id);
    var label = n ? n.label : nd.id;
    var len = Math.min(label.length, 30);
    var w = Math.max(56, Math.min(230, len * 6.6 + 26));
    return {w: w, h: 24};
  }

  function relayout(opts) {
    opts = opts || {};
    if (job) job.cancel();
    if (!G || opts.rebuild) G = build();
    if (!autoCollapsed) autoCollapse();
    renderOptions();
    if (!G.roots.length) {
      R = null;
      d.clear(gEdges); d.clear(gNodes); d.clear(gLabels);
      empty.hidden = false;
      d.replace(empty, emptyMessage());
      setStatus('');
      renderDetail();
      return;
    }
    empty.hidden = true;
    var started = L.now();
    setStatus('Laying out…');
    job = L.layered.graphFromRootsAsync(G.roots, function (id) { return collapsed.has(id) ? [] : (G.out.get(id) || []); },
      {orientation: s.orientation, merge: s.merge, edgeStyle: s.edgeStyle, nodeSize: nodeSize, maxNodes: 2500});
    job.promise.then(function (res) {
      job = null;
      R = res;
      render();
      var truncated = res.nodes.some(function (n) { return n.truncated; });
      setStatus(res.nodes.length + ' nodes · ' + res.edges.length + ' edges' + (G.isolated.length && !s.isolated ? ' · ' + G.isolated.length + ' unconnected hidden' : '') +
        (res.cyclic ? ' · cycles broken' : '') + (truncated ? ' · truncated' : '') + ' · ' + Math.round(L.now() - started) + ' ms');
      if (needFit || opts.fit) { needFit = false; fit(); }
      if (opts.focus) setFocus(opts.focus, true);
      else if (focusId) applyFocus();
    }, function (e) { job = null; setStatus(''); Cart.toast('Layout failed', d.fail(e), 'bad'); });
  }

  function emptyMessage() {
    if (s.preset === 'predicate' && !s.pred) return 'Choose a predicate.';
    if (s.preset === 'lineage') return 'No derivations, derived-from facts or alignments in this cluster.';
    if (s.preset === 'predicate') return 'No entity-valued ' + s.pred + ' facts.';
    if (!G.isolated.length) return 'No entities in this cluster yet.';
    return G.isolated.length + ' entities, none linked by a taxonomy relation. Tick "unconnected" to list them' +
      (m.derivations.length || m.alignments.length ? ', or try Derivation lineage.' : '.');
  }

  function fit() {
    if (!R) return;
    pz.fit({x: 0, y: 0, w: Math.max(R.width, 1), h: Math.max(R.height, 1)}, 30, false);
  }

  function hasKids(id) { return (G.out.get(id) || []).length > 0; }

  function nodeEl(nd) {
    var n = G.nodes.get(nd.id) || {label: nd.id, kind: 'entity', obj: nd.id, ptype: 'entity', meta: 'other', cls: ''};
    var w = nd.w, hh = nd.h;
    var label = n.label.length > 30 ? n.label.slice(0, 29) + '…' : n.label;
    var cls = 'hbox m-' + n.meta + ' ' + (n.cls || '') + (n.ghost ? ' ghost' : '') + (n.imported ? ' imported' : '') + (nd.dup ? ' dup' : '') + (nd.shared ? ' shared' : '');
    var box = P(n.obj, n.ptype, {svg: true, tag: 'g', 'class': cls});
    d.add(box,
      d.svg('rect', {x: -w / 2, y: -hh / 2, width: w, height: hh, rx: n.kind === 'derivation' ? 11 : 3, 'class': 'hrect'}),
      d.svg('text', {'class': 'hlabel', 'text-anchor': 'middle', y: 4}, label),
      nd.dup ? d.svg('text', {'class': 'hbadge', x: w / 2 - 2, y: -hh / 2 - 2, 'text-anchor': 'end'}, '⧉') : null,
      nd.shared ? d.svg('text', {'class': 'hbadge', x: w / 2 - 2, y: -hh / 2 - 2, 'text-anchor': 'end'}, '⇶' + nd.indegree) : null,
      nd.truncated ? d.svg('text', {'class': 'hbadge', x: -w / 2 + 2, y: -hh / 2 - 2}, '…') : null);
    var group = d.svg('g', {'class': 'hn', transform: 'translate(' + nd.x.toFixed(1) + ',' + nd.y.toFixed(1) + ')', 'data-id': nd.id, 'data-key': nd.key}, box);
    if (!nd.dup && hasKids(nd.id)) {
      var down = s.orientation === 'down';
      var tx = down ? 0 : w / 2 + 8, ty = down ? hh / 2 + 8 : 0;
      var isCollapsed = collapsed.has(nd.id);
      var toggle = d.svg('g', {'class': 'htoggle', transform: 'translate(' + tx + ',' + ty + ')', tabindex: '0', role: 'button',
        'aria-label': (isCollapsed ? 'Expand ' : 'Collapse ') + n.label},
        d.svg('circle', {r: 6.5}), d.svg('text', {'text-anchor': 'middle', y: 3.5}, isCollapsed ? '+' : '−'));
      toggle.addEventListener('click', function (ev) { ev.stopPropagation(); toggleNode(nd.id, ev.altKey); });
      toggle.addEventListener('keydown', function (ev) { if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); toggleNode(nd.id, ev.altKey); } });
      d.add(group, toggle);
    }
    if (selected === nd.id && canAddChild(nd.id)) {
      var px = s.orientation === 'down' ? w / 2 + 10 : 0, py = s.orientation === 'down' ? 0 : -hh / 2 - 10;
      var plus = d.svg('g', {'class': 'hplus', transform: 'translate(' + px + ',' + py + ')', tabindex: '0', role: 'button', 'aria-label': 'Add child'},
        d.svg('circle', {r: 7}), d.svg('text', {'text-anchor': 'middle', y: 4}, '+'));
      plus.addEventListener('click', function (ev) { ev.stopPropagation(); addChild(nd.id); });
      plus.addEventListener('keydown', function (ev) { if (ev.key === 'Enter') { ev.preventDefault(); addChild(nd.id); } });
      d.add(group, plus);
    }
    return group;
  }

  function render() {
    d.clear(gEdges); d.clear(gNodes); d.clear(gLabels);
    keyEls = new Map();
    if (!R) return;
    var showLabels = s.labels && R.edges.length <= EDGE_LABELS_MAX;
    R.edges.forEach(function (e) {
      var cls = 'he ' + (e.cls || '') + (e.reversed ? ' back' : '');
      var path = e.obj && e.ptype ? P(e.obj, e.ptype, {svg: true, tag: 'path', 'class': cls}) : d.svg('path', {'class': cls});
      path.setAttribute('d', e.path);
      path.setAttribute('marker-end', 'url(#' + mid + ')');
      path.setAttribute('data-from', e.from);
      path.setAttribute('data-to', e.to);
      gEdges.appendChild(path);
      if (showLabels && e.points.length > 1) {
        var k = Math.floor((e.points.length - 1) / 2), a = e.points[k], b = e.points[k + 1];
        gLabels.appendChild(d.svg('text', {'class': 'helabel', x: ((a.x + b.x) / 2).toFixed(1), y: ((a.y + b.y) / 2).toFixed(1), 'text-anchor': 'middle'}, e.label || ''));
      }
    });
    R.nodes.forEach(function (nd) {
      var g = nodeEl(nd);
      keyEls.set(nd.key, g);
      gNodes.appendChild(g);
    });
    applySelection();
    renderDetail();
  }

  function applySelection() {
    keyEls.forEach(function (g) { g.classList.toggle('selected', g.getAttribute('data-id') === selected); });
  }

  function toggleNode(id, deep) {
    if (collapsed.has(id)) {
      collapsed.delete(id);
      if (deep) descendants(id).forEach(function (x) { collapsed.delete(x); });
    } else {
      collapsed.add(id);
    }
    relayout();
  }

  function descendants(id) {
    var out = new Set(), queue = [id];
    while (queue.length) {
      var x = queue.shift();
      (G.out.get(x) || []).forEach(function (k) { if (!out.has(k.id)) { out.add(k.id); queue.push(k.id); } });
    }
    return out;
  }

  function ancestorsInGraph(id) {
    var out = new Set(), queue = [id];
    while (queue.length) {
      var x = queue.shift();
      (G.parents.get(x) || new Set()).forEach(function (p) { if (!out.has(p)) { out.add(p); queue.push(p); } });
    }
    return out;
  }

  function setFocus(id, center) {
    focusId = id;
    if (!id) { applyFocus(); return; }
    if (!R || !R.nodes.some(function (n) { return n.id === id; })) {
      if (!G.nodes.has(id)) { Cart.toast('Not in this hierarchy', m.label(id), 'warn'); focusId = null; return; }
      var changed = false;
      ancestorsInGraph(id).forEach(function (a) { if (collapsed.delete(a)) changed = true; });
      if (G.isolated.indexOf(id) >= 0 && !s.isolated) { s.isolated = true; save(); relayout({rebuild: true, focus: id}); return; }
      if (changed) { relayout({focus: id}); return; }
    }
    applyFocus();
    if (center) centerOn(id);
  }

  function applyFocus() {
    if (!R) return;
    var keep = null;
    if (focusId) {
      keep = new Set();
      var up = new Map(), down = new Map();
      R.edges.forEach(function (e) {
        (down.get(e.from) || down.set(e.from, []).get(e.from)).push(e.to);
        (up.get(e.to) || up.set(e.to, []).get(e.to)).push(e.from);
      });
      var starts = R.nodes.filter(function (n) { return n.id === focusId; }).map(function (n) { return n.key; });
      [up, down].forEach(function (adj) {
        var seen = new Set(starts), queue = starts.slice();
        while (queue.length) {
          var k = queue.shift();
          (adj.get(k) || []).forEach(function (x) { if (!seen.has(x)) { seen.add(x); queue.push(x); } });
        }
        seen.forEach(function (x) { keep.add(x); });
      });
    }
    keyEls.forEach(function (g, key) {
      g.classList.toggle('dim', !!keep && !keep.has(key));
      g.classList.toggle('focus', !!focusId && g.getAttribute('data-id') === focusId);
    });
    Array.prototype.forEach.call(gEdges.childNodes, function (p) {
      p.classList.toggle('dim', !!keep && !(keep.has(p.getAttribute('data-from')) && keep.has(p.getAttribute('data-to'))));
    });
    gLabels.classList.toggle('dim', !!keep);
  }

  function centerOn(id) {
    var nd = R ? R.nodes.filter(function (n) { return n.id === id; })[0] : null;
    if (!nd) return;
    pz.centerOn(nd.x, nd.y, Math.min(pz.get().w, 900), true);
  }

  function select(id, opts) {
    opts = opts || {};
    selected = id;
    render();
    applyFocus();
    var n = G.nodes.get(id);
    if (!opts.silent && n && n.kind === 'entity') ctx.setFocus(id, 'entity');
  }

  function canAddChild(id) {
    var n = G && G.nodes.get(id);
    if (!n || n.kind !== 'entity' || m.mode === 'synthesize' || s.preset === 'lineage') return false;
    return s.preset === 'taxonomy' || !!s.pred;
  }

  function addChild(id) {
    if (!canAddChild(id)) return;
    if (s.preset === 'taxonomy') {
      var pred = taxonomyPredicate(m);
      var parentFirst = PARENT_TO_CHILD.indexOf(pred) >= 0;
      var o1 = parentFirst ? {subject: id, object: '', predicate: pred} : {subject: '', object: id, predicate: pred};
      o1.title = 'Add child under ' + m.label(id);
      o1.intro = 'Pick or type the child entity; the edge is told as ' + pred + '.';
      L.tellEdge(ctx, o1).catch(function () {});
      return;
    }
    var o = s.invert ? {subject: '', object: id} : {subject: id, object: ''};
    o.predicate = s.pred;
    o.title = 'Add ' + s.pred + ' child under ' + m.label(id);
    L.tellEdge(ctx, o).catch(function () {});
  }

  function renderDetail() {
    var n = selected && G ? G.nodes.get(selected) : null;
    if (!n) {
      d.replace(detail, h('span', {'class': 'mut'}, 'Click a node to select it. ± toggles a subtree (Alt: whole subtree). Middle-click focuses.'));
      return;
    }
    var kids = (G.out.get(n.id) || []).length, parents = (G.parents.get(n.id) || new Set()).size;
    var e = n.kind === 'entity' ? m.entity(n.id) : null;
    d.replace(detail,
      P(n.obj, n.ptype), ' ', h('span', {'class': 'meta meta-' + n.meta}, n.meta), ' ',
      h('span', {'class': 'mut'}, parents + ' parent(s) · ' + kids + ' child(ren)' + (n.imported ? ' · imported' : '')), ' ',
      e && e.summary ? h('span', {'class': 'hsum'}, e.summary.length > 120 ? e.summary.slice(0, 119) + '…' : e.summary) : null, ' ',
      canAddChild(n.id) ? d.button('+ child', function () { addChild(n.id); }, {'class': 'act primary', title: 'Tell a new child edge under this node'}) : null,
      kids ? d.button(collapsed.has(n.id) ? 'Expand' : 'Collapse', function () { toggleNode(n.id, false); }) : null,
      d.button(focusId === n.id ? 'Unfocus' : 'Focus', function () { setFocus(focusId === n.id ? null : n.id, true); }),
      n.kind === 'entity' ? L.navButtons(ctx, n.id, 'entity', ['inspector', 'graph', 'cards', 'jtms']) : null,
      n.kind === 'type' ? d.button('Inspector', function () { ctx.navigate('inspector', n.obj, 'type'); }) : null,
      n.kind === 'derivation' ? d.button('Inspector', function () { ctx.navigate('inspector', n.obj, 'derivation'); }) : null);
  }

  var search = h('input', {type: 'search', size: 18, placeholder: 'focus on…', 'aria-label': 'Focus on node'});
  search.addEventListener('keydown', function (ev) {
    if (ev.key !== 'Enter' || !G) return;
    ev.preventDefault();
    var v = search.value.trim().toLowerCase();
    if (!v) { setFocus(null); return; }
    var hits = [];
    G.nodes.forEach(function (n, id) {
      var l = n.label.toLowerCase();
      if (l === v || id.toLowerCase() === v) hits.unshift(id);
      else if (l.indexOf(v) >= 0 || id.toLowerCase().indexOf(v) >= 0) hits.push(id);
    });
    if (!hits.length) { Cart.toast('No match', search.value, 'warn'); return; }
    selected = hits[0];
    setFocus(hits[0], true);
    render();
    applyFocus();
    if (hits.length > 1) setStatus(hits.length + ' matches; showing ' + G.nodes.get(hits[0]).label);
  });

  function setting(key, value, opts) {
    s[key] = value;
    save();
    if (opts && opts.fit) needFit = true;
    if (opts && opts.reset) { collapsed = new Set(); autoCollapsed = false; focusId = null; }
    relayout({rebuild: !!(opts && opts.rebuild)});
  }

  function check(label, key, opts, title) {
    var cb = h('input', {type: 'checkbox', checked: !!s[key], onchange: function () { setting(key, cb.checked, opts); }});
    return h('label', {'class': 'field', title: title || null}, cb, ' ', label);
  }

  function renderOptions() {
    var preds = L.entityPredicates(m).filter(function (p) { return p.count > 0; });
    if (s.preset === 'predicate') {
      if (!s.pred && preds.length) s.pred = preds[0].slug;
      d.replace(predBox,
        d.select(preds.length ? preds.map(function (p) { return [p.slug, p.slug + ' (' + p.count + ')']; }) : [['', '(no entity-valued facts)']], s.pred,
          {'aria-label': 'Predicate', onchange: function (ev) { setting('pred', ev.target.value, {rebuild: true, reset: true, fit: true}); }}),
        ' ', check('invert', 'invert', {rebuild: true, reset: true, fit: true}, 'Draw object above subject'));
    } else {
      d.clear(predBox);
    }
    d.replace(optBox,
      s.preset === 'taxonomy' && m.schema.size ? check('schema types', 'types', {rebuild: true, reset: true, fit: true}, 'Include schema-card types and instance edges') : null,
      s.preset === 'lineage' ? check('alignments', 'alignments', {rebuild: true, reset: true, fit: true}) : null,
      check('unconnected', 'isolated', {rebuild: true, reset: true, fit: true}, 'Also list nodes with no edges in this preset'),
      check('edge labels', 'labels', null));
  }

  var orientBtn = d.button(s.orientation === 'down' ? 'Top-Down' : 'Left-Right', function () {
    s.orientation = s.orientation === 'down' ? 'right' : 'down';
    d.replace(orientBtn, s.orientation === 'down' ? 'Top-Down' : 'Left-Right');
    needFit = true;
    save();
    relayout();
  }, {title: 'Toggle orientation'});
  var mergeBtn = d.button(s.merge ? 'Shared: DAG' : 'Shared: Tree ⧉', function () {
    s.merge = !s.merge;
    d.replace(mergeBtn, s.merge ? 'Shared: DAG' : 'Shared: Tree ⧉');
    save();
    relayout();
  }, {title: 'DAG draws a shared node once with all its parents; Tree repeats it under each parent with a ⧉ marker'});

  var controls = h('div', {'class': 'bar hcontrols'},
    d.select(PRESETS, s.preset, {'aria-label': 'Preset', onchange: function (ev) { setting('preset', ev.target.value, {rebuild: true, reset: true, fit: true}); }}),
    predBox, orientBtn, mergeBtn,
    d.select([['bezier', 'curved'], ['ortho', 'orthogonal'], ['straight', 'straight']], s.edgeStyle,
      {'aria-label': 'Edge style', onchange: function (ev) { setting('edgeStyle', ev.target.value); }}),
    search,
    d.button('Expand all', function () { collapsed = new Set(); relayout({fit: true}); }),
    d.button('Collapse all', function () {
      collapsed = new Set(G ? G.roots.filter(hasKids) : []);
      relayout({fit: true});
    }),
    d.button('−', function () { pz.zoom(1.25); }, {'aria-label': 'Zoom out'}),
    d.button('+', function () { pz.zoom(0.8); }, {'aria-label': 'Zoom in'}),
    d.button('Fit', function () { fit(); }),
    d.button('SVG', function () { L.exportSvg(svg, m.id + '-hierarchy.svg'); }),
    d.button('PNG', function () { L.exportPng(svg, m.id + '-hierarchy.png', 2).catch(function (e) { Cart.toast('Export failed', d.fail(e), 'bad'); }); }),
    optBox, status);

  d.replace(el, h('div', {'class': 'hierview'}, controls, h('div', {'class': 'hstage'}, svg, empty), detail));

  G = build();
  var initialFocus = ctx.focus && Cart.presentation.isa(ctx.focus.type, 'entity') && G.nodes.has(ctx.focus.obj) ? ctx.focus.obj : null;
  if (initialFocus) selected = initialFocus;
  relayout({focus: initialFocus});

  var api = {
    has: function (obj, ptype) { return !!(G && G.nodes.has(idFor(obj, ptype))); },
    select: function (obj, ptype) { select(idFor(obj, ptype)); },
    focus: function (obj, ptype) { var id = idFor(obj, ptype); selected = id; setFocus(id, true); render(); applyFocus(); }
  };
  live.instance = api;

  return {
    focus: function (obj, type) {
      if (Cart.presentation.isa(type, 'entity') && G && G.nodes.has(obj)) { selected = obj; setFocus(obj, true); render(); applyFocus(); }
    },
    refresh: function (nm) {
      m = nm;
      relayout({rebuild: true});
    },
    unmount: function () {
      if (job) job.cancel();
      pz.destroy();
      if (live.instance === api) live.instance = null;
    }
  };
}

function idFor(obj, ptype) {
  if (ptype === 'type') return 'type:' + obj;
  if (ptype === 'derivation') return 'deriv:' + obj.id;
  return obj;
}

L.registerView({
  id: VIEW, label: 'Hierarchy', group: 'explore', order: 82, needs: ['jsonl'],
  mount: mountHierarchy
});

['entity', 'type', 'derivation'].forEach(function (type) {
  function here(o, ctx, p) { return ctx.view === VIEW && !!live.instance && live.instance.has(o, p ? p.type : type); }
  Cart.translator({name: 'Select in hierarchy', from: type, gesture: 'left', view: VIEW, priority: 4, test: here,
    doc: 'Select this node and show its detail bar',
    run: function (o, ctx, p) { live.instance.select(o, p ? p.type : type); }});
  Cart.translator({name: 'Focus in hierarchy', from: type, gesture: 'middle', view: VIEW, priority: 4, test: here,
    doc: 'Dim everything except ancestors and descendants',
    run: function (o, ctx, p) { live.instance.focus(o, p ? p.type : type); }});
});
Cart.translator({name: 'Show in Hierarchy', from: 'entity', view: VIEW, priority: 0,
  test: function (q, ctx) { return ctx.view !== VIEW; },
  run: function (q, ctx) { ctx.navigate(VIEW, q, 'entity'); }});
