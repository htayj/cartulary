'use strict';
var d = Cart.dom, h = d.h, P = Cart.present, S = Cart.store, L = Cart.lib.layout, R = L.relations;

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
  return S.typeCounts(null, {items: nodes, includeAncestors: false, includeZeroSchema: false, includeUntyped: false, sort: 'asc'}).types;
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

function factValue(f) {
  if (S.isAbsentFact(f)) return P(f, 'fact', {label: 'none (verified)', 'class': 'attr-absent', title: Cart.attrs ? Cart.attrs.absentTitle(f) : 'Verified absent'});
  var q = S.objectQid(f);
  return q ? P(q, 'entity') : P(f, 'fact', {label: d.literalText(f.object.literal)});
}

function edgeRow(label, value) {
  return value === null || value === undefined || value === '' ? null : h('tr', null, h('th', null, label), h('td', null, value));
}

function renderEdgeDrawer(drawer, sem, m, ctx, actions) {
  drawer.hidden = false;
  var meta = R.KIND_META[sem.kind] || R.KIND_META.assoc;
  var anchors = sem.relator ? m.anchorsOfEntity(sem.relator) : sem.fact ? m.anchorsOfFact(sem.fact) : [];
  var lit = function (v) { return v === null || v === undefined ? null : typeof v === 'string' ? v : JSON.stringify(v); };
  d.replace(drawer,
    h('div', {'class': 'gd-head'}, h('span', {'class': 'gd-kind rk-' + sem.kind, title: meta.title}, meta.glyph + ' ' + sem.kind), ' ',
      h('strong', null, sem.verb),
      d.button('×', actions.clearSelection, {'class': 'act gd-x', 'aria-label': 'Close drawer'})),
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
      d.button('Select ' + R.clip(m.label(sem.from), 14), function () { actions.selectNode(sem.from, {center: true}); }),
      d.button('Select ' + R.clip(m.label(sem.to), 14), function () { actions.selectNode(sem.to, {center: true}); })));
}

function renderNodeDrawer(drawer, q, U, m, ctx, state, actions) {
  var n = U.nodes.get(q), e = n ? n.e : null;
  drawer.hidden = false;
  var fs = L.facetSummary(m, q);
  var facts = (n && n.own ? m.factsAbout(q) : []).slice().sort(function (a, b) { return a.predicate < b.predicate ? -1 : a.predicate > b.predicate ? 1 : 0; });
  var missing = n && n.own ? m.missingFacets(q) : {pillar: [], schema: []};
  var incoming = (m.byObject.get(q) || []).length;
  var writable = n && n.own && m.mode !== 'synthesize';
  d.replace(drawer,
    h('div', {'class': 'gd-head'}, h('strong', null, P(q, 'entity')), ' ',
      d.metaBadge(n ? n.kind : 'general', n ? n.kind : '?'),
      n && n.imported ? h('span', {'class': 'mut'}, ' imported') : null,
      d.button('×', actions.clearSelection, {'class': 'act gd-x', 'aria-label': 'Close drawer'})),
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
      writable ? d.button('Quick tell…', function () { Cart.cmd.quickAssert(ctx.cluster, q, null, {view: 'graph'}).catch(function () {}); }) : null,
      writable ? d.button('Connect from here', function () { actions.startConnect(q); }) : null,
      d.button(state.pins.has(q) ? 'Unpin' : 'Pin', function () { actions.setPinned(q, !state.pins.has(q)); }),
      d.button('Ego', function () { actions.egoAt(q); }, {title: 'Show the 1-hop neighbourhood'}),
      d.button(ctx.selection.has(q) ? 'Deselect' : 'Select', function () { ctx.select(q, !ctx.selection.has(q)); actions.renderDrawer(); },
        {title: 'Shared selection used by Cards and other views'})),
    h('div', {'class': 'gd-open'}, h('span', {'class': 'mut'}, 'Open in '), L.navButtons(ctx, q, 'entity', ['inspector', 'compass', 'containment', 'cards', 'hierarchy', 'jtms'])));
}

L.graph = {
  LARGE_GRAPH_THRESHOLD: LARGE_GRAPH_THRESHOLD,
  SUBSET_BYPASS_CAP: SUBSET_BYPASS_CAP,
  BACKBONE_CAP: BACKBONE_CAP,
  BULK_TYPE_THRESHOLD: BULK_TYPE_THRESHOLD,
  FADE_EGO_BELOW: FADE_EGO_BELOW,
  EDGE_LABELS_MAX: EDGE_LABELS_MAX,
  EDGE_PILLS_AUTO: EDGE_PILLS_AUTO,
  FOCUS_PILLS_MAX: FOCUS_PILLS_MAX,
  FAN: FAN,
  PILL_CHARS: PILL_CHARS,
  FAMILIES: FAMILIES,
  familyOf: familyOf,
  shapeEl: shapeEl,
  universe: universe,
  defaultFilters: defaultFilters,
  loadFilters: loadFilters,
  typeCounts: typeCounts,
  isSubsetForCluster: isSubsetForCluster,
  applySubsetFilter: applySubsetFilter,
  selectBackbone: selectBackbone,
  applyLargeGraphGuard: applyLargeGraphGuard,
  renderEdgeDrawer: renderEdgeDrawer,
  renderNodeDrawer: renderNodeDrawer
};
