'use strict';
var d = Cart.dom, h = d.h, P = Cart.present, S = Cart.store, F = Cart.forms;

var RELS = ['equivalent-role', 'partial-analog', 'subsumes', 'complementary-layer', 'false-friend'];
var OPS = {borrow: '⇒', adapt: '≈', split: '⑂', merge: '⋈', rename: '✎', 'bridge-new': '⊕', subsumed: '⊂', defer: '⏸', drop: '✕'};
var OP_LIST = Object.keys(OPS);
var DROP_REASONS = ['wrong-paradigm', 'superseded', 'host-delegated', 'out-of-product-scope'];
var FAMILIES = ['cardinality-sharing', 'exclusivity', 'topology', 'geometry-authority', 'focus-vs-control', 'lifetime-decoupling', 'dispatch-order'];
var DERIVATION_KEYS = ['operator', 'source_entities', 'rationale', 'target', 'targets', 'connects', 'by', 'until', 'reason',
  'dropped_invariants', 'added_invariants', 'supersedes'];
var NEEDS_TARGET = {borrow: 1, adapt: 1, merge: 1, rename: 1, 'bridge-new': 1};
var EXCLUSIVE = {until: 'defer', reason: 'drop', by: 'subsumed', targets: 'split', connects: 'bridge-new'};
var PANELS = [['canvas', 'Alignment canvas'], ['flow', 'Derivation flow'], ['conflicts', 'Conflicts & merge'], ['profile', 'Profile weights']];
var SLUG_RE = /^[a-z0-9*+=!?_.-]{1,128}$/;
var markerSeq = 0;
var live = {instance: null, panel: null, sides: {}, profileResult: {}, flowAll: false};

function clusterOf(qid) { var i = String(qid).indexOf('#'); return i > 0 ? qid.slice(0, i) : null; }

function linkPath(x1, y1, x2, y2) {
  var mx = (x1 + x2) / 2;
  return 'M' + x1 + ',' + y1 + ' C' + mx + ',' + y1 + ' ' + mx + ',' + y2 + ' ' + x2 + ',' + y2;
}

function edgePoint(row, scroller, base, side) {
  var r = row.getBoundingClientRect();
  var c = scroller.getBoundingClientRect();
  var y = r.top + r.height / 2;
  var clipped = y < c.top || y > c.bottom;
  y = Math.max(c.top + 2, Math.min(c.bottom - 2, y));
  return {x: (side === 'right' ? r.right : r.left) - base.left, y: y - base.top, clipped: clipped};
}

function sizeSvg(svg, box) {
  var w = Math.max(1, box.scrollWidth), hgt = Math.max(1, box.scrollHeight);
  svg.setAttribute('width', String(w));
  svg.setAttribute('height', String(hgt));
  svg.setAttribute('viewBox', '0 0 ' + w + ' ' + hgt);
}

function ribbon(svg, al, a, b, markerId) {
  var g = P(al, 'alignment', {svg: true, tag: 'g', 'class': 'ribbon rel-' + al.alignment_rel + (a.clipped || b.clipped ? ' clipped' : '')});
  var dpath = linkPath(a.x, a.y, b.x, b.y);
  d.add(g, d.svg('title', null, Cart.presentation.describe(al, 'alignment')));
  d.add(g, d.svg('path', {d: dpath, 'class': 'hit'}));
  if (al.alignment_rel === 'equivalent-role') {
    d.add(g, d.svg('path', {d: linkPath(a.x, a.y - 2, b.x, b.y - 2), 'class': 'line'}));
    d.add(g, d.svg('path', {d: linkPath(a.x, a.y + 2, b.x, b.y + 2), 'class': 'line'}));
  } else if (al.alignment_rel === 'false-friend') {
    d.add(g, d.svg('path', {d: dpath, 'class': 'hatch'}));
    d.add(g, d.svg('path', {d: dpath, 'class': 'line'}));
  } else {
    d.add(g, d.svg('path', {d: dpath, 'class': 'line', 'marker-end': al.alignment_rel === 'subsumes' ? 'url(#' + markerId + ')' : null}));
  }
  d.add(svg, g);
  return g;
}

function arrowDefs(id) {
  return d.svg('defs', null, d.svg('marker', {id: id, viewBox: '0 0 8 8', refX: '7', refY: '4', markerWidth: '7', markerHeight: '7', orient: 'auto-start-reverse'},
    d.svg('path', {d: 'M0,0 L8,4 L0,8 z', 'class': 'arrowhead'})));
}

function opBadge(op) { return h('span', {'class': 'aop op-' + op, title: op}, OPS[op] || '?'); }

function weightOf(profile, cluster) {
  var w = profile && profile.source_weights ? profile.source_weights[cluster] : undefined;
  return typeof w === 'number' ? w : null;
}

function activeProfile(m) {
  return m.profiles.filter(function (p) { return p.active; })[0] || m.profiles[m.profiles.length - 1] || null;
}

function nextRevision(id) {
  var mm = /^(.*)@rev([1-9][0-9]*)$/.exec(id);
  return mm ? mm[1] + '@rev' + (parseInt(mm[2], 10) + 1) : null;
}

function prune(v) {
  if (Array.isArray(v)) return v.length ? v : undefined;
  if (v && typeof v === 'object') {
    var o = {};
    Object.keys(v).forEach(function (k) { var x = prune(v[k]); if (x !== undefined) o[k] = x; });
    return Object.keys(o).length ? o : undefined;
  }
  if (typeof v === 'string') return v.trim() ? v.trim() : undefined;
  return v === null ? undefined : v;
}

function cleanDerivation(raw) {
  var out = {};
  var dropped = [];
  Object.keys(raw || {}).forEach(function (k) {
    if (k === 'synth_cluster') return;
    if (DERIVATION_KEYS.indexOf(k) < 0) { dropped.push(k); return; }
    var v = prune(raw[k]);
    if (v !== undefined) out[k] = v;
  });
  return {payload: out, dropped: dropped};
}

function validateDerivation(p) {
  var op = p.operator;
  if (OP_LIST.indexOf(op) < 0) return 'Choose an operator.';
  if (!(p.source_entities || []).length) return 'At least one source entity is required.';
  if (!p.rationale) return 'A rationale is required.';
  if (NEEDS_TARGET[op]) {
    var t = p.target || {};
    if (!t.slug || !SLUG_RE.test(t.slug) || !t.meta_kind || !t.canonical_name) return op + ' needs a target with a valid slug, meta_kind and canonical_name.';
  }
  if (op === 'adapt' && !(p.dropped_invariants || []).length && !(p.added_invariants || []).length) return 'adapt needs dropped or added invariants.';
  if (op === 'split' && (p.targets || []).length < 2) return 'split needs at least two targets.';
  if (op === 'merge') {
    if ((p.source_entities || []).length < 2) return 'merge needs at least two source entities.';
    if (!(p.added_invariants || []).some(function (x) { return (x.resolves || []).length >= 2; })) return 'merge needs an added invariant that resolves at least two invariants.';
  }
  if (op === 'bridge-new' && (p.connects || []).length < 2) return 'bridge-new connects at least two entities.';
  if (op === 'subsumed' && !(p.by || []).length) return 'subsumed needs by[] (the subsuming entities).';
  if (op === 'defer' && !p.until) return 'defer needs until.';
  if (op === 'drop' && DROP_REASONS.indexOf(p.reason) < 0) return 'drop needs a reason.';
  var bad = null;
  (p.added_invariants || []).forEach(function (x) {
    if (!x.slug || !SLUG_RE.test(x.slug) || !x.statement || FAMILIES.indexOf(x.invariant_family) < 0 || !(x.applies_to || []).length) {
      bad = 'Every added invariant needs slug, statement, invariant_family and applies_to.';
    }
  });
  return bad;
}

function forOperator(p) {
  var out = {};
  Object.keys(p).forEach(function (k) {
    if (EXCLUSIVE[k] && EXCLUSIVE[k] !== p.operator) return;
    if (k === 'target' && !NEEDS_TARGET[p.operator]) return;
    out[k] = p[k];
  });
  return out;
}

function splitList(s) { return String(s || '').split(/[\s,]+/).map(function (x) { return x.trim(); }).filter(Boolean); }

function derivationForm(mdl, initial, opts) {
  opts = opts || {};
  var cleaned = cleanDerivation(initial);
  var payload = cleaned.payload;
  var wrap = h('div', {'class': 'aderiv'});
  var json = h('textarea', {'class': 'ajson', rows: 10, cols: 72, 'aria-label': 'apply_derivation payload JSON', spellcheck: 'false'});
  var err = h('div', {'class': 'err-inline', role: 'alert'});
  var result = h('div', {'class': 'aresult'});
  function syncJson() { json.value = JSON.stringify(payload, null, 2); }
  function set(k, v) {
    var x = prune(v);
    if (x === undefined) delete payload[k]; else payload[k] = x;
    syncJson();
  }
  function input(value, size, label, onInput) {
    var el = h('input', {size: size, value: value || '', 'aria-label': label});
    el.addEventListener('input', function () { onInput(el.value); });
    return el;
  }
  function row(label, ctl) { return h('div', {'class': 'av-row'}, h('span', {'class': 'av-prompt'}, label + ':'), ' ', ctl); }
  function targetEditor(t, onChange, removable) {
    t = t || {};
    var first = (payload.source_entities || [])[0];
    var src = first ? (opts.entity ? opts.entity(first) : mdl().entity(first)) : null;
    var filled = false;
    if (!t.meta_kind && src) { t.meta_kind = src.meta_kind; filled = true; }
    var metaSel = d.select(F.slots.META_KINDS, t.meta_kind || 'concept', {'aria-label': 'Target meta_kind',
      onchange: function () { t.meta_kind = metaSel.value; onChange(t); }});
    if (!t.meta_kind) { t.meta_kind = metaSel.value; filled = true; }
    if (filled) onChange(t);
    return h('span', {'class': 'atarget'},
      input(t.slug, 16, 'Target slug', function (v) { t.slug = v; onChange(t); }), ' ', metaSel, ' ',
      input(t.canonical_name, 20, 'Target canonical name', function (v) { t.canonical_name = v; onChange(t); }), ' ',
      input(t.summary, 24, 'Target summary', function (v) { t.summary = v; onChange(t); }), removable || null);
  }
  function invariantsEditor() {
    var list = (payload.added_invariants || []).map(function (x) { return Object.assign({}, x); });
    function commit() { set('added_invariants', list.map(function (x) { return x; })); }
    var rows = list.map(function (x, i) {
      var fam = d.select([''].concat(FAMILIES), x.invariant_family || '', {'aria-label': 'Invariant family',
        onchange: function () { x.invariant_family = fam.value; commit(); }});
      return h('div', {'class': 'ainv'},
        input(x.slug, 14, 'Invariant slug', function (v) { x.slug = v; commit(); }), ' ', fam, ' ',
        input(x.statement, 34, 'Statement', function (v) { x.statement = v; commit(); }), ' ',
        input((x.applies_to || []).join(', '), 22, 'Applies to (refs)', function (v) { x.applies_to = splitList(v); commit(); }), ' ',
        input((x.resolves || []).join(', '), 22, 'Resolves (invariant qids)', function (v) { x.resolves = splitList(v); commit(); }), ' ',
        h('button', {type: 'button', 'class': 'cf-x', 'aria-label': 'Remove invariant', onclick: function () { list.splice(i, 1); commit(); render(); }}, '×'));
    });
    return h('div', {'class': 'ainvs'}, h('div', {'class': 'mut ahint'}, 'slug · family · statement · applies_to · resolves (comma-separated qids)'), rows,
      d.button('+ invariant', function () { list.push({slug: '', statement: '', invariant_family: '', applies_to: payload.source_entities || []}); commit(); render(); }));
  }
  function render() {
    F.widgets.releaseWithin(wrap);
    var op = payload.operator || 'borrow';
    if (!payload.operator) payload.operator = op;
    var opSel = d.select(OP_LIST.map(function (o) { return [o, OPS[o] + ' ' + o]; }), op, {'aria-label': 'Operator',
      onchange: function () { payload.operator = opSel.value; syncJson(); render(); }});
    var rationale = h('textarea', {rows: 2, cols: 60, value: payload.rationale || '', 'aria-label': 'Rationale'});
    rationale.addEventListener('input', function () { set('rationale', rationale.value); });
    var fields = [
      row('Operator', opSel),
      row('Sources', F.widgets.multiEntity({model: mdl, values: payload.source_entities || [], includeImports: true, extraModels: opts.extraModels, label: 'source entity',
        onChange: function (v) { set('source_entities', v); }})),
      row('Rationale', rationale)
    ];
    if (NEEDS_TARGET[op]) fields.push(row('Target', targetEditor(payload.target ? Object.assign({}, payload.target) : null, function (t) { set('target', Object.assign({}, t)); })));
    if (op === 'split') {
      var targets = (payload.targets || [{}, {}]).map(function (t) { return Object.assign({}, t); });
      var commitT = function () { set('targets', targets.map(function (t) { return Object.assign({}, t); })); };
      fields.push(row('Targets', h('div', null, targets.map(function (t, i) {
        return h('div', null, targetEditor(t, function (nt) { targets[i] = nt; commitT(); },
          h('button', {type: 'button', 'class': 'cf-x', 'aria-label': 'Remove target', onclick: function () { targets.splice(i, 1); commitT(); render(); }}, '×')));
      }), d.button('+ target', function () { targets.push({}); commitT(); render(); }))));
    }
    if (op === 'bridge-new') fields.push(row('Connects', F.widgets.multiEntity({model: mdl, values: payload.connects || [], includeImports: true, extraModels: opts.extraModels, label: 'connected entity',
      onChange: function (v) { set('connects', v); }})));
    if (op === 'subsumed') fields.push(row('By', F.widgets.multiEntity({model: mdl, values: payload.by || [], includeImports: true, extraModels: opts.extraModels, label: 'subsuming entity',
      onChange: function (v) { set('by', v); }})));
    if (op === 'defer') fields.push(row('Until', input(payload.until, 40, 'Until', function (v) { set('until', v); })));
    if (op === 'drop') {
      var rs = d.select([''].concat(DROP_REASONS), payload.reason || '', {'aria-label': 'Drop reason', onchange: function () { set('reason', rs.value); }});
      fields.push(row('Reason', rs));
    }
    if (op === 'adapt' || op === 'merge' || (payload.dropped_invariants || []).length) {
      fields.push(row('Dropped invariants', F.widgets.multiEntity({model: mdl, values: payload.dropped_invariants || [], includeImports: true, extraModels: opts.extraModels, label: 'dropped invariant',
        onChange: function (v) { set('dropped_invariants', v); }})));
    }
    if (op === 'adapt' || op === 'merge' || op === 'bridge-new' || (payload.added_invariants || []).length) fields.push(row('Added invariants', invariantsEditor()));
    fields.push(row('Supersedes', input(payload.supersedes, 38, 'Supersedes derivation id', function (v) { set('supersedes', v); })));
    syncJson();
    d.replace(wrap,
      opts.title ? h('div', {'class': 'av-group'}, opts.title) : null,
      cleaned.dropped.length ? h('p', {'class': 'mut'}, 'Ignored keys not in the apply_derivation contract: ' + cleaned.dropped.join(', ')) : null,
      h('div', {'class': 'av'}, fields),
      h('details', {'class': 'ajson-box'}, h('summary', null, 'Payload JSON (edit freely, then Load)'), json, h('div', null,
        d.button('Load JSON', function () {
          try {
            var parsed = JSON.parse(json.value);
            if (!parsed || typeof parsed !== 'object' || Array.isArray(parsed)) throw new Error('Payload must be an object.');
            var c = cleanDerivation(parsed);
            payload = c.payload;
            cleaned.dropped = c.dropped;
            d.replace(err, '');
            render();
          } catch (e) { d.replace(err, 'JSON: ' + e.message); }
        }))),
      err,
      h('div', {'class': 'av-end'}, opts.onCancel ? d.button('Abort', opts.onCancel) : null, ' ',
        d.button('Apply derivation', submit, {'class': 'act primary'}),
        h('span', {'class': 'mut'}, ' apply_derivation on ' + mdl().id)),
      result);
  }
  function submit() {
    var p = forOperator(cleanDerivation(payload).payload);
    var msg = validateDerivation(p);
    if (msg) { d.replace(err, msg); return; }
    d.replace(err, '');
    Cart.cmd.applyDerivation(mdl().id, p, {label: 'apply_derivation ' + p.operator}).then(function (r) {
      d.replace(result, r && r.queued ? h('p', {'class': 'mut'}, 'Queued. End Edits sends it.') : derivationResult(r));
      if (opts.onDone) opts.onDone(r, p);
    }, function (e) { d.replace(err, e.message); });
  }
  render();
  wrap.payload = function () { return payload; };
  return wrap;
}

function derivationResult(r) {
  if (!r) return null;
  var counts = r.unaccounted_by_source_counts || {};
  return h('div', {'class': 'card ares'},
    h('div', null, 'derivation ', h('code', null, d.shortId(r.derivation_id)), ' · gate ', d.pill(r.gate_status, r.gate_status), ' · v' + r.cluster_version),
    (r.derived_entity_ids || []).length ? h('div', null, 'derived: ', r.derived_entity_ids.map(function (q, i) { return [i ? ', ' : '', P(q, 'entity')]; })) : null,
    (r.active_invariant_conflicts || []).length ? h('div', {'class': 'disputed'}, 'conflicts: ', r.active_invariant_conflicts.map(function (f, i) { return [i ? ', ' : '', P(f, 'finding')]; })) : null,
    Object.keys(counts).length ? h('div', {'class': 'mut'}, 'unaccounted: ', Object.keys(counts).map(function (k) { return k + ' ' + counts[k]; }).join(' · ')) : null,
    h('div', {'class': 'mut'}, 'unaligned homonyms: ' + r.unaligned_homonyms));
}

function miniGraph(invariants, edges) {
  var n = invariants.length;
  var W = 180, H = 120, cx = W / 2, cy = H / 2, R = Math.min(W, H) / 2 - 16;
  var pos = {};
  invariants.forEach(function (q, i) {
    var a = 2 * Math.PI * i / Math.max(1, n) - Math.PI / 2;
    pos[q] = {x: cx + R * Math.cos(a), y: cy + R * Math.sin(a)};
  });
  var svg = d.svg('svg', {'class': 'agraph', width: String(W), height: String(H), viewBox: '0 0 ' + W + ' ' + H, role: 'img', 'aria-label': 'Invariant conflict graph'});
  edges.forEach(function (e) {
    if (pos[e[0]] && pos[e[1]]) d.add(svg, d.svg('line', {x1: pos[e[0]].x, y1: pos[e[0]].y, x2: pos[e[1]].x, y2: pos[e[1]].y, 'class': 'aedge'}));
  });
  invariants.forEach(function (q) {
    var node = P(q, 'entity', {svg: true, tag: 'g', 'class': 'anode'});
    d.add(node, d.svg('title', null, q), d.svg('circle', {cx: pos[q].x, cy: pos[q].y, r: '6'}),
      d.svg('text', {x: pos[q].x, y: pos[q].y - 9, 'text-anchor': 'middle'}, String(q.split('#')[1] || q).slice(0, 18)));
    d.add(svg, node);
  });
  return svg;
}

Cart.registerView({
  id: 'alignment', label: 'Alignment', group: 'synthesize', order: 86, needs: ['jsonl'],
  mount: function (el, ctx) {
    var m = ctx.model;
    var mdl = function () { return m; };
    var cleanups = [];
    var panel = live.panel || d.store('cart.alignment.panel') || 'canvas';
    var tabsEl = h('div', {'class': 'atabs', role: 'tablist', 'aria-label': 'Alignment panels'});
    var headEl = h('div', {'class': 'ahead'});
    var bodyEl = h('div', {'class': 'abody'});
    var drawers = [];
    var instance = {};
    var markerId = 'cart-al-arrow-' + (++markerSeq);
    var pending = {left: null, right: null};
    var formHost = h('div', {'class': 'aform-host'});
    var selected = null;
    var merge = {result: null, error: null, loading: false, version: null};

    function synthClusters() { return (Cart.state.clusters || []).filter(function (c) { return c.layer_kind === 'synthesis'; }); }
    function sources() { return (m.cluster.imports || (ctx.info && ctx.info.imports) || []).slice(); }
    var localImports = new Map();
    function srcModel(c) { return m.imports.get(c) || localImports.get(c) || null; }
    function extraModels() { return Array.from(localImports.values()); }
    function entityAny(q) { var sm = srcModel(clusterOf(q)); return m.entity(q) || (sm ? sm.entity(q) : null); }
    function ensureImports() {
      var missing = sources().filter(function (c) { return !m.imports.has(c) && !localImports.has(c); });
      if (!missing.length) return;
      Promise.all(missing.map(function (c) {
        return ctx.store.cluster(c).then(function (sm) { localImports.set(c, sm); }, function () { return null; });
      })).then(function () { if (live.instance === instance && el.isConnected) { renderHead(); renderPanel(); } });
    }

    function switcher() {
      var list = synthClusters();
      if (!list.length) return h('span', {'class': 'mut'}, 'No synthesis clusters yet.');
      var sel = d.select(list.map(function (c) { return [c.id, c.id + ' · ' + c.gate_status]; }), list.some(function (c) { return c.id === m.id; }) ? m.id : list[0].id,
        {'aria-label': 'Synthesis cluster'});
      return h('span', {'class': 'aswitch'}, sel, ' ', d.button('Open', function () { if (sel.value !== m.id) ctx.navigate('alignment', sel.value, 'cluster'); }));
    }

    function guidance() {
      var importers = synthClusters().filter(function (c) { return (c.imports || []).indexOf(m.id) >= 0; });
      var designImports = m.layer === 'app-design' ? (m.cluster.imports || []).filter(function (id) {
        return synthClusters().some(function (c) { return c.id === id; });
      }) : [];
      var targets = designImports.length ? designImports : importers.map(function (c) { return c.id; });
      d.replace(el, h('div', {'class': 'alignment'},
        h('div', {'class': 'card aguide'},
          h('h3', null, 'Alignment works on synthesis clusters'),
          h('p', null, m.id + ' is a ' + m.layer + ' cluster. Alignments, derivations, conflict components and profile weights live on a synthesis revision that imports source catalogs.'),
          targets.length ? h('div', null, h('span', {'class': 'mut'}, m.layer === 'app-design' ? 'Synthesis revisions this design imports: ' : 'Synthesis revisions importing ' + m.id + ': '),
            targets.map(function (id) { return [d.button(id, function () { ctx.navigate('alignment', id, 'cluster'); }), ' ']; })) : null,
          h('div', {'class': 'bar'}, h('span', {'class': 'mut'}, 'Switch to: '), switcher()))));
    }

    if (m.layer !== 'synthesis') {
      guidance();
      return {refresh: function (nm) { m = nm; if (m.layer !== 'synthesis') guidance(); }, unmount: function () {}};
    }

    function sideState() {
      var srcs = sources();
      var s = live.sides[m.id] || {};
      if (srcs.indexOf(s.left) < 0) s.left = srcs[0] || null;
      if (srcs.indexOf(s.right) < 0) s.right = srcs[1] || srcs[0] || null;
      if (s.filterL === undefined) { s.filterL = ''; s.filterR = ''; s.meta = ''; }
      live.sides[m.id] = s;
      return s;
    }

    function renderHead() {
      var prof = activeProfile(m);
      var srcs = sources();
      d.replace(headEl,
        h('div', {'class': 'bar'}, h('strong', null, P(m.id, 'cluster')), ' ', d.pill('gate ' + (ctx.info ? ctx.info.gate_status : m.cluster.gate_status), ctx.info ? ctx.info.gate_status : ''),
          ' ', prof ? P(prof, 'profile') : h('span', {'class': 'mut'}, 'no profile'), ' ',
          srcs.map(function (s) {
            var w = weightOf(prof, s);
            return h('span', {'class': 'asrc'}, P(s, 'cluster'), h('span', {'class': 'mut'}, ' w ' + (w === null ? '∅' : w.toFixed(2))),
              srcModel(s) ? null : h('span', {'class': 'disputed', title: 'import not loaded yet'}, ' ⚠'));
          }),
          h('span', {'class': 'aspacer'}), switcher()));
      d.replace(tabsEl, PANELS.map(function (p) {
        return h('button', {type: 'button', role: 'tab', 'class': 'atab', 'aria-selected': String(p[0] === panel), onclick: function () { setPanel(p[0]); }}, p[1]);
      }));
    }

    function setPanel(p) {
      panel = p; live.panel = p; d.store('cart.alignment.panel', p);
      renderHead();
      renderPanel();
    }

    function renderPanel() {
      F.widgets.releaseWithin(bodyEl);
      drawers = [];
      try {
        if (panel === 'flow') renderFlow();
        else if (panel === 'conflicts') renderConflicts();
        else if (panel === 'profile') renderProfile();
        else renderCanvas();
      } catch (e) { d.replace(bodyEl, d.fail(e)); setTimeout(function () { throw e; }); }
      schedule();
    }

    var raf = null;
    function schedule() {
      if (raf) return;
      raf = requestAnimationFrame(function () { raf = null; drawers.forEach(function (fn) { try { fn(); } catch (e) { setTimeout(function () { throw e; }); } }); });
    }
    window.addEventListener('resize', schedule);
    cleanups.push(function () { window.removeEventListener('resize', schedule); });
    if (typeof ResizeObserver === 'function') {
      var ro = new ResizeObserver(schedule);
      ro.observe(el);
      cleanups.push(function () { ro.disconnect(); });
    }

    function entityRows(srcModel, filterText, meta, side, counts) {
      if (!srcModel) return [h('p', {'class': 'mut'}, 'Import not loaded.')];
      var q = filterText.trim().toLowerCase();
      var groups = {};
      srcModel.sortedEntities().forEach(function (e) {
        if (e.is_stub) return;
        if (meta && e.meta_kind !== meta) return;
        if (q && [e.qid, e.canonical_name].concat(e.aliases || []).join(' ').toLowerCase().indexOf(q) < 0) return;
        (groups[e.meta_kind] = groups[e.meta_kind] || []).push(e);
      });
      var out = [];
      Object.keys(groups).sort().forEach(function (k) {
        out.push(h('div', {'class': 'agroup'}, k + ' (' + groups[k].length + ')'));
        groups[k].forEach(function (e) {
          var picked = pending[side] === e.qid;
          var handle = h('span', {'class': 'ahandle', title: 'Drag to an entity on the other side to align', 'aria-hidden': 'true'}, '●');
          var row = h('div', {'class': 'arow' + (picked ? ' picked' : '') + (counts[e.qid] ? ' aligned' : ''), 'data-qid': e.qid, 'data-side': side},
            side === 'right' ? handle : null,
            h('span', {'class': 'alabel'}, P(e.qid, 'entity', {label: e.canonical_name || e.slug})),
            counts[e.qid] ? h('span', {'class': 'mut acount'}, ' ' + counts[e.qid]) : null,
            side === 'left' ? handle : null);
          handle.addEventListener('pointerdown', function (ev) { startDrag(ev, row); });
          out.push(row);
        });
      });
      return out.length ? out : [h('p', {'class': 'mut'}, 'No entities match.')];
    }

    function startDrag(ev, row) {
      var canvas = row.closest('.acanvas');
      if (!canvas) return;
      ev.preventDefault();
      var svg = canvas.querySelector('svg.aribbons');
      var base = canvas.getBoundingClientRect();
      var side = row.getAttribute('data-side');
      var hr = ev.currentTarget.getBoundingClientRect();
      var x0 = hr.left + hr.width / 2 - base.left, y0 = hr.top + hr.height / 2 - base.top;
      var line = d.svg('path', {'class': 'adrag', d: linkPath(x0, y0, x0, y0)});
      d.add(svg, line);
      var target = ev.currentTarget;
      target.setPointerCapture(ev.pointerId);
      canvas.classList.add('dragging');
      function move(e2) {
        var b = canvas.getBoundingClientRect();
        line.setAttribute('d', linkPath(x0, y0, e2.clientX - b.left, e2.clientY - b.top));
      }
      function up(e2) {
        target.removeEventListener('pointermove', move);
        target.removeEventListener('pointerup', up);
        target.removeEventListener('pointercancel', up);
        canvas.classList.remove('dragging');
        if (line.parentNode) line.parentNode.removeChild(line);
        var hit = document.elementFromPoint(e2.clientX, e2.clientY);
        var other = hit && hit.closest ? hit.closest('.arow') : null;
        if (!other || other.getAttribute('data-side') === side) return;
        var a = row.getAttribute('data-qid'), b2 = other.getAttribute('data-qid');
        openAlignForm(side === 'left' ? a : b2, side === 'left' ? b2 : a);
      }
      target.addEventListener('pointermove', move);
      target.addEventListener('pointerup', up);
      target.addEventListener('pointercancel', up);
    }

    function openAlignForm(left, right, prefill) {
      prefill = prefill || {};
      pending.left = null; pending.right = null;
      F.widgets.releaseWithin(formHost);
      var lp = F.widgets.entityPicker({model: mdl, value: left || '', includeImports: true, extraModels: extraModels, label: 'Left', prompt: 'Use as left of the alignment'});
      var rp = F.widgets.entityPicker({model: mdl, value: right || '', includeImports: true, extraModels: extraModels, label: 'Right', prompt: 'Use as right of the alignment'});
      var rel = d.select(RELS, prefill.alignment_rel || 'partial-analog', {'aria-label': 'alignment_rel'});
      var inv = F.widgets.multiEntity({model: mdl, values: prefill.distinguishing_invariants || [], includeImports: true, extraModels: extraModels, label: 'distinguishing invariant'});
      var notes = h('textarea', {rows: 2, cols: 56, value: prefill.notes || '', 'aria-label': 'Notes'});
      var err = h('div', {'class': 'err-inline', role: 'alert'});
      var out = h('div', null);
      function submit() {
        var l = lp.value(), r = rp.value();
        if (l.indexOf('#') < 0 || r.indexOf('#') < 0) { d.replace(err, 'Left and right must be full qids (cluster#slug) of source entities.'); return; }
        if (l === r) { d.replace(err, 'An entity cannot align with itself.'); return; }
        var args = {left: l, right: r, alignment_rel: rel.value};
        var invs = inv.values();
        if (invs.some(function (q) { return q.indexOf('#') < 0; })) { d.replace(err, 'Distinguishing invariants must be qids.'); return; }
        if (invs.length) args.distinguishing_invariants = invs;
        if (notes.value.trim()) args.notes = notes.value.trim();
        d.replace(err, '');
        Cart.cmd.recordAlignment(m.id, args, {label: 'record_alignment ' + rel.value}).then(function (res) {
          d.replace(out, res && res.queued ? h('p', {'class': 'mut'}, 'Queued. End Edits sends it.')
            : h('p', {'class': 'ok'}, 'Recorded ', h('code', null, d.shortId(res.alignment_id)), ': cleared ' + res.cleared_findings + ' finding(s); ' +
              res.remaining_unaligned_homonyms + ' unaligned homonym(s) remain.'));
        }, function (e) { d.replace(err, e.message); });
      }
      d.replace(formHost, h('div', {'class': 'card aform'},
        h('div', {'class': 'av-group'}, 'record_alignment'),
        h('div', {'class': 'av'},
          h('div', {'class': 'av-row'}, h('span', {'class': 'av-prompt'}, 'Left:'), ' ', lp),
          h('div', {'class': 'av-row'}, h('span', {'class': 'av-prompt'}, 'Relation:'), ' ', rel),
          h('div', {'class': 'av-row'}, h('span', {'class': 'av-prompt'}, 'Right:'), ' ', rp),
          h('div', {'class': 'av-row'}, h('span', {'class': 'av-prompt'}, 'Distinguishing:'), ' ', inv),
          h('div', {'class': 'av-row'}, h('span', {'class': 'av-prompt'}, 'Notes:'), ' ', notes)),
        err,
        h('div', {'class': 'av-end'}, d.button('Abort', function () { F.widgets.releaseWithin(formHost); d.clear(formHost); }), ' ',
          d.button('Record alignment', submit, {'class': 'act primary'})),
        out));
      formHost.scrollIntoView({block: 'nearest'});
      if (panel === 'canvas') schedule();
    }

    instance.pick = function (q) {
      var s = sideState();
      var c = clusterOf(q);
      var side = c === s.left && pending.left === null ? 'left' : c === s.right ? 'right' : c === s.left ? 'left' : null;
      if (!side) return;
      pending[side] = pending[side] === q ? null : q;
      if (pending.left && pending.right) { openAlignForm(pending.left, pending.right); }
      renderPanel();
    };
    instance.ownsCanvas = function (el2) { return !!(el2 && el2.closest && el2.closest('.acanvas')) && panel === 'canvas'; };
    instance.showAlignment = function (al) { selected = al; if (panel !== 'canvas') setPanel('canvas'); else renderPanel(); };
    instance.derive = function (q, op) { setPanel('flow'); openDerive({operator: op || 'borrow', source_entities: [q]}); };

    function renderCanvas() {
      var s = sideState();
      var srcs = sources();
      var lm = srcModel(s.left), rm = srcModel(s.right);
      var leftSel = d.select(srcs, s.left, {'aria-label': 'Left source', onchange: function () { s.left = leftSel.value; pending.left = null; renderPanel(); }});
      var rightSel = d.select(srcs, s.right, {'aria-label': 'Right source', onchange: function () { s.right = rightSel.value; pending.right = null; renderPanel(); }});
      var metas = {};
      [lm, rm].forEach(function (x) { if (x) x.entities.forEach(function (e) { if (!e.is_stub) metas[e.meta_kind] = 1; }); });
      var metaSel = d.select([['', 'all meta kinds']].concat(Object.keys(metas).sort().map(function (k) { return [k, k]; })), s.meta, {'aria-label': 'Meta kind',
        onchange: function () { s.meta = metaSel.value; renderPanel(); }});
      var fl = h('input', {type: 'search', size: 16, value: s.filterL, placeholder: 'filter left', 'aria-label': 'Filter left'});
      var fr = h('input', {type: 'search', size: 16, value: s.filterR, placeholder: 'filter right', 'aria-label': 'Filter right'});
      var visible = m.alignments.filter(function (a) {
        var cl = clusterOf(a.left), cr = clusterOf(a.right);
        return (cl === s.left && cr === s.right) || (cl === s.right && cr === s.left);
      });
      var counts = {};
      visible.forEach(function (a) { counts[a.left] = (counts[a.left] || 0) + 1; counts[a.right] = (counts[a.right] || 0) + 1; });
      var colL = h('div', {'class': 'acol', 'aria-label': 'Left source entities'}, entityRows(lm, s.filterL, s.meta, 'left', counts));
      var colR = h('div', {'class': 'acol', 'aria-label': 'Right source entities'}, entityRows(rm, s.filterR, s.meta, 'right', counts));
      var svg = d.svg('svg', {'class': 'aribbons', 'aria-hidden': 'false'}, arrowDefs(markerId));
      var canvas = h('div', {'class': 'acanvas'}, colL, h('div', {'class': 'agap'}), colR, svg);
      function draw() {
        if (!canvas.isConnected) return;
        sizeSvg(svg, canvas);
        Array.prototype.slice.call(svg.querySelectorAll('.ribbon')).forEach(function (g) { svg.removeChild(g); });
        var base = canvas.getBoundingClientRect();
        var rowsByQid = {};
        Array.prototype.slice.call(canvas.querySelectorAll('.arow')).forEach(function (r) { rowsByQid[r.getAttribute('data-side') + r.getAttribute('data-qid')] = r; });
        visible.forEach(function (al) {
          var l = clusterOf(al.left) === s.left ? al.left : al.right;
          var r = l === al.left ? al.right : al.left;
          var lr = rowsByQid['left' + l], rr = rowsByQid['right' + r];
          if (!lr || !rr) return;
          var g = ribbon(svg, al, edgePoint(lr, colL, base, 'right'), edgePoint(rr, colR, base, 'left'), markerId);
          if (selected && selected.id === al.id) g.classList.add('selected');
        });
      }
      colL.addEventListener('scroll', schedule);
      colR.addEventListener('scroll', schedule);
      fl.addEventListener('input', d.debounce(function () { s.filterL = fl.value; renderPanel(); refocus(fl); }, 160));
      fr.addEventListener('input', d.debounce(function () { s.filterR = fr.value; renderPanel(); refocus(fr); }, 160));
      drawers.push(draw);
      var homonyms = m.findings.filter(function (f) { return f.kind === 'unaligned-homonym' && (f.subjects || []).length >= 2; });
      var detail = selected ? m.alignments.filter(function (a) { return a.id === selected.id; })[0] : null;
      d.replace(bodyEl,
        h('div', {'class': 'bar'}, leftSel, ' ', fl, h('span', {'class': 'aspacer'}), metaSel, h('span', {'class': 'aspacer'}), fr, ' ', rightSel),
        h('div', {'class': 'alegend'}, RELS.map(function (r) {
          return h('span', {'class': 'akey'}, d.svg('svg', {width: '34', height: '10', 'class': 'akey-svg'},
            d.svg('g', {'class': 'ribbon rel-' + r}, r === 'equivalent-role'
              ? [d.svg('path', {d: 'M1,3 L33,3', 'class': 'line'}), d.svg('path', {d: 'M1,7 L33,7', 'class': 'line'})]
              : r === 'false-friend' ? [d.svg('path', {d: 'M1,5 L33,5', 'class': 'hatch'}), d.svg('path', {d: 'M1,5 L33,5', 'class': 'line'})]
                : d.svg('path', {d: 'M1,5 L31,5', 'class': 'line', 'marker-end': r === 'subsumes' ? 'url(#' + markerId + ')' : null}))), ' ', r);
        }), h('span', {'class': 'mut'}, ' · click a name on each side, or drag ● across, to align · ', visible.length + ' ribbon(s)')),
        (pending.left || pending.right) ? h('div', {'class': 'apending'}, 'Pairing: ', pending.left ? P(pending.left, 'entity') : '…', ' ⟷ ', pending.right ? P(pending.right, 'entity') : '…',
          ' ', d.button('Cancel', function () { pending.left = null; pending.right = null; renderPanel(); })) : null,
        canvas,
        formHost,
        detail ? h('div', {'class': 'card adetail'}, h('h3', null, P(detail.left, 'entity'), ' ', d.pill(detail.alignment_rel), ' ', P(detail.right, 'entity'), ' ',
          d.button('×', function () { selected = null; renderPanel(); }, {'aria-label': 'Close details'})),
          h('div', {'class': 'kv'}, h('div', {'class': 'k'}, 'notes'), h('div', null, detail.notes || '—'),
            h('div', {'class': 'k'}, 'distinguishing'), h('div', null, (detail.distinguishing_invariants || []).length ? detail.distinguishing_invariants.map(function (q, i) { return [i ? ', ' : '', P(q, 'entity')]; }) : '—'),
            h('div', {'class': 'k'}, 'asserted by'), h('div', null, detail.asserted_by || '—'),
            h('div', {'class': 'k'}, 'created'), h('div', null, d.fmtDate(detail.created_at))),
          d.button('Re-record…', function () { openAlignForm(detail.left, detail.right, detail); })) : null,
        homonyms.length ? h('div', {'class': 'card'}, h('h3', null, 'Unaligned homonyms (' + homonyms.length + ')'),
          d.more(homonyms, 20, function (f) {
            return h('div', null, P(f.subjects[0], 'entity'), ' ⟷ ', P(f.subjects[1], 'entity'), ' ', d.button('Align…', function () { openAlignForm(f.subjects[0], f.subjects[1]); }));
          })) : null,
        h('div', {'class': 'card'}, h('h3', null, 'Alignments between these sources (' + visible.length + ')'),
          visible.length ? h('table', {'class': 'grid'}, h('tbody', null, visible.map(function (a) {
            return h('tr', null, h('td', null, P(a.left, 'entity')), h('td', null, P(a, 'alignment', {label: a.alignment_rel, 'class': 'pill'})),
              h('td', null, P(a.right, 'entity')), h('td', {'class': 'mut'}, a.notes || ''));
          }))) : h('p', {'class': 'mut'}, 'None yet.')));
    }

    function refocus(input) {
      var again = bodyEl.querySelector('input[aria-label="' + input.getAttribute('aria-label') + '"]');
      if (again) { again.focus(); again.setSelectionRange(again.value.length, again.value.length); }
    }

    var deriveHost = h('div', {'class': 'aderive-host'});
    function openDerive(initial) {
      F.widgets.releaseWithin(deriveHost);
      var q = (initial.source_entities || [])[0];
      var e = q ? entityAny(q) : null;
      if (e && NEEDS_TARGET[initial.operator] && !initial.target) {
        initial.target = {slug: e.slug, meta_kind: e.meta_kind, canonical_name: e.canonical_name || e.slug};
      }
      d.replace(deriveHost, h('div', {'class': 'card'}, derivationForm(mdl, initial, {
        extraModels: extraModels, entity: entityAny,
        title: 'Derive from ' + (q ? m.label(q) : 'sources'),
        onCancel: function () { F.widgets.releaseWithin(deriveHost); d.clear(deriveHost); }
      })));
      deriveHost.scrollIntoView({block: 'nearest'});
    }

    function renderFlow() {
      var prof = activeProfile(m);
      var showAll = !!live.flowAll;
      var unaccounted = {};
      m.findings.forEach(function (f) { if (f.kind === 'unaccounted-source-entity') (f.subjects || []).forEach(function (q) { unaccounted[q] = 1; }); });
      var active = m.derivations.filter(function (dv) { return dv.status !== 'superseded'; });
      var bySource = {}, byTarget = {};
      active.forEach(function (dv) {
        (dv.source_entities || []).forEach(function (q) { (bySource[q] = bySource[q] || []).push(dv); });
        (dv.target_entities || []).forEach(function (q) { (byTarget[q] = byTarget[q] || []).push(dv); });
      });
      var srcCol = h('div', {'class': 'fcol'});
      var synCol = h('div', {'class': 'fcol'});
      var desCol = h('div', {'class': 'fcol'});
      var rowEls = {src: {}, syn: {}, des: {}};
      sources().forEach(function (c) {
        var sm = srcModel(c);
        var w = weightOf(prof, c);
        var ents = sm ? sm.sortedEntities().filter(function (e) { return !e.is_stub && (showAll || bySource[e.qid] || unaccounted[e.qid]); }) : [];
        var bar = h('span', {'class': 'awbar'});
        bar.style.width = Math.round(60 * (w === null ? 0 : w)) + 'px';
        d.add(srcCol, h('div', {'class': 'fhead'}, P(c, 'cluster'), ' ', bar, h('span', {'class': 'mut'}, ' w ' + (w === null ? '∅' : w.toFixed(2)) + ' · ' + ents.length)));
        ents.forEach(function (e) {
          var dvs = bySource[e.qid] || [];
          var row = h('div', {'class': 'frow' + (unaccounted[e.qid] ? ' unaccounted' : '')}, P(e.qid, 'entity', {label: e.canonical_name || e.slug}), ' ',
            dvs.filter(function (dv) { return !(dv.target_entities || []).length; }).map(function (dv) { return P(dv, 'derivation', {label: OPS[dv.operator] || '?', 'class': 'aop op-' + dv.operator}); }),
            unaccounted[e.qid] ? d.button('Derive', function () { openDerive({operator: 'borrow', source_entities: [e.qid]}); }, {'class': 'act aderive-btn'}) : null);
          row.style.fontSize = (11 + Math.round(4 * (w === null ? 0.5 : w))) + 'px';
          rowEls.src[e.qid] = row;
          d.add(srcCol, row);
        });
      });
      var synth = m.sortedEntities().filter(function (e) { return !e.is_stub; });
      d.add(synCol, h('div', {'class': 'fhead'}, P(m.id, 'cluster'), h('span', {'class': 'mut'}, ' ' + synth.length + ' entities')));
      synth.forEach(function (e) {
        var dvs = byTarget[e.qid] || [];
        var weight = 0;
        dvs.forEach(function (dv) { (dv.source_entities || []).forEach(function (q) { var w = weightOf(prof, clusterOf(q)); weight += w === null ? 0 : w; }); });
        var row = h('div', {'class': 'frow' + (dvs.some(function (dv) { return dv.status === 'stale-needs-review'; }) ? ' stale' : '')},
          dvs.map(function (dv) { return P(dv, 'derivation', {label: OPS[dv.operator] || '?', 'class': 'aop op-' + dv.operator}); }), ' ',
          P(e.qid, 'entity'), weight ? h('span', {'class': 'mut'}, ' Σw ' + weight.toFixed(2)) : null);
        rowEls.syn[e.qid] = row;
        d.add(synCol, row);
      });
      d.add(desCol, h('div', {'class': 'fhead'}, 'Design targets'));
      var designs = (Cart.state.clusters || []).filter(function (c) { return c.layer_kind === 'app-design' && (c.imports || []).indexOf(m.id) >= 0; });
      var designLinks = [];
      if (!designs.length) d.add(desCol, h('p', {'class': 'mut'}, 'No app-design cluster imports ' + m.id + '.'));
      designs.forEach(function (c) {
        var holder = h('div', null, h('div', {'class': 'fsub'}, P(c.id, 'cluster')), d.loading());
        d.add(desCol, holder);
        ctx.store.cluster(c.id).then(function (dm) {
          var rows = [];
          dm.facts.forEach(function (f) {
            var q = S.objectQid(f);
            if (!S.isLive(f) || !q || !(f.predicate === 'realizes' || f.predicate === 'tests-invariant') || !m.entities.has(q)) return;
            var row = h('div', {'class': 'frow'}, P(f.subject, 'entity', {label: dm.label(f.subject)}), h('span', {'class': 'mut'}, ' ' + f.predicate));
            rows.push(row);
            designLinks.push({from: q, el: row, cls: f.predicate});
          });
          d.replace(holder, h('div', {'class': 'fsub'}, P(c.id, 'cluster')), rows.length ? rows : h('p', {'class': 'mut'}, 'No realizes links.'));
          schedule();
        }, function (e) { d.replace(holder, d.fail(e)); });
      });
      var svg = d.svg('svg', {'class': 'aribbons'});
      var flow = h('div', {'class': 'aflow'}, srcCol, h('div', {'class': 'agap'}), synCol, h('div', {'class': 'agap'}), desCol, svg);
      drawers.push(function () {
        if (!flow.isConnected) return;
        sizeSvg(svg, flow);
        d.clear(svg);
        var base = flow.getBoundingClientRect();
        active.forEach(function (dv) {
          (dv.source_entities || []).forEach(function (sq) {
            (dv.target_entities || []).forEach(function (tq) {
              var a = rowEls.src[sq], b = rowEls.syn[tq];
              if (!a || !b) return;
              var p1 = edgePoint(a, srcCol, base, 'right'), p2 = edgePoint(b, synCol, base, 'left');
              if (p1.clipped || p2.clipped) return;
              var g = P(dv, 'derivation', {svg: true, tag: 'g', 'class': 'flink op-' + dv.operator + (dv.status === 'stale-needs-review' ? ' stale' : '')});
              var w = weightOf(prof, clusterOf(sq));
              d.add(g, d.svg('title', null, dv.operator + ': ' + sq + ' → ' + tq), d.svg('path', {d: linkPath(p1.x, p1.y, p2.x, p2.y), 'class': 'hit'}),
                d.svg('path', {d: linkPath(p1.x, p1.y, p2.x, p2.y), 'class': 'line', 'stroke-width': String(1 + 3 * (w === null ? 0.3 : w))}));
              d.add(svg, g);
            });
          });
        });
        designLinks.forEach(function (lk) {
          var a = rowEls.syn[lk.from];
          if (!a || !lk.el.isConnected) return;
          var p1 = edgePoint(a, synCol, base, 'right'), p2 = edgePoint(lk.el, desCol, base, 'left');
          if (p1.clipped || p2.clipped) return;
          d.add(svg, d.svg('path', {d: linkPath(p1.x, p1.y, p2.x, p2.y), 'class': 'dlink ' + lk.cls}));
        });
      });
      [srcCol, synCol, desCol].forEach(function (c) { c.addEventListener('scroll', schedule); });
      var unList = Object.keys(unaccounted).sort();
      var allBox = h('input', {type: 'checkbox', checked: showAll, onchange: function () { live.flowAll = allBox.checked; renderPanel(); }});
      d.replace(bodyEl,
        h('div', {'class': 'bar'}, d.field('show every source entity', allBox), h('span', {'class': 'mut'},
          ' Sources → synthesis entities → design targets. Link width follows the active profile weight; ', OP_LIST.map(function (o) { return [opBadge(o), ' ' + o + ' ']; }))),
        flow,
        h('div', {'class': 'card aunacc'}, h('h3', null, 'Unaccounted source entities (' + unList.length + ')'),
          unList.length ? d.more(unList, 30, function (q) {
            var opSel = d.select(OP_LIST, 'borrow', {'aria-label': 'Operator for ' + q});
            return h('div', {'class': 'aunrow'}, P(q, 'entity'), ' ', d.button('Derive', function () { openDerive({operator: 'borrow', source_entities: [q]}); }, {'class': 'act primary'}),
              ' ', opSel, ' ', d.button('apply operator…', function () { openDerive({operator: opSel.value, source_entities: [q]}); }));
          }) : h('p', {'class': 'mut'}, 'Every source entity is accounted for.')),
        deriveHost);
    }

    function runMerge() {
      merge.loading = true; merge.error = null;
      if (panel === 'conflicts') renderPanel();
      return ctx.api.tool('suggest_merge', 'synthesize', {synth_cluster: m.id}).then(function (r) {
        merge.result = r; merge.loading = false; merge.version = m.version;
        if (panel === 'conflicts') renderPanel();
        return r;
      }, function (e) {
        merge.error = e; merge.loading = false;
        if (panel === 'conflicts') renderPanel();
        throw e;
      });
    }

    function componentKey(c) { return (c.invariants || []).slice().sort().join('|'); }

    function renderConflicts() {
      if (!merge.result && !merge.loading && !merge.error) { runMerge().catch(function () {}); }
      var head = h('div', {'class': 'bar'}, d.button('Run suggest_merge', function () { runMerge().catch(function () {}); }),
        merge.result ? h('span', {'class': 'mut'}, ' ' + merge.result.open_conflict_count + ' open conflict(s) in ' + merge.result.components.length + ' component(s)' +
          (merge.version !== m.version ? ' · computed at v' + merge.version + ' (re-run)' : '')) : null);
      if (merge.loading) { d.replace(bodyEl, head, d.loading('suggest_merge…')); return; }
      if (merge.error) { d.replace(bodyEl, head, d.fail(merge.error)); return; }
      var comps = (merge.result && merge.result.components) || [];
      var conflictFindings = m.findings.filter(function (f) { return f.kind === 'invariant-conflict'; });
      d.replace(bodyEl, head, comps.length ? comps.map(function (c) {
        var key = componentKey(c);
        var inv = c.invariants || [];
        var edges = [];
        conflictFindings.forEach(function (f) {
          var subs = (f.subjects || []).filter(function (q) { return inv.indexOf(q) >= 0; });
          for (var i = 0; i < subs.length; i++) for (var j = i + 1; j < subs.length; j++) edges.push([subs[i], subs[j]]);
        });
        if (!edges.length && inv.length <= 6) inv.forEach(function (a, i) { inv.slice(i + 1).forEach(function (b) { edges.push([a, b]); }); });
        var host = h('div', {'class': 'askel-host'});
        function useSkeleton() {
          F.widgets.releaseWithin(host);
          var sk = Object.assign({}, c.skeleton || {});
          if (!sk.operator) sk.operator = c.suggested_operator;
          if (!sk.source_entities) sk.source_entities = c.source_entities;
          d.replace(host, derivationForm(mdl, sk, {
            extraModels: extraModels, entity: entityAny,
            title: 'apply_derivation skeleton for ' + c.id,
            onCancel: function () { F.widgets.releaseWithin(host); d.clear(host); },
            onDone: function (r) {
              if (r && r.queued) return;
              runMerge().then(function (res) {
                var still = (res.components || []).some(function (x) { return componentKey(x) === key; });
                Cart.toast('Conflict component ' + c.id, still ? 'Still open after the derivation; adjust and retry.' : 'Resolved: the component is gone.', still ? 'warn' : 'ok');
              }, function () {});
            }
          }));
        }
        var card = h('div', {'class': 'card acomp'},
          h('div', {'class': 'acomp-h'}, h('strong', null, c.id), ' ', (c.families || []).map(function (f) { return [d.pill(f, 'advisory'), ' ']; }),
            h('span', {'class': 'mut'}, c.conflict_count + ' conflict(s) · suggests '), opBadge(c.suggested_operator), ' ', c.suggested_operator),
          h('div', {'class': 'acomp-b'}, miniGraph(inv, edges),
            h('div', null,
              h('div', null, h('span', {'class': 'mut'}, 'invariants: '), inv.map(function (q, i) { return [i ? ', ' : '', P(q, 'entity')]; })),
              h('div', null, h('span', {'class': 'mut'}, 'sources: '), (c.source_entities || []).map(function (q, i) { return [i ? ', ' : '', P(q, 'entity')]; })),
              d.raw('skeleton', c.skeleton),
              d.button('Use skeleton', useSkeleton, {'class': 'act primary'}))),
          host);
        return card;
      }) : h('p', {'class': 'mut'}, merge.result ? 'No open invariant conflicts.' : ''));
    }

    function renderProfile() {
      var prof = activeProfile(m);
      var srcs = sources();
      var weights = {};
      srcs.forEach(function (s) { weights[s] = weightOf(prof, s); });
      var name = h('input', {size: 24, value: prof ? prof.name : 'default', 'aria-label': 'Profile name'});
      var axes = h('textarea', {rows: 3, cols: 50, 'aria-label': 'design_axes JSON', value: prof && prof.design_axes ? JSON.stringify(prof.design_axes, null, 2) : '',
        placeholder: '{"axis": "value"} (optional)'});
      var deltas = h('div', {'class': 'adeltas'});
      var next = nextRevision(m.id);
      var exists = next && (Cart.state.clusters || []).some(function (c) { return c.id === next; });
      function renderDeltas() {
        var rows = srcs.filter(function (s) { return weights[s] !== weightOf(prof, s); }).map(function (s) {
          var a = weightOf(prof, s), b = weights[s];
          return h('div', null, P(s, 'cluster'), ': ' + (a === null ? '∅' : a.toFixed(2)) + ' → ' + (b === null ? '∅' : b.toFixed(2)));
        });
        d.replace(deltas, rows.length ? rows : h('span', {'class': 'mut'}, 'No weight changes yet.'));
      }
      var sliders = srcs.map(function (s) {
        var w = weights[s];
        var out = h('output', {'class': 'aw-out'}, w === null ? '∅' : w.toFixed(2));
        var range = h('input', {type: 'range', min: '0', max: '1', step: '0.05', value: String(w === null ? 0.5 : w), 'aria-label': 'Weight of ' + s, disabled: w === null});
        var unset = h('input', {type: 'checkbox', checked: w === null, 'aria-label': 'Unset weight of ' + s});
        var bar = h('span', {'class': 'awbar'});
        function sync() {
          weights[s] = unset.checked ? null : Math.round(parseFloat(range.value) * 100) / 100;
          range.disabled = unset.checked;
          d.replace(out, weights[s] === null ? '∅' : weights[s].toFixed(2));
          bar.style.width = Math.round(80 * (weights[s] || 0)) + 'px';
          renderDeltas();
        }
        range.addEventListener('input', sync);
        unset.addEventListener('change', sync);
        bar.style.width = Math.round(80 * (w || 0)) + 'px';
        return h('div', {'class': 'aslider'}, h('span', {'class': 'aslider-k'}, P(s, 'cluster')), range, ' ', out, ' ', bar, ' ', d.field('null', unset),
          srcModel(s) ? h('span', {'class': 'mut'}, ' ' + srcModel(s).entities.size + ' entities') : null);
      });
      var err = h('div', {'class': 'err-inline', role: 'alert'});
      var resultEl = h('div', null, live.profileResult[m.id] ? profileResult(live.profileResult[m.id]) : null);
      function submit() {
        var args = {profile_name: name.value.trim(), source_weights: {}};
        if (!args.profile_name) { d.replace(err, 'A profile needs a name.'); return; }
        srcs.forEach(function (s) { args.source_weights[s] = weights[s]; });
        if (axes.value.trim()) {
          try {
            var ax = JSON.parse(axes.value);
            if (!ax || typeof ax !== 'object' || Array.isArray(ax)) throw new Error('design_axes must be a JSON object.');
            args.design_axes = ax;
          } catch (e) { d.replace(err, 'design_axes: ' + e.message); return; }
        }
        d.replace(err, '');
        Cart.cmd.reweightProfile(m.id, args, {label: 'reweight → ' + (next || 'next revision')}).then(function (r) {
          if (r && r.queued) { d.replace(resultEl, h('p', {'class': 'mut'}, 'Queued. End Edits forks the revision.')); return; }
          live.profileResult[m.id] = r;
          d.replace(resultEl, profileResult(r));
        }, function (e) { d.replace(err, e.message); });
      }
      renderDeltas();
      d.replace(bodyEl, h('div', {'class': 'aprofile'},
        h('div', {'class': 'card'},
          h('h3', null, 'Source weights', prof ? [' · active profile ', P(prof, 'profile')] : null),
          sliders.length ? sliders : h('p', {'class': 'mut'}, 'This synthesis cluster imports no sources.'),
          h('div', {'class': 'av-row'}, h('span', {'class': 'av-prompt'}, 'Profile name:'), ' ', name),
          h('div', {'class': 'av-row'}, h('span', {'class': 'av-prompt'}, 'Design axes:'), ' ', axes),
          h('div', {'class': 'fsec'}, 'Changes'), deltas,
          h('p', {'class': exists ? 'disputed' : 'mut'}, next ? ['Forks ', h('code', null, next), exists ? ': that revision already exists, so this revision is probably not the latest; reweight from the newest one.' : ' (preview of the new revision id).']
            : 'This cluster id has no @revN suffix; reweight_synthesis_profile will reject it.'),
          err,
          h('div', {'class': 'av-end'}, d.button('reweight_synthesis_profile', submit, {'class': 'act primary'}))),
        resultEl));
    }

    function profileResult(r) {
      var stale = r.stale_derivations_to_review || [];
      var cands = r.high_weight_candidates_to_promote || [];
      return h('div', {'class': 'card'},
        h('h3', null, 'New revision ', P(r.new_revision_id, 'cluster')),
        h('div', {'class': 'bar'}, d.button('Open in Alignment', function () { ctx.navigate('alignment', r.new_revision_id, 'cluster'); }), ' ',
          ctx.isEnabled('diff') ? d.button('Diff → #diff', function () { ctx.navigate('diff', r.new_revision_id, 'cluster'); }) : null),
        h('div', {'class': 'fsec'}, 'Stale derivations to review (' + stale.length + ')'),
        stale.length ? h('table', {'class': 'grid'}, h('tbody', null, stale.map(function (s) {
          return h('tr', null, h('td', null, opBadge(s.operator), ' ', s.operator), h('td', null, (s.source_entities || []).map(function (q, i) { return [i ? ', ' : '', P(q, 'entity')]; })),
            h('td', null, 'prefer ', (s.preferred_counterparts || []).map(function (q, i) { return [i ? ', ' : '', P(q, 'entity')]; })), h('td', {'class': 'mut'}, d.shortId(s.derivation_id)));
        }))) : h('p', {'class': 'mut'}, 'none'),
        h('div', {'class': 'fsec'}, 'High-weight candidates to promote (' + cands.length + ')'),
        cands.length ? h('table', {'class': 'grid'}, h('tbody', null, cands.map(function (c) {
          return h('tr', null, h('td', null, P(c.source_entity, 'entity')), h('td', null, c.current_operator ? [opBadge(c.current_operator), ' ', c.current_operator] : '∅'),
            h('td', null, d.pill(c.alignment_rel), ' ', P(c.aligned_with, 'entity')));
        }))) : h('p', {'class': 'mut'}, 'none'));
    }

    d.replace(el, h('div', {'class': 'alignment'}, headEl, h('div', {'class': 'bar'}, tabsEl), bodyEl));
    renderHead();
    renderPanel();
    live.instance = instance;
    ensureImports();
    if (ctx.focus && ctx.focus.type === 'alignment') instance.showAlignment(ctx.focus.obj);

    return {
      focus: function (obj, type) {
        if (type === 'alignment') instance.showAlignment(obj);
      },
      refresh: function (nm, nctx) {
        m = nm;
        if (nctx && nctx.info) ctx.info = nctx.info;
        if (selected) selected = m.alignments.filter(function (a) { return a.id === selected.id; })[0] || null;
        ensureImports();
        renderHead();
        var editing = panel === 'flow' ? !!deriveHost.firstChild : panel === 'conflicts' ? !!bodyEl.querySelector('.askel-host .aderiv') : false;
        if (editing) schedule(); else renderPanel();
      },
      unmount: function () {
        F.widgets.releaseWithin(el);
        cleanups.forEach(function (fn) { fn(); });
        if (raf) cancelAnimationFrame(raf);
        live.instance = null;
      }
    };
  }
});

Cart.translator({name: 'Pick for alignment', from: 'entity', gesture: 'left', view: 'alignment', priority: 7,
  test: function (q, ctx, p) { return ctx.view === 'alignment' && !!live.instance && !!p && live.instance.ownsCanvas(p.el); },
  doc: function (q) { return 'Pair ' + Cart.presentation.describe(q, 'entity') + ' for record_alignment'; },
  run: function (q) { live.instance.pick(q); }});
Cart.translator({name: 'Show ribbon details', from: 'alignment', gesture: 'left', view: 'alignment', priority: 6,
  test: function (a, ctx) { return ctx.view === 'alignment' && !!live.instance; },
  doc: function (a) { return 'Show notes and distinguishing invariants of ' + Cart.presentation.describe(a, 'alignment'); },
  run: function (a) { live.instance.showAlignment(a); }});
Cart.translator({name: 'Derive…', from: 'entity', view: 'alignment',
  test: function (q, ctx) { return ctx.view === 'alignment' && !!live.instance && !!ctx.model && ctx.model.layer === 'synthesis' && (ctx.model.cluster.imports || []).indexOf(clusterOf(q)) >= 0; },
  doc: 'apply_derivation with this source entity',
  run: function (q) { live.instance.derive(q); }});
Cart.translator({name: 'Show in Alignment', from: 'alignment', view: 'alignment',
  test: function (a, ctx) { return ctx.view !== 'alignment'; },
  run: function (a, ctx) { ctx.navigate('alignment', a, 'alignment'); }});
