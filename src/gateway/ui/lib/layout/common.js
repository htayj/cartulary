'use strict';
Cart.lib = Cart.lib || {};
var L = Cart.lib.layout = Cart.lib.layout || {};
var d = Cart.dom, S = Cart.store;

var KNOWN_KINDS = ['concept', 'relation', 'invariant', 'operation', 'lifecycle-state', 'scenario', 'component', 'general',
  'predicate', 'attribute', 'event', 'rule', 'individual'];

function kindOf(e) {
  if (!e) return 'other';
  if (e.is_stub) return 'stub';
  return KNOWN_KINDS.indexOf(e.meta_kind) >= 0 ? e.meta_kind : 'other';
}

function resolveQid(m, text) {
  var v = String(text || '').trim();
  if (!v) return null;
  if (m.entity(v)) return v;
  if (v.indexOf('#') < 0 && m.entity(m.id + '#' + v)) return m.id + '#' + v;
  var lower = v.toLowerCase(), hit = null;
  m.entities.forEach(function (e) {
    if (!hit && ((e.canonical_name || '').toLowerCase() === lower || e.slug === v)) hit = e.qid;
  });
  return hit || (v.indexOf('#') > 0 ? v : null);
}

function entityPredicates(m) {
  var counts = new Map();
  m.byPredicate.forEach(function (facts, p) {
    var c = 0;
    facts.forEach(function (f) { if (S.objectQid(f)) c++; });
    if (c) counts.set(p, c);
  });
  m.preds.forEach(function (def, slug) { if (def.value_kind === 'entity' && !counts.has(slug)) counts.set(slug, 0); });
  return Array.from(counts.keys()).sort(function (a, b) { return (counts.get(b) - counts.get(a)) || (a < b ? -1 : 1); })
    .map(function (p) { return {slug: p, count: counts.get(p)}; });
}

function facetSummary(m, qid) {
  var e = m.entities.get(qid);
  if (!e) return {state: 'imported', done: 0, total: 0};
  if (e.is_stub) return {state: 'stub', done: 0, total: 0};
  var status = m.facetStatus(qid).filter(function (s) { return !(s.source === 'schema' && s.duplicatesPillar); });
  var total = status.length, done = status.filter(function (s) { return s.satisfied; }).length;
  if (!total) return {state: 'none', done: 0, total: 0};
  return {state: done === total ? 'complete' : 'partial', done: done, total: total};
}

function anchorKeys(m, qids) {
  var keys = [];
  qids.forEach(function (q) {
    if (keys.length || !q) return;
    m.anchorsOfEntity(q).forEach(function (a) { if (!a.missing && keys.indexOf(a.anchor_key) < 0) keys.push(a.anchor_key); });
  });
  return keys;
}

function tellEdge(ctx, o) {
  o = o || {};
  var m = ctx.model;
  if (!m) return Promise.resolve(null);
  if (m.mode === 'synthesize') {
    Cart.toast('Not a tell cluster', 'Synthesis clusters change through alignments and derivations, not tell.', 'warn');
    return Promise.resolve(null);
  }
  var preds = entityPredicates(m).map(function (p) { return p.slug; });
  if (o.predicate && preds.indexOf(o.predicate) < 0) preds.unshift(o.predicate);
  var catalog = m.layer === 'source-catalog';
  var fields = [
    {name: 'subject', label: 'Subject', value: o.subject || '', required: true, accept: 'entity'},
    {name: 'predicate', label: 'Predicate', type: 'select', value: o.predicate || preds[0] || '', options: preds.length ? preds : ['']},
    {name: 'custom', label: 'or new predicate', value: '', placeholder: 'slug', hint: 'Overrides the list when filled in.'},
    {name: 'object', label: 'Object', value: o.object || '', required: true, accept: 'entity'}
  ];
  if (catalog) {
    fields.push({name: 'anchors', label: 'Source anchors', value: anchorKeys(m, [o.subject, o.object]).join(', '), required: true,
      hint: 'Comma-separated anchor keys; catalog facts must cite at least one.'});
  }
  return Cart.ui.form(o.title || 'Tell relation', fields, {
    ok: 'Tell',
    intro: o.intro || null,
    validate: function (v) {
      if (!(v.custom.trim() || v.predicate)) return 'Choose or type a predicate.';
      if (!resolveQid(m, v.subject)) return 'Subject is not a known entity.';
      if (!resolveQid(m, v.object)) return 'Object is not a known entity.';
      return null;
    }
  }).then(function (v) {
    if (!v) return null;
    var pred = v.custom.trim() || v.predicate;
    var fact = {subject: resolveQid(m, v.subject), predicate: pred, object: {entity: resolveQid(m, v.object)}};
    var keys = catalog ? v.anchors.split(',').map(function (k) { return k.trim(); }).filter(Boolean) : undefined;
    return Cart.cmd.tell(ctx.cluster, [fact], {view: o.view || ctx.view, label: 'tell ' + pred + ' ' + m.label(fact.subject) + ' → ' + m.label(fact.object.entity),
      source_anchor_keys: keys});
  });
}

function storageKey(view, cluster, what) { return 'cart.' + view + '.' + what + '.' + cluster; }

function registerView(spec) {
  if (Cart.views && typeof Cart.views.register === 'function') return Cart.views.register(spec);
  return Cart.registerView(spec);
}

function navButtons(ctx, obj, type, ids) {
  var labels = {inspector: 'Inspector', cards: 'Cards', graph: 'Graph', hierarchy: 'Hierarchy', jtms: 'JTMS', wiki: 'Wiki',
    compass: 'Compass', containment: 'Containment'};
  return ids.filter(function (id) { return id !== ctx.view && ctx.isEnabled(id); }).map(function (id) {
    return d.button(labels[id] || id, function () { ctx.navigate(id, obj, type); }, {title: 'Open in ' + (labels[id] || id)});
  });
}

L.kindOf = kindOf;
L.KNOWN_KINDS = KNOWN_KINDS;
L.resolveQid = resolveQid;
L.entityPredicates = entityPredicates;
L.facetSummary = facetSummary;
L.tellEdge = tellEdge;
L.storageKey = storageKey;
L.registerView = registerView;
L.navButtons = navButtons;
