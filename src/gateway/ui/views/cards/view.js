'use strict';
var d = Cart.dom, h = d.h, P = Cart.present, S = Cart.store;

// Cart.relprose: ORM-style readings of reified :relation entities and role-bearing facts, oriented from
// one concept's point of view. Shared at render time with the Wiki, Inspector and Matrix views.
var REL_KINDS = {
  'is-a': {group: 'taxonomy', glyph: '▷', fwd: 'is a kind of', inv: 'has subtype'},
  'contains': {group: 'containment', glyph: '◆', fwd: 'contains', inv: 'part of / belongs to'},
  'part-of': {group: 'containment', glyph: '◆', fwd: 'part of / belongs to', inv: 'contains'},
  'owns': {group: 'ownership', glyph: '━', fwd: 'owns', inv: 'owned by'},
  'uses': {group: 'uses', glyph: '→', fwd: 'uses', inv: 'used by'},
  'mutates': {group: 'operations', glyph: '✎', fwd: 'mutates', inv: 'mutated by'},
  'constrains': {group: 'invariants', glyph: '§', fwd: 'constrains', inv: 'constrained by'},
  'derives-from': {group: 'uses', glyph: '→', fwd: 'derives from', inv: 'source of'},
  'succeeds': {group: 'uses', glyph: '→', fwd: 'succeeds', inv: 'precedes'},
  'relates': {group: 'uses', glyph: '→', fwd: 'relates to', inv: 'related from'}
};
var REL_GROUPS = [['taxonomy', 'Taxonomy'], ['ownership', 'Ownership'], ['containment', 'Containment'],
  ['uses', 'Uses & references'], ['operations', 'Operations'], ['invariants', 'Governing invariants']];
var KIND_HINTS = [
  ['is-a', ['is a', 'kind of', 'subtype', 'specializes', 'specialises']],
  ['part-of', ['part of', 'belongs to', 'belong to', 'member of', 'lives in', 'child of']],
  ['contains', ['contains', 'contain', 'holds', 'children', 'has many', 'composed of']],
  ['owns', ['owns', 'own', 'owner', 'manages', 'manage', 'managed by']],
  ['mutates', ['mutates', 'mutate', 'modifies', 'writes', 'updates']],
  ['constrains', ['constrains', 'governs', 'limits']],
  ['derives-from', ['derives', 'derived from', 'derives from']],
  ['succeeds', ['succeeds', 'follows']],
  ['uses', ['uses', 'use', 'refers to', 'references', 'points to']]
];
var INVERSE_KIND = {'contains': 'part-of', 'part-of': 'contains'};

function humanize(slug) { return String(slug || '').replace(/[-_]+/g, ' ').trim(); }
function capitalize(s) { return s ? s.charAt(0).toUpperCase() + s.slice(1) : s; }
function flipCardinality(c) {
  var parts = typeof c === 'string' ? c.split(':') : null;
  return parts && parts.length === 2 ? parts[1] + ':' + parts[0] : c;
}
function hintKind(text) {
  var t = ' ' + String(text || '').toLowerCase().replace(/[^a-z0-9]+/g, ' ').trim() + ' ';
  for (var i = 0; i < KIND_HINTS.length; i++) {
    if (KIND_HINTS[i][1].some(function (phrase) { return t.indexOf(' ' + phrase + ' ') >= 0; })) return KIND_HINTS[i][0];
  }
  return null;
}
function literalOf(m, qid, predicate) {
  var v = m.firstValue(qid, predicate);
  return typeof v === 'string' && v.trim() && !m.entity(v) ? v.trim() : null;
}

function relationReading(m, r) {
  var e = m.entity(r.qid) || {};
  var declared = literalOf(m, r.qid, 'relation-kind');
  var fwd = literalOf(m, r.qid, 'forward-verb');
  var inv = literalOf(m, r.qid, 'inverse-verb');
  var kind = declared && REL_KINDS[declared] ? declared : null;
  if (!kind) kind = hintKind(fwd) || (inv && INVERSE_KIND[hintKind(inv)]) || hintKind(e.slug) || 'relates';
  return {qid: r.qid, domain: r.domain, range: r.range, cardinality: r.cardinality, mutability: r.mutability,
    inverse: r.inverse, kind: kind, declaredKind: declared, fwd: fwd, inv: inv, name: e.canonical_name || e.slug || r.qid};
}

function relationReadings(m) {
  if (!m.memo.relReadings) m.memo.relReadings = m.relations().map(function (r) { return relationReading(m, r); });
  return m.memo.relReadings;
}

function orient(rd, fromDomain) {
  var k = REL_KINDS[rd.kind] || REL_KINDS.relates;
  var verb, explicit = true;
  if (fromDomain) verb = rd.fwd || (rd.kind !== 'relates' ? k.fwd : null);
  else verb = rd.inv || (rd.kind !== 'relates' ? k.inv : null);
  if (!verb) {
    explicit = false;
    verb = fromDomain ? humanize(rd.name) : (rd.inverse ? humanize(rd.inverse) : 'inverse of ' + humanize(rd.name));
  }
  var group = fromDomain ? k.group : (rd.kind === 'contains' || rd.kind === 'part-of' ? 'containment' : k.group);
  return {verb: verb, explicit: explicit, group: group, glyph: k.glyph,
    cardinality: fromDomain ? rd.cardinality : flipCardinality(rd.cardinality)};
}

function sentence(m, rd, fromDomain) {
  var o = orient(rd, fromDomain);
  var a = fromDomain ? rd.domain : rd.range, b = fromDomain ? rd.range : rd.domain;
  return m.label(a) + ' ' + o.glyph + ' ' + o.verb + (o.cardinality ? ' (' + o.cardinality + ')' : '') + ' → ' + m.label(b) +
    (rd.mutability ? ' [' + rd.mutability + ']' : '');
}

function factRoles(m, qid) {
  var out = [];
  function role(group, verb, other, fact, glyph) { out.push({group: group, verb: verb, other: other, fact: fact, glyph: glyph, explicit: true}); }
  (m.byObject.get(qid) || []).forEach(function (f) {
    var sub = m.entity(f.subject) || {};
    if (f.predicate === 'supertype' || f.predicate === 'is-a') role('taxonomy', 'has subtype', f.subject, f, '▷');
    else if (f.predicate === 'owned-by') role('ownership', 'owns', f.subject, f, '━');
    else if (f.predicate === 'mutates') role('operations', 'mutated by', f.subject, f, '✎');
    else if (f.predicate === 'typed-inputs') role('operations', 'input to', f.subject, f, '✎');
    else if (f.predicate === 'applies-to' && sub.meta_kind === 'invariant') role('invariants', 'governed by', f.subject, f, '§');
  });
  m.factsAbout(qid, 'owned-by').forEach(function (f) { var o = S.objectQid(f); if (o) role('ownership', 'owned by', o, f, '━'); });
  return out;
}

function relationLines(m, qid) {
  var lines = [];
  relationReadings(m).forEach(function (rd) {
    if (rd.qid === qid) return;
    [true, false].forEach(function (fromDomain) {
      if ((fromDomain ? rd.domain : rd.range) !== qid) return;
      var other = fromDomain ? rd.range : rd.domain;
      if (typeof other !== 'string') return;
      var o = orient(rd, fromDomain);
      lines.push({group: o.group, verb: o.verb, explicit: o.explicit, cardinality: o.cardinality, mutability: rd.mutability,
        other: other, relation: rd.qid, glyph: o.glyph, sentence: sentence(m, rd, fromDomain)});
    });
  });
  return lines.concat(factRoles(m, qid));
}

function lineNode(m, line) {
  var other = h('strong', null, P(line.other, 'entity'));
  var tail = [line.mutability ? h('span', {'class': 'rp-mut'}, ' (' + line.mutability + ')') : null,
    line.relation ? h('span', {'class': 'rp-via'}, ' · ', P(line.relation, 'entity', {label: 'relation'})) : null,
    line.fact ? h('span', {'class': 'rp-via'}, ' ', P(line.fact, 'fact', {label: '•'})) : null];
  if (line.group === 'invariants' && !line.relation) {
    var st = literalOf(m, line.other, 'statement');
    if (st) tail.push(h('span', {'class': 'rp-mut'}, ' — ' + st));
  }
  var card = line.cardinality ? h('span', {'class': 'rp-card'}, line.cardinality + ' ') : null;
  var head = line.explicit
    ? [h('span', {'class': 'rp-verb'}, capitalize(line.verb) + ': '), card, other]
    : [h('span', {'class': 'rp-verb'}, line.verb + (line.cardinality ? ' (' + line.cardinality + ')' : '') + ': '), other];
  return h('div', {'class': 'rp-line', title: line.sentence || null}, h('span', {'class': 'rp-glyph', 'aria-hidden': 'true'}, line.glyph + ' '), head, tail);
}

function relationOwnReading(m, qid) {
  var rd = relationReadings(m).filter(function (x) { return x.qid === qid; })[0];
  if (!rd || typeof rd.domain !== 'string' || typeof rd.range !== 'string') return null;
  var f = orient(rd, true), b = orient(rd, false);
  function verb(o) { return o.explicit ? ' ' + o.verb + ' ' : ' —' + o.verb + '→ '; }
  return h('div', {'class': 'rp-line rp-reads'}, h('span', {'class': 'rp-verb'}, 'Reads: '),
    h('strong', null, P(rd.domain, 'entity')), verb(f), f.cardinality ? h('span', {'class': 'rp-card'}, '(' + f.cardinality + ') ') : null,
    h('strong', null, P(rd.range, 'entity')), '; ', h('strong', null, P(rd.range, 'entity')), verb(b),
    b.cardinality ? h('span', {'class': 'rp-card'}, '(' + b.cardinality + ') ') : null, h('strong', null, P(rd.domain, 'entity')),
    rd.mutability ? h('span', {'class': 'rp-mut'}, ' (' + rd.mutability + ')') : null,
    h('span', {'class': 'rp-mut'}, ' · ' + rd.kind + (rd.declaredKind ? '' : ' (inferred)')));
}

// → {node, lines, coveredObjects, coveredSubjects}; coverage lets callers drop generic duplicates.
function relationProse(m, qid) {
  var lines = relationLines(m, qid);
  var coveredObjects = {}, coveredSubjects = {};
  lines.forEach(function (l) {
    coveredObjects[l.other] = 1;
    coveredSubjects[l.other] = 1;
    if (l.relation) coveredSubjects[l.relation] = 1;
  });
  var own = relationOwnReading(m, qid);
  if (!lines.length && !own) return {node: null, lines: lines, coveredObjects: coveredObjects, coveredSubjects: coveredSubjects};
  var groups = REL_GROUPS.map(function (g) {
    var ls = lines.filter(function (l) { return l.group === g[0]; });
    ls.sort(function (a, b) { return (a.verb < b.verb ? -1 : a.verb > b.verb ? 1 : 0) || (m.label(a.other) < m.label(b.other) ? -1 : 1); });
    return ls.length ? h('div', {'class': 'rp-group', 'data-group': g[0]}, h('div', {'class': 'rp-gh'}, g[1]), ls.map(function (l) { return lineNode(m, l); })) : null;
  });
  return {node: h('div', {'class': 'relprose'}, own, groups), lines: lines, coveredObjects: coveredObjects, coveredSubjects: coveredSubjects};
}

// Prose facet lines minus generic entries a relation reading already states.
function pruneProse(m, qid, prose, rel) {
  return prose.map(function (s) {
    if (s.facet === 'owned-by' && s.other) {
      return m.factsAbout(qid, 'owned-by').every(function (f) { return rel.coveredObjects[S.objectQid(f)]; }) ? null : s;
    }
    if (s.facet !== 'structural-relations' || s.missing) return s;
    var facts = m.factsAbout(qid, 'structural-relations');
    if (!facts.length) return rel.lines.some(function (l) { return l.relation; }) ? null : s;
    var rest = facts.filter(function (f) { return !rel.coveredObjects[S.objectQid(f)]; });
    if (!rest.length) return null;
    if (rest.length === facts.length) return s;
    return {facet: s.facet, missing: false, node: h('span', null, Cart.prose.PHRASES['structural-relations'] + ' ',
      Cart.prose.join(rest.map(function (f) { return Cart.prose.value(f, {}); })), '.')};
  }).filter(Boolean);
}

// Oriented semantic edges for adjacency matrices and diagrams: each relation once from its domain, and
// once inverted when its inverse reads as containment (so containers point at their parts).
function relationEdges(m) {
  var out = [];
  relationReadings(m).forEach(function (rd) {
    if (typeof rd.domain !== 'string' || typeof rd.range !== 'string') return;
    var f = orient(rd, true);
    out.push({from: rd.domain, to: rd.range, relation: rd.qid, kind: rd.kind, glyph: f.glyph, verb: f.verb,
      cardinality: f.cardinality, mutability: rd.mutability, inverse: false, sentence: sentence(m, rd, true)});
    if (rd.kind === 'part-of' || (rd.inv && hintKind(rd.inv) === 'contains')) {
      var b = orient(rd, false);
      out.push({from: rd.range, to: rd.domain, relation: rd.qid, kind: 'contains', glyph: REL_KINDS.contains.glyph, verb: b.verb,
        cardinality: b.cardinality, mutability: rd.mutability, inverse: true, sentence: sentence(m, rd, false)});
    }
  });
  return out;
}

Cart.relprose = {KINDS: REL_KINDS, GROUPS: REL_GROUPS, readings: relationReadings, lines: relationLines,
  prose: relationProse, prune: pruneProse, edges: relationEdges, sentence: sentence, humanize: humanize};

var MAX_PINNED = 4;
var PAGE = 60;
var CARD_INFERRED_LIMIT = 12;
var live = {instance: null};

function metaBadge(kind) { return h('span', {'class': 'meta meta-' + kind}, kind); }

function predicateChoices(m, e) {
  var seen = {}, out = [];
  var isSourceCatalog = (m.layer || (m.cluster && m.cluster.layer_kind)) === 'source-catalog';
  function addP(p, group) { if (p && !seen[p]) { seen[p] = 1; out.push({value: p, label: p + (group ? '  · ' + group : '')}); } }
  m.facetStatus(e.qid).forEach(function (s) {
    if (!isSourceCatalog && s.source === 'pillar') return;
    s.alternatives.forEach(function (p) { addP(p, s.satisfied ? '' : 'missing'); });
  });
  m.expectedPredicates(e.type).forEach(function (p) { addP(p, 'schema'); });
  Array.from(m.preds.keys()).sort().forEach(function (p) { addP(p, ''); });
  return out;
}

function quickAssertBar(m, e, ctx, opts) {
  var choices = predicateChoices(m, e);
  var pred = d.select(choices, choices[0] ? choices[0].value : null, {'aria-label': 'Predicate for ' + m.label(e.qid)});
  var value = h('input', {size: 20, 'aria-label': 'Value', placeholder: 'value'});
  var kindLabel = h('span', {'class': 'mut qa-kind'});
  var accepting = null;
  function kind() {
    var def = m.predicateDef(pred.value);
    return def ? def.value_kind : 'literal';
  }
  function sync() {
    var k = kind();
    d.replace(kindLabel, k);
    value.placeholder = k === 'entity' ? 'click an entity or type a qid' : 'literal value';
  }
  function release() {
    if (accepting) { Cart.context.pop(accepting); accepting = null; }
  }
  var pick = d.button('pick', function () {
    release();
    if (opts && opts.onAcceptStart) opts.onAcceptStart(release);
    accepting = Cart.context.push({accepting: 'entity', prompt: 'Use as ' + pred.value + ' of ' + m.label(e.qid),
      resolve: function (q) { accepting = null; value.value = q; value.focus(); }, cancel: function () { accepting = null; }});
  }, {title: 'Enter entity accept mode: click any entity presentation'});
  function submit() {
    var v = value.value.trim();
    if (!v) { value.focus(); return; }
    var def = m.predicateDef(pred.value);
    var dt = def && def.literal_datatype ? def.literal_datatype : undefined;
    var obj;
    try { obj = Cart.cmd.objectFor(kind(), v, kind() === 'literal' ? dt : undefined); }
    catch (err) { Cart.toast('Quick-Assert', err.message, 'warn'); value.focus(); return; }
    release();
    var fact = {subject: e.qid, predicate: pred.value, object: obj};
    Cart.cmd.tell(ctx.cluster, [fact], {view: 'cards', label: 'tell ' + pred.value + ' on ' + m.label(e.qid)}).then(function () { value.value = ''; }, function () {});
  }
  value.addEventListener('keydown', function (ev) { if (ev.key === 'Enter') submit(); });
  pred.addEventListener('change', sync);
  sync();
  var bar = h('div', {'class': 'qa'}, pred, ' ', value, ' ', kindLabel, ' ', pick, ' ', d.button('Tell', submit, {'class': 'act primary'}));
  bar.setPredicate = function (p) { pred.value = p; sync(); value.focus(); };
  bar.release = release;
  return bar;
}

var PILLAR_KEEP = {
  root: 1, supertype: 1, 'identity-basis': 1, 'lifetime-owner': 1, 'structural-relations': 1, 'state-facets': 1,
  domain: 1, range: 1, cardinality: 1, mutability: 1, 'inverse-slug': 1,
  'applies-to': 1, 'invariant-family': 1, statement: 1,
  'typed-inputs': 1, mutates: 1, 'preserves-invariants': 1, 'failure-or-edge-cases': 1
};

function renderInferredBlock(m, qid, inferred, ctx) {
  if (!inferred.length) return null;
  var groups = new Map();
  inferred.forEach(function (it) {
    var list = groups.get(it.predicate);
    if (!list) groups.set(it.predicate, list = []);
    list.push(it);
  });
  var queryAvail = !ctx.isEnabled || ctx.isEnabled('query');
  var e = m.entity(qid);
  var targetVal = (e && e.slug && String(qid).indexOf(m.id + '#') === 0) ? e.slug : qid;
  var lines = Array.from(groups.keys()).sort().map(function (pred) {
    var items = groups.get(pred);
    var srcPred = items[0] ? items[0].sourcePredicate : null;
    var shown = items.slice(0, CARD_INFERRED_LIMIT);
    var nodes = [];
    shown.forEach(function (it, i) {
      if (i) nodes.push(', ');
      nodes.push(P(it.target, 'entity'));
    });
    var tail = null;
    if (items.length > CARD_INFERRED_LIMIT) {
      var extra = items.length - CARD_INFERRED_LIMIT;
      tail = [
        h('span', {'class': 'mut'}, ' … +' + extra + ' more '),
        queryAvail && srcPred ? h('button', {
          type: 'button', 'class': 'inv-qbtn',
          onclick: function () {
            var qs = 'w=' + encodeURIComponent(srcPred) + ':equals:' + encodeURIComponent(targetVal);
            ctx.navigate('query', null, null, {cluster: ctx.cluster, clearFocus: true, query: qs});
          }
        }, '→ open in Query') : null
      ];
    }
    return h('div', {'class': 'inv-line'},
      P(pred, 'predicate'), ' ',
      h('span', {'class': 'inv-badge mut', title: srcPred ? 'Inferred inverse of ' + srcPred : 'Inferred inverse'}, '(inverse)'),
      ': ', nodes, tail);
  });
  return h('div', {'class': 'ecard-inferred'}, h('div', {'class': 'rp-gh'}, 'Inferred inverses'), lines);
}

function renderCard(m, e, ctx, opts) {
  opts = opts || {};
  var qid = e.qid;
  var findings = m.findingsBySubject.get(qid) || [];
  var disputes = m.disputesOf(qid);
  var incoming = m.byObject.get(qid) || [];
  var inferred = (!opts.compact && m.inferredInverseFacts) ? m.inferredInverseFacts(qid) : [];
  var inferredSourceIds = new Set();
  inferred.forEach(function (it) { if (it.sourceFact && it.sourceFact.id) inferredSourceIds.add(it.sourceFact.id); });
  var inferredNode = renderInferredBlock(m, qid, inferred, ctx);
  var anchors = m.anchorsOfEntity(qid);
  var pending = Cart.cmd.pendingFacts(ctx.cluster, qid);
  var rel = relationProse(m, qid);
  var prose = pruneProse(m, qid, Cart.prose.facets(m, qid, {cluster: ctx.cluster}), rel);
  var attrCandidates = [];
  prose.forEach(function (s) {
    if (s.missing || PILLAR_KEEP[s.facet]) return;
    var fs = m.factsAbout(qid, s.facet);
    if (fs.length && fs.every(function (f) { return S.objectQid(f) === null; })) attrCandidates = attrCandidates.concat(fs);
  });
  var classified = Cart.attrs && attrCandidates.length ? Cart.attrs.classify(attrCandidates) : null;
  var useCompactAttrs = !!(classified && (classified.compactCount >= 2 || classified.tags.length > 0 || classified.bools.length > 0 || classified.absentCount > 0));
  var attrsNode = useCompactAttrs ? Cart.attrs.render(classified, {m: m, dense: true, includeProse: false, maxTags: 16}) : null;
  if (useCompactAttrs) {
    prose = prose.filter(function (s) { return s.missing || PILLAR_KEEP[s.facet] || !classified.compactPredicates.has(s.facet); });
  }
  incoming = incoming.filter(function (f) { return !rel.coveredSubjects[f.subject] && !inferredSourceIds.has(f.id); });
  var incomingSubjects = dedupe(incoming.map(function (f) { return f.subject; }));
  var pinned = ctx.selection.has(qid);
  var qa = opts.compact ? null : quickAssertBar(m, e, ctx, opts);
  var card = h('article', {'class': 'ecard' + (e.is_stub ? ' stub' : '') + (findings.length ? ' has-findings' : '') + (pinned ? ' pinned' : ''),
    'data-qid': qid, 'aria-label': 'Card ' + m.label(qid)},
    h('header', {'class': 'ecard-h'},
      h('span', {'class': 'ecard-title'}, P(qid, 'entity')), ' ', metaBadge(e.is_stub ? 'stub' : e.meta_kind),
      e.type ? [' ', P(e.type, 'type', {'class': 'mut'})] : null,
      opts.compact ? null : h('button', {type: 'button', 'class': 'pin', 'aria-pressed': String(pinned), title: pinned ? 'Unpin' : 'Pin to compare',
        onclick: function () { ctx.select(qid, !ctx.selection.has(qid)); }}, pinned ? '◆' : '◇')),
    e.summary ? h('p', {'class': 'ecard-sum'}, e.summary) : null,
    (e.aliases || []).length ? h('p', {'class': 'mut ecard-alias'}, 'aka ' + e.aliases.join(', ')) : null,
    prose.length ? h('div', {'class': 'ecard-prose'}, prose.map(function (s) {
      return h('div', {'class': 'pline' + (s.missing ? ' missing' : '') + (s.other ? ' other' : ''), 'data-facet': s.facet}, s.node);
    })) : null,
    attrsNode ? h('div', {'class': 'ecard-attrs'}, attrsNode) : null,
    inferredNode,
    rel.node,
    pending.length ? h('div', {'class': 'pline pending'}, 'pending: ', pending.map(function (f, i) {
      return [i ? '; ' : '', f.predicate, ' ', S.isAbsentFact(f) ? h('span', {'class': 'attr-absent'}, 'none (verified)')
        : (f.object.entity ? P(f.object.entity, 'entity') : d.literalText(f.object.literal))];
    })) : null,
    disputes.length ? h('div', {'class': 'disputes'}, disputes.map(function (dp) {
      return h('div', {'class': 'disputed'}, '⚠ ', dp.predicate, ': ', dp.facts.map(function (f, i) {
        return [i ? ' vs ' : '', Cart.prose.value(f, {}), h('span', {'class': 'mut'}, ' (' + f.status + ')')];
      }));
    })) : null,
    incomingSubjects.length && !opts.compact ? h('div', {'class': 'pline links'}, h('span', {'class': 'mut'}, rel.lines.length ? 'Also referenced by: ' : 'Referenced by: '),
      Cart.prose.join(incomingSubjects.slice(0, 6).map(function (q) { return P(q, 'entity'); })),
      incomingSubjects.length > 6 ? h('span', {'class': 'mut'}, ' … ' + (incomingSubjects.length - 6) + ' more') : null) : null,
    anchors.length ? h('div', {'class': 'pline anchors'}, h('span', {'class': 'mut'}, 'Anchored in: '),
      Cart.prose.join(anchors.map(function (a) { return a.missing ? a.anchor_key : P(a, 'anchor', {label: a.anchor_key}); }))) : null,
    findings.length ? h('div', {'class': 'pline'}, findings.map(function (f) { return [P(f, 'finding', {label: f.kind, 'class': 'pill ' + f.severity}), ' ']; })) : null,
    qa);
  card.qa = qa;
  return card;
}

function dedupe(xs) { var seen = {}; return xs.filter(function (x) { if (seen[x]) return false; seen[x] = 1; return true; }); }

function compareStrip(m, ctx) {
  var pinned = Array.from(ctx.selection).filter(function (q) { return m.entities.has(q); }).slice(0, MAX_PINNED);
  if (!pinned.length) return h('p', {'class': 'mut'}, 'Pin up to ' + MAX_PINNED + ' cards (middle-click, Shift+Enter, or ◇) to compare them facet by facet.');
  var rows = [], seen = {};
  var proses = pinned.map(function (q) { return Cart.prose.facets(m, q, {cluster: ctx.cluster}); });
  proses.forEach(function (list) { list.forEach(function (s) { if (!seen[s.facet]) { seen[s.facet] = 1; rows.push(s.facet); } }); });
  return h('table', {'class': 'compare grid'},
    h('thead', null, h('tr', null, h('th', null, 'facet'), pinned.map(function (q) {
      return h('th', null, P(q, 'entity'), ' ', d.button('×', function () { ctx.select(q, false); }, {'aria-label': 'Unpin ' + m.label(q)}));
    }))),
    h('tbody', null, rows.map(function (facet) {
      var cells = proses.map(function (list) { return list.filter(function (s) { return s.facet === facet; })[0]; });
      var differs = dedupe(cells.map(function (c) { return c ? c.node.textContent : ''; })).length > 1;
      return h('tr', {'class': differs ? 'differs' : null}, h('td', null, facet), cells.map(function (c) {
        return h('td', {'class': c && c.missing ? 'missing' : null}, c ? c.node : h('span', {'class': 'mut'}, 'n/a'));
      }));
    })));
}

Cart.registerView({
  id: 'cards', label: 'Cards', order: 70, needs: ['jsonl'],
  mount: function (el, ctx) {
    var m = ctx.model;
    var saved = d.storeJson('cart.cards.filters') || {};
    var metaSel, typeSel, stubSel, findChk, search, layoutSel;
    var listEl = h('div', {'class': 'cards-list'});
    var stripEl = h('aside', {'class': 'cards-strip', 'aria-label': 'Compare pinned cards'});
    var countEl = h('span', {'class': 'mut'});
    var focusQid = null;
    var activeAccepts = new Set();

    function releaseAccepts() {
      activeAccepts.forEach(function (fn) { fn(); });
      activeAccepts.clear();
    }

    function onAcceptStart(releaseFn) {
      releaseAccepts();
      activeAccepts.add(releaseFn);
    }

    var cardOpts = {onAcceptStart: onAcceptStart};

    function buildFilters() {
      var metas = {}, typesSeen = {};
      m.entities.forEach(function (e) { metas[e.meta_kind] = 1; if (e.type) typesSeen[e.type] = 1; });
      metaSel = d.select([['', 'all meta kinds']].concat(Object.keys(metas).sort().map(function (k) { return [k, k]; })), saved.meta || '', {'aria-label': 'Meta kind'});
      typeSel = d.select([['', 'all types']].concat(Object.keys(typesSeen).sort().map(function (k) { return [k, k]; })), saved.type || '', {'aria-label': 'Type'});
      stubSel = d.select([['', 'stubs + defined'], ['defined', 'defined only'], ['stub', 'stubs only']], saved.stub || '', {'aria-label': 'Stub filter'});
      findChk = h('input', {type: 'checkbox', checked: !!saved.findings, 'aria-label': 'Has findings'});
      search = h('input', {type: 'search', placeholder: 'search name, alias, summary, facts', size: 28, value: saved.q || '', 'aria-label': 'Search cards'});
      layoutSel = d.select([['river', 'river'], ['grid', 'grid']], saved.layout || 'grid', {'aria-label': 'Layout'});
      [metaSel, typeSel, stubSel, findChk, layoutSel].forEach(function (c) { c.addEventListener('change', renderList); });
      search.addEventListener('input', d.debounce(renderList, 150));
    }

    function matches(e) {
      if (metaSel.value && e.meta_kind !== metaSel.value) return false;
      if (typeSel.value && e.type !== typeSel.value) return false;
      if (stubSel.value === 'stub' && !e.is_stub) return false;
      if (stubSel.value === 'defined' && e.is_stub) return false;
      if (findChk.checked && !(m.findingsBySubject.get(e.qid) || []).length) return false;
      var q = search.value.trim().toLowerCase();
      if (!q) return true;
      var hay = [e.qid, e.canonical_name, e.summary].concat(e.aliases || []).concat(m.factsAbout(e.qid).map(function (f) {
        return S.isAbsentFact(f) ? 'none (verified)' : (f.object && f.object.literal !== undefined ? String(f.object.literal) : '');
      })).join(' ').toLowerCase();
      return hay.indexOf(q) >= 0;
    }

    function renderList() {
      releaseAccepts();
      d.storeJson('cart.cards.filters', {meta: metaSel.value, type: typeSel.value, stub: stubSel.value, findings: findChk.checked, q: search.value, layout: layoutSel.value});
      listEl.className = 'cards-list ' + layoutSel.value;
      var list = m.sortedEntities().filter(matches);
      d.replace(countEl, list.length + ' of ' + m.entities.size + ' cards');
      d.clear(listEl);
      if (!list.length) { d.add(listEl, h('p', {'class': 'mut'}, 'No cards match.')); return; }
      d.more(list, PAGE, function (e) { return renderCard(m, e, ctx, cardOpts); }, listEl);
      if (focusQid) highlight(focusQid, false);
    }

    function renderStrip() {
      d.replace(stripEl, h('div', {'class': 'strip-h'}, 'Compare (' + Math.min(ctx.selection.size, MAX_PINNED) + '/' + MAX_PINNED + ')'), compareStrip(m, ctx));
    }

    function cardEl(qid) {
      var all = listEl.querySelectorAll('.ecard');
      for (var i = 0; i < all.length; i++) if (all[i].getAttribute('data-qid') === qid) return all[i];
      return null;
    }

    function highlight(qid, scroll) {
      var prev = listEl.querySelectorAll('.ecard.focused');
      for (var i = 0; i < prev.length; i++) prev[i].classList.remove('focused');
      var c = cardEl(qid);
      if (!c && m.entities.has(qid)) {
        metaSel.value = ''; typeSel.value = ''; stubSel.value = ''; findChk.checked = false; search.value = '';
        renderList();
        c = cardEl(qid);
        if (!c) {
          c = renderCard(m, m.entities.get(qid), ctx, cardOpts);
          listEl.insertBefore(c, listEl.firstChild);
        }
      }
      if (c) {
        c.classList.add('focused');
        if (scroll !== false) c.scrollIntoView({block: 'nearest', behavior: 'smooth'});
      }
      return c;
    }

    function focus(obj, type) {
      var qid = type === 'missing-facet' ? obj.qid : (Cart.presentation.isa(type, 'entity') ? obj : null);
      if (!qid && type === 'fact') qid = obj.subject;
      if (!qid) return;
      focusQid = qid;
      var c = highlight(qid);
      if (c && type === 'missing-facet' && c.qa) c.qa.setPredicate(obj.predicate);
    }

    buildFilters();
    d.replace(el, h('div', {'class': 'cards'},
      h('div', {'class': 'bar'}, metaSel, typeSel, stubSel, d.field('has findings', findChk), search, layoutSel, countEl),
      h('div', {'class': 'cards-body'}, listEl, stripEl)));
    renderList();
    renderStrip();
    ctx.onSelection(function () {
      renderStrip();
      var all = listEl.querySelectorAll('.ecard');
      for (var i = 0; i < all.length; i++) {
        var on = ctx.selection.has(all[i].getAttribute('data-qid'));
        all[i].classList.toggle('pinned', on);
        var b = all[i].querySelector('.pin');
        if (b) { b.setAttribute('aria-pressed', String(on)); d.replace(b, on ? '◆' : '◇'); }
      }
    });
    live.instance = {focus: focus};
    if (ctx.focus) focus(ctx.focus.obj, ctx.focus.type);
    return {
      focus: focus,
      refresh: function (nm, nctx) {
        m = nm;
        ctx.model = nm;
        if (nctx) ctx.info = nctx.info;
        renderList(); renderStrip();
        if (focusQid) highlight(focusQid, false);
      },
      unmount: function () { releaseAccepts(); live.instance = null; }
    };
  }
});

Cart.translator({name: 'Show card', from: 'entity', gesture: 'left', view: 'cards', priority: 5,
  test: function (q, ctx) { return ctx.view === 'cards' && !!ctx.model && ctx.model.entities.has(q); },
  doc: function (q) { return 'Go to the card for ' + Cart.presentation.describe(q, 'entity'); },
  run: function (q, ctx) { ctx.setFocus(q, 'entity'); if (live.instance) live.instance.focus(q, 'entity'); }});
Cart.translator({name: 'Open card', from: 'entity', view: 'cards', priority: 0,
  test: function (q, ctx) { return ctx.view !== 'cards' && !!ctx.model && ctx.model.entities.has(q); },
  run: function (q, ctx) { ctx.navigate('cards', q, 'entity'); }});
Cart.translator({name: 'Pin card', from: 'entity', gesture: 'middle', view: 'cards',
  priority: 4, test: function (q, ctx) { return ctx.view === 'cards' && !ctx.selection.has(q); },
  doc: 'Pin to the compare strip',
  run: function (q, ctx) { ctx.select(q, true); }});
Cart.translator({name: 'Unpin card', from: 'entity', gesture: 'middle', view: 'cards',
  priority: 4, test: function (q, ctx) { return ctx.view === 'cards' && ctx.selection.has(q); },
  doc: 'Remove from the compare strip',
  run: function (q, ctx) { ctx.select(q, false); }});
Cart.translator({name: 'Fill on card', from: 'missing-facet', gesture: 'left', view: 'cards', priority: 3,
  test: function (o, ctx) { return ctx.view === 'cards' && !!live.instance; },
  doc: function (o) { return 'Quick-Assert ' + o.predicate + ' on this card'; },
  run: function (o) { live.instance.focus(o, 'missing-facet'); }});
