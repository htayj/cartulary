'use strict';
Cart.lib = Cart.lib || {};
var L = Cart.lib.layout = Cart.lib.layout || {};
var d = Cart.dom, h = d.h, P = Cart.present, S = Cart.store;

// Cart.relprose: ORM-style readings of reified :relation entities and role-bearing facts, oriented from
// one concept's point of view. Shared across Cards, Wiki, Inspector, and Matrix views independent of
// CARTULARY_UI_VIEWS filtering.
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

function relsLib() { return L.relations || null; }
function humanize(slug) {
  var r = relsLib();
  return r && r.humanize ? r.humanize(slug) : String(slug || '').replace(/^.*#/, '').replace(/[-_]+/g, ' ').trim();
}
function capitalize(s) { return s ? s.charAt(0).toUpperCase() + s.slice(1) : s; }
function flipCardinality(c) {
  if (!c || typeof c !== 'string') return c;
  var r = relsLib();
  if (r && r.flipCard) return r.flipCard(c);
  var parts = c.split(':');
  return parts.length === 2 ? parts[1] + ':' + parts[0] : c;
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

Cart.relprose = {
  KINDS: REL_KINDS, GROUPS: REL_GROUPS, readings: relationReadings, lines: relationLines,
  prose: relationProse, prune: pruneProse, edges: relationEdges, sentence: sentence,
  humanize: humanize, flipCardinality: flipCardinality
};
L.relprose = Cart.relprose;
