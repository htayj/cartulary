'use strict';
Cart.lib = Cart.lib || {};
var L = Cart.lib.layout = Cart.lib.layout || {};
var S = Cart.store;

var KINDS = ['taxonomy', 'contains', 'owns', 'assoc', 'process', 'constraint'];
var KIND_META = {
  taxonomy: {glyph: '▷', label: 'is-a', title: 'Taxonomy: supertype / subtype / instance-of'},
  contains: {glyph: '◆', label: 'contains', title: 'Containment / composition: whole ◆→ part'},
  owns: {glyph: '━', label: 'owns', title: 'Ownership / management: owner → owned'},
  assoc: {glyph: '→', label: 'relates', title: 'Association: uses, references, runs on, designed by…'},
  process: {glyph: '╌', label: 'process', title: 'Process: operations mutating, consuming or producing'},
  constraint: {glyph: '┄', label: 'constraint', title: 'Constraint: invariants applying to or preserved by'}
};

var STRUCTURAL = 'structural-relations';

var PRED_KIND = {};
[['taxonomy', ['supertype', 'subsumes', 'is-a', 'subclass-of', 'instance-of', 'kind-of', 'subtype-of']],
  ['contains', ['contains', 'has-part', 'part-of', 'component-of', 'has-component', 'member-of', 'includes-component',
    'has-member', 'child-of', 'parent-of', 'parent', 'has-child', 'includes']],
  ['owns', ['owns', 'owned-by', 'managed-by', 'frame-managed-by', 'lifetime-owner']],
  ['process', ['mutates', 'typed-inputs', 'operates-on', 'produces', 'consumes', 'executes', 'supports-operation']],
  ['constraint', ['applies-to', 'preserves-invariants', 'constrains', 'governed-by', 'tests-invariant', 'inherits-invariant',
    'violates-invariant']]
].forEach(function (row) { row[1].forEach(function (p) { PRED_KIND[p] = row[0]; }); });

var KIND_ALIASES = {
  'is-a': 'taxonomy', taxonomy: 'taxonomy', subtype: 'taxonomy',
  contains: 'contains', 'part-of': 'contains', composition: 'contains', containment: 'contains',
  owns: 'owns', ownership: 'owns',
  mutates: 'process', process: 'process', operation: 'process',
  constrains: 'constraint', constraint: 'constraint', invariant: 'constraint',
  assoc: 'assoc', association: 'assoc', relates: 'assoc'
};

var SUPER_IS_SUBJECT = {subsumes: 1};
var WHOLE_IS_OBJECT = {'part-of': 1, 'component-of': 1, 'member-of': 1, 'child-of': 1, parent: 1};
var OWNER_IS_SUBJECT = {owns: 1};

var VERBS = {
  supertype: ['is a', 'has subtype'], 'is-a': ['is a', 'has subtype'], 'subclass-of': ['subclass of', 'superclass of'],
  'instance-of': ['instance of', 'has instance'], 'kind-of': ['kind of', 'has kind'], 'subtype-of': ['subtype of', 'has subtype'],
  subsumes: ['subsumes', 'is a'],
  contains: ['contains', 'belongs to'], 'has-part': ['has part', 'part of'], 'part-of': ['part of', 'has part'],
  'component-of': ['component of', 'has component'], 'has-component': ['has component', 'component of'],
  'includes-component': ['includes component', 'component of'], 'member-of': ['member of', 'has member'],
  'has-member': ['has member', 'member of'], 'child-of': ['child of', 'parent of'], 'parent-of': ['parent of', 'child of'],
  parent: ['parent', 'child'], 'has-child': ['has child', 'child of'], includes: ['includes', 'included in'],
  owns: ['owns', 'owned by'], 'owned-by': ['owned by', 'owns'], 'managed-by': ['managed by', 'manages'],
  'frame-managed-by': ['managed by', 'manages'], 'lifetime-owner': ['lifetime owner', 'owns lifetime of'],
  mutates: ['mutates', 'mutated by'], 'typed-inputs': ['takes input', 'input to'], 'operates-on': ['operates on', 'operated on by'],
  produces: ['produces', 'produced by'], consumes: ['consumes', 'consumed by'], executes: ['executes', 'executed by'],
  'supports-operation': ['supports', 'supported by'],
  'applies-to': ['applies to', 'governed by'], 'preserves-invariants': ['preserves', 'preserved by'],
  constrains: ['constrains', 'constrained by'], 'governed-by': ['governed by', 'governs'], 'tests-invariant': ['tests', 'tested by'],
  'inherits-invariant': ['inherits invariant', 'invariant inherited by'], 'violates-invariant': ['violates', 'violated by'],
  'structural-relations': ['relates to', 'related to'],
  'runs-on': ['runs on', 'hosts'], 'runs-os': ['runs OS', 'runs on'], 'written-in': ['written in', 'language of'],
  'successor-of': ['successor of', 'predecessor of'], 'predecessor-of': ['predecessor of', 'successor of'],
  'influenced-by': ['influenced by', 'influenced'], 'designed-by': ['designed by', 'designed'],
  'developed-by': ['developed by', 'developed'], 'employed-by': ['employed by', 'employs'], manufacturer: ['manufacturer', 'manufactured'],
  'published-by': ['published by', 'published'], 'derived-from': ['derived from', 'source of'], 'derives-from': ['derives from', 'source of'],
  'uses-bus': ['uses bus', 'bus of'], cpu: ['CPU', 'CPU of'], processor: ['processor', 'processor of'], 'dialect-of': ['dialect of', 'has dialect'],
  'release-of': ['release of', 'has release'], 'conforms-to': ['conforms to', 'conformed to by'], 'implemented-on': ['implemented on', 'implements'],
  'observed-running-on': ['observed running on', 'observed hosting'], 'machine-family': ['machine family', 'family member'],
  uses: ['uses', 'used by'], references: ['references', 'referenced by'], emulates: ['emulates', 'emulated by']
};

var CONTAINER_NOUNS = ['frame', 'group', 'layout', 'container', 'window', 'folder', 'directory', 'package', 'module', 'collection',
  'bundle', 'tree', 'document', 'page', 'panel', 'workspace', 'session', 'suite', 'library', 'catalog', 'archive', 'volume',
  'rack', 'chassis', 'board', 'tab', 'pane', 'screen', 'desktop', 'region'];

function humanize(slug) { return String(slug || '').replace(/^.*#/, '').replace(/[-_]+/g, ' ').trim(); }

function lastTok(slug) { var t = String(slug || '').replace(/^.*#/, '').split('-'); return t[t.length - 1]; }
function slugOf(m, qid) { var e = qid ? m.entity(qid) : null; return e ? e.slug : String(qid || '').replace(/^.*#/, ''); }

function plural(w) {
  if (/[^aeiou]y$/.test(w)) return w.slice(0, -1) + 'ies';
  if (/(s|x|z|ch|sh)$/.test(w)) return w + 'es';
  return w + 's';
}

function flipCard(c) {
  if (!c || typeof c !== 'string') return c || '';
  var parts = c.split(':');
  return parts.length === 2 ? parts[1] + ':' + parts[0] : c;
}

function withCard(verb, card) { return card ? verb + ' (' + card + ')' : verb; }

function passive(verb) {
  var words = verb.split(' ');
  if (words.length !== 1) return null;
  var w = words[0];
  if (!/s$/.test(w) || /ss$/.test(w)) return null;
  var stem = w.slice(0, -1);
  if (/es$/.test(w) && /[tcsmudgvz]es$/.test(w)) return stem + 'd by';
  return stem + 'ed by';
}

function genericInverse(verb) {
  var by = /^(.*) by$/.exec(verb);
  if (by) return by[1];
  var of = /^(.*) of$/.exec(verb);
  if (of) return 'has ' + of[1];
  return passive(verb) || '← ' + verb;
}

function predicateKind(pred) {
  if (PRED_KIND[pred]) return PRED_KIND[pred];
  if (/^(align|deriv):/.test(pred)) return 'assoc';
  return 'assoc';
}

function predicateVerbs(m, pred) {
  var v = VERBS[pred];
  if (v) return {forward: v[0], inverse: v[1]};
  if (/^align:/.test(pred)) { var rel = humanize(pred.slice(6)); return {forward: rel, inverse: rel + ' (inverse)'}; }
  if (/^deriv:/.test(pred)) { var op = humanize(pred.slice(6)); return {forward: op + ' →', inverse: '← ' + op}; }
  var forward = humanize(pred);
  var def = m && m.predicateDef ? m.predicateDef(pred) : null;
  var inverse = def && def.inverse ? humanize(def.inverse) : genericInverse(forward);
  return {forward: forward, inverse: inverse};
}

function stripEndpoint(slug, endpointSlug) {
  var s = String(slug || '');
  var e = String(endpointSlug || '');
  if (!s) return '';
  var candidates = [e, lastTok(e), e.split('-')[0]].filter(function (c, i, all) { return c && all.indexOf(c) === i; });
  for (var i = 0; i < candidates.length; i++) {
    var c = candidates[i];
    if (s.indexOf(c + '-') === 0 && s.length > c.length + 1) return s.slice(c.length + 1);
  }
  return s;
}

function tokenHit(text, list) {
  return list.some(function (p) { return new RegExp('(^|-)' + p.replace(/[.*+?^${}()|[\]\\]/g, '\\$&') + '(-|$)').test(text); });
}

function containerPattern(name, wholeSlug, partSlug) {
  var wt = lastTok(wholeSlug), pt = lastTok(partSlug);
  if (!name || !wt || !pt || CONTAINER_NOUNS.indexOf(wt) < 0) return false;
  return name.indexOf(wt + '-') === 0 && (name === wt + '-' + plural(pt) || new RegExp('-' + plural(pt) + '$').test(name));
}

function relatorFacts(m, qid) {
  var get = function (p) { return m.firstValue(qid, p); };
  return {domain: get('domain'), range: get('range'), cardinality: get('cardinality'), mutability: get('mutability'),
    inverse: get('inverse-slug'), relationKind: get('relation-kind'), forwardVerb: get('forward-verb'), inverseVerb: get('inverse-verb')};
}

function classifyRelator(m, qid, r) {
  var explicit = r.relationKind ? KIND_ALIASES[String(r.relationKind).toLowerCase()] : null;
  if (explicit) return explicit;
  var e = m.entity(qid);
  var slug = e ? e.slug : slugOf(m, qid);
  var names = [slug, String(r.inverse || ''), e && e.canonical_name ? String(e.canonical_name).toLowerCase().replace(/\s+/g, '-') : '']
    .filter(Boolean);
  var any = function (list) { return names.some(function (n) { return tokenHit(n, list); }); };
  if (any(['supertype', 'subsumes', 'is-a', 'subclass-of', 'instance-of', 'kind-of', 'subtype-of'])) return 'taxonomy';
  if (any(['owns', 'owned-by', 'managed-by', 'lifetime-owner'])) return 'owns';
  if (any(['contains', 'has-part', 'part-of', 'component-of', 'has-component', 'member-of', 'parent', 'children', 'child-of',
    'includes', 'members', 'components', 'parts'])) return 'contains';
  var ds = slugOf(m, r.domain), rs = slugOf(m, r.range), card = String(r.cardinality || '');
  if (card === '1:N' && names.some(function (n) { return containerPattern(n, ds, rs); })) return 'contains';
  if (card === 'N:1' && names.some(function (n) { return containerPattern(n, rs, ds); })) return 'contains';
  if (any(['mutates', 'typed-inputs', 'operates-on', 'produces', 'consumes', 'executes', 'supports-operation'])) return 'process';
  if (any(['applies-to', 'preserves-invariants', 'constrains', 'governed-by', 'tests-invariant', 'inherits-invariant',
    'violates-invariant'])) return 'constraint';
  return 'assoc';
}

var ACTIVE = {managed: 'manages', owned: 'owns', governed: 'governs', controlled: 'controls', held: 'holds', run: 'runs',
  hosted: 'hosts', created: 'creates', allocated: 'allocates'};

function activeOwner(verb) {
  var m = /^(.*) by$/.exec(verb || '');
  return m ? ACTIVE[m[1].split(' ').pop()] || null : null;
}

function relatorEdge(m, qid) {
  var r = relatorFacts(m, qid);
  if (typeof r.domain !== 'string' || typeof r.range !== 'string') return null;
  var e = m.entity(qid);
  var slug = e ? e.slug : slugOf(m, qid);
  var kind = classifyRelator(m, qid, r);
  var ds = slugOf(m, r.domain), rs = slugOf(m, r.range);
  var card = typeof r.cardinality === 'string' ? r.cardinality : '';
  var fwd = r.forwardVerb ? String(r.forwardVerb) : humanize(stripEndpoint(slug, ds));
  var inv = r.inverseVerb ? String(r.inverseVerb) : (r.inverse ? humanize(stripEndpoint(String(r.inverse), rs)) : genericInverse(fwd));
  var from = r.domain, to = r.range, verb = fwd, inverseVerb = inv, fcard = card;
  var tokens = slug + '-' + String(r.inverse || '');
  if (kind === 'contains') {
    var wholeIsRange = card === 'N:1' || (!card || card === '1:1' || card === 'M:N') && tokenHit(slug, ['part-of', 'member-of', 'parent', 'child-of', 'component-of']);
    if (wholeIsRange) {
      from = r.range; to = r.domain; fcard = flipCard(card);
      verb = r.inverseVerb ? String(r.inverseVerb) : 'contains';
      inverseVerb = r.forwardVerb ? String(r.forwardVerb) : 'belongs to';
    } else {
      verb = r.forwardVerb ? String(r.forwardVerb) : 'contains';
      inverseVerb = r.inverseVerb ? String(r.inverseVerb) : 'belongs to';
    }
  } else if (kind === 'owns') {
    var ownerIsRange = tokenHit(slug, ['owned-by', 'managed-by', 'lifetime-owner']) || /-by$/.test(slug) ||
      (!tokenHit(slug, ['owns']) && card === 'N:1');
    if (ownerIsRange) {
      from = r.range; to = r.domain; fcard = flipCard(card);
      verb = r.inverseVerb ? String(r.inverseVerb) : (activeOwner(fwd) || 'owns');
      inverseVerb = fwd;
    } else {
      inverseVerb = r.inverseVerb ? String(r.inverseVerb) : (/ by$/.test(inv) ? inv : 'owned by');
    }
  } else if (kind === 'taxonomy') {
    if (tokenHit(tokens, ['subsumes'])) { from = r.range; to = r.domain; fcard = flipCard(card); verb = inv; inverseVerb = fwd; }
    if (!r.forwardVerb && from === r.domain) { verb = 'is a'; inverseVerb = r.inverseVerb ? String(r.inverseVerb) : 'has subtype'; }
  }
  return {
    id: 'rel:' + qid, from: from, to: to, s: r.domain, t: r.range, kind: kind, verb: verb, inverseVerb: inverseVerb,
    card: fcard, inverseCard: flipCard(fcard), label: withCard(verb, fcard), inverseLabel: withCard(inverseVerb, flipCard(fcard)),
    pred: 'relation:' + slug, name: e ? (e.canonical_name || e.slug) : humanize(slug), relator: qid, fact: null,
    obj: qid, objType: 'entity', mutability: r.mutability, relationKind: r.relationKind || null,
    inverseSlug: r.inverse || null, domain: r.domain, range: r.range, cardinality: card, live: true, collapsed: true
  };
}

function factEdge(m, f) {
  if (S.isAbsentFact(f)) return null;
  var t = S.objectQid(f);
  if (!t) return null;
  var pred = f.predicate, kind = predicateKind(pred), v = predicateVerbs(m, pred);
  var from = f.subject, to = t, verb = v.forward, inverseVerb = v.inverse;
  var flip = (kind === 'taxonomy' && SUPER_IS_SUBJECT[pred]) ||
    (kind === 'contains' && WHOLE_IS_OBJECT[pred]) ||
    (kind === 'owns' && !OWNER_IS_SUBJECT[pred]);
  if (flip) { from = t; to = f.subject; verb = v.inverse; inverseVerb = v.forward; }
  return {
    id: 'fact:' + f.id, from: from, to: to, s: f.subject, t: t, kind: kind, verb: verb, inverseVerb: inverseVerb,
    card: '', inverseCard: '', label: verb, inverseLabel: inverseVerb, pred: pred, name: humanize(pred), relator: null, fact: f,
    obj: f, objType: 'fact', mutability: null, live: S.isLive(f), disputed: f.status === 'disputed', collapsed: false
  };
}

function alignmentEdge(m, a) {
  if (!a.left || !a.right) return null;
  var pred = 'align:' + a.alignment_rel, v = predicateVerbs(m, pred);
  return {
    id: 'align:' + a.id, from: a.left, to: a.right, s: a.left, t: a.right, kind: 'assoc', verb: v.forward, inverseVerb: v.inverse,
    card: '', inverseCard: '', label: v.forward, inverseLabel: v.inverse, pred: pred, name: humanize(pred), relator: null, fact: null,
    obj: a, objType: 'alignment', mutability: null, live: true, collapsed: false
  };
}

function pairKey(a, b) { return a < b ? a + '|' + b : b + '|' + a; }

function index(m) {
  var memo = m.memo || (m.memo = {});
  if (memo.relIndex) return memo.relIndex;
  var relators = new Map(), pairs = new Set();
  m.relations().forEach(function (r) {
    var edge = relatorEdge(m, r.qid);
    if (!edge) return;
    relators.set(r.qid, edge);
    pairs.add(pairKey(edge.from, edge.to));
  });
  var other = new Set();
  relators.forEach(function (edge, qid) {
    (m.bySubject.get(qid) || []).forEach(function (f) {
      if (!S.isAbsentFact(f) && S.objectQid(f) && f.predicate !== 'domain' && f.predicate !== 'range') other.add(qid);
    });
    (m.byObject.get(qid) || []).forEach(function () { other.add(qid); });
  });
  memo.relIndex = {
    relators: relators, pairs: pairs, keepNode: other,
    collapsesFact: function (f) {
      return relators.has(f.subject) && (f.predicate === 'domain' || f.predicate === 'range');
    },
    redundant: function (f) {
      if (S.isAbsentFact(f)) return false;
      var t = S.objectQid(f);
      return f.predicate === STRUCTURAL && !!t && pairs.has(pairKey(f.subject, t));
    },
    hidesNode: function (qid) { return relators.has(qid) && !other.has(qid); }
  };
  return memo.relIndex;
}

function project(m, opts) {
  opts = opts || {};
  var collapse = opts.collapseRelations !== false;
  var memo = m.memo || (m.memo = {});
  var key = 'relProject:' + (collapse ? 1 : 0);
  if (memo[key]) return memo[key];
  var idx = index(m);
  var edges = [], suppressed = 0;
  m.bySubject.forEach(function (facts) {
    facts.forEach(function (f) {
      if (S.isAbsentFact(f) || !S.objectQid(f)) return;
      if (collapse && (idx.collapsesFact(f))) return;
      if (collapse && idx.redundant(f)) { suppressed++; return; }
      var e = factEdge(m, f);
      if (e) edges.push(e);
    });
  });
  if (collapse) idx.relators.forEach(function (e) { edges.push(e); });
  m.alignments.forEach(function (a) { var e = alignmentEdge(m, a); if (e) edges.push(e); });
  var byNode = new Map();
  edges.forEach(function (e) {
    (byNode.get(e.from) || byNode.set(e.from, []).get(e.from)).push(e);
    if (e.to !== e.from) (byNode.get(e.to) || byNode.set(e.to, []).get(e.to)).push(e);
  });
  var hidden = new Set();
  if (collapse) idx.relators.forEach(function (e, q) { if (idx.hidesNode(q)) hidden.add(q); });
  memo[key] = {edges: edges, byNode: byNode, hidden: hidden, suppressed: suppressed, collapsed: collapse ? idx.relators.size : 0};
  return memo[key];
}

function incident(proj, qid) {
  return (proj.byNode.get(qid) || []).map(function (e) {
    var outward = e.from === qid;
    return {edge: e, other: outward ? e.to : e.from, outward: outward};
  }).filter(function (x) { return x.other !== qid; });
}

function hop(e, fromQid) {
  var fwd = e.from === fromQid;
  return {from: fromQid, to: fwd ? e.to : e.from, label: fwd ? e.label : e.inverseLabel, verb: fwd ? e.verb : e.inverseVerb,
    relKind: e.kind, cardinality: fwd ? e.card : e.inverseCard, forward: fwd, obj: e.obj, objType: e.objType, edge: e};
}

var KIND_RANK = {contains: 0, owns: 1, taxonomy: 2, assoc: 3, process: 4, constraint: 5};

function findPaths(m, fromQid, toQid, opts) {
  opts = opts || {};
  var maxPaths = opts.maxPaths || 3, maxDepth = opts.maxDepth || 6, budget = opts.budget || 60000;
  if (!fromQid || !toQid) return [];
  var proj = project(m, {collapseRelations: opts.collapseRelations !== false});
  if (fromQid === toQid) return [[]];
  var adj = function (q) {
    var best = new Map();
    incident(proj, q).forEach(function (x) {
      var cur = best.get(x.other);
      if (!cur || KIND_RANK[x.edge.kind] < KIND_RANK[cur.kind]) best.set(x.other, x.edge);
    });
    return best;
  };
  var adjCache = new Map();
  var nbrs = function (q) { var a = adjCache.get(q); if (!a) { a = adj(q); adjCache.set(q, a); } return a; };
  var distT = new Map([[toQid, 0]]), frontier = [toQid];
  for (var depth = 0; depth < maxDepth && frontier.length; depth++) {
    var next = [];
    frontier.forEach(function (q) {
      nbrs(q).forEach(function (e, o) { if (!distT.has(o)) { distT.set(o, depth + 1); next.push(o); } });
    });
    frontier = next;
  }
  if (!distT.has(fromQid)) return [];
  var found = [], seenSeq = new Set(), steps = 0;
  var shortest = distT.get(fromQid);
  for (var limit = shortest; limit <= Math.min(maxDepth, shortest + 1) && found.length < maxPaths; limit++) {
    var stack = [[fromQid]];
    while (stack.length && found.length < maxPaths && steps < budget) {
      var path = stack.shift();
      var last = path[path.length - 1];
      steps++;
      if (last === toQid) {
        var key = path.join('>');
        if (!seenSeq.has(key)) { seenSeq.add(key); found.push(path); }
        continue;
      }
      var len = path.length - 1;
      var cands = [];
      nbrs(last).forEach(function (e, o) {
        if (path.indexOf(o) >= 0 || !distT.has(o)) return;
        if (len + 1 + distT.get(o) > limit) return;
        cands.push({o: o, e: e});
      });
      cands.sort(function (a, b) { return (distT.get(a.o) - distT.get(b.o)) || (KIND_RANK[a.e.kind] - KIND_RANK[b.e.kind]); });
      cands.forEach(function (c) { stack.push(path.concat([c.o])); });
    }
  }
  return found.map(function (seq) {
    var hops = [];
    for (var i = 0; i + 1 < seq.length; i++) {
      var e = nbrs(seq[i]).get(seq[i + 1]);
      var hp = hop(e, seq[i]);
      hops.push({from: hp.from, to: hp.to, label: hp.label, relKind: hp.relKind, cardinality: hp.cardinality,
        obj: hp.obj, objType: hp.objType, edge: e});
    }
    return hops;
  });
}

function outerOf(e) { return e.kind === 'taxonomy' ? e.to : e.from; }
function innerOf(e) { return e.kind === 'taxonomy' ? e.from : e.to; }

var MARKERS = {
  arrow: {viewBox: '0 -4 8 8', w: 9, h: 9, refX: 7.5, path: 'M0,-4L8,0L0,4Z', cls: 'sem-mk-fill'},
  hollow: {viewBox: '-1 -6 13 12', w: 13, h: 12, refX: 11, path: 'M0,-5L11,0L0,5Z', cls: 'sem-mk-hollow'},
  diamond: {viewBox: '0 -4.5 15 9', w: 15, h: 9, refX: 0.6, path: 'M0.5,0L7.5,-4L14.5,0L7.5,4Z', cls: 'sem-mk-fill'}
};

function marker(id, spec, kind, extra) {
  var svg = Cart.dom.svg;
  return svg('marker', {id: id, viewBox: spec.viewBox, refX: spec.refX, refY: 0, markerWidth: spec.w, markerHeight: spec.h,
    markerUnits: 'userSpaceOnUse', orient: 'auto', 'class': 'sem-marker rk-' + kind + (extra ? ' ' + extra : '')},
  svg('path', {d: spec.path, 'class': spec.cls}));
}

function edgeMarkers(prefix) {
  var out = [];
  KINDS.forEach(function (k) {
    out.push(marker(prefix + '-' + k, k === 'taxonomy' ? MARKERS.hollow : MARKERS.arrow, k));
  });
  out.push(marker(prefix + '-diamond', MARKERS.diamond, 'contains'));
  out.push(marker(prefix + '-diamond-end', Object.assign({}, MARKERS.diamond, {refX: 14.4}), 'contains'));
  out.push(marker(prefix + '-taxonomy-arrow', MARKERS.arrow, 'taxonomy'));
  out.push(marker(prefix + '-bad', MARKERS.arrow, 'assoc', 'bad'));
  return out;
}

function markEdge(el, prefix, kind, opts) {
  opts = opts || {};
  var end = opts.bad ? 'bad' : kind, start = kind === 'contains' ? 'diamond' : null;
  if (opts.reverse && kind === 'contains') { end = 'diamond-end'; start = null; }
  if (opts.reverse && kind === 'taxonomy') end = 'taxonomy-arrow';
  el.setAttribute('marker-end', 'url(#' + prefix + '-' + end + ')');
  if (start) el.setAttribute('marker-start', 'url(#' + prefix + '-' + start + ')');
  else el.removeAttribute('marker-start');
  return el;
}

function clip(text, max) {
  var s = String(text || '');
  return s.length > max ? s.slice(0, max - 1) + '…' : s;
}

var PILL_CHAR_W = 6.1, PILL_H = 15;

function pillWidth(text) { return Math.round(String(text).length * PILL_CHAR_W + 12); }

function pill(text, kind, el) {
  var svg = Cart.dom.svg;
  var w = pillWidth(text);
  var g = el || svg('g', null);
  g.classList.add('sem-pill');
  g.classList.add('rk-' + kind);
  Cart.dom.add(g, svg('rect', {x: -w / 2, y: -PILL_H / 2, width: w, height: PILL_H, rx: 7.5, ry: 7.5}),
    svg('text', {'text-anchor': 'middle', y: 3.5}, text));
  g.__w = w;
  return g;
}

function legendGlyph(prefix, kind) {
  var svg = Cart.dom.svg;
  var line = markEdge(svg('line', {x1: 3, y1: 7, x2: 30, y2: 7, 'class': 'sem-edge rk-' + kind}), prefix, kind);
  return svg('svg', {width: 34, height: 14, viewBox: '0 0 34 14', 'class': 'sem-glyph', 'aria-hidden': 'true'}, line);
}

var pickerSeq = 0;

function entityPicker(m, opts) {
  opts = opts || {};
  var h = Cart.dom.h;
  var id = 'sem-dl-' + (++pickerSeq);
  var list = h('datalist', {id: id});
  var curModel = m;
  function populate(nm) {
    curModel = nm || curModel;
    Cart.dom.clear(list);
    var ents = [];
    curModel.entities.forEach(function (e) { if (!e.is_stub && !(opts.exclude && opts.exclude(e))) ents.push(e); });
    ents.sort(function (a, b) {
      var la = (a.canonical_name || a.slug).toLowerCase(), lb = (b.canonical_name || b.slug).toLowerCase();
      return la < lb ? -1 : la > lb ? 1 : 0;
    });
    ents.slice(0, opts.max || 5000).forEach(function (e) {
      Cart.dom.add(list, h('option', {value: e.qid, label: (e.canonical_name || e.slug) + ' · ' + (e.meta_kind || e.type || '')}));
    });
  }
  populate(m);
  var input = h('input', {type: 'search', list: id, size: opts.size || 24, placeholder: opts.placeholder || 'entity…',
    'aria-label': opts.label || 'Entity', value: opts.value || ''});
  return {el: h('span', {'class': 'sem-picker'}, input, list), input: input, list: list,
    refresh: populate,
    resolve: function () { return L.resolveQid(curModel, input.value); },
    set: function (q) { input.value = q || ''; }};
}

Cart.defineType('semantic-edge', {describe: function (e) {
  var m = Cart.state && Cart.state.model;
  var lab = function (q) { return m ? m.label(q) : String(q); };
  return lab(e.from) + ' —' + e.label + '→ ' + lab(e.to);
}});

Cart.translator({name: 'Inspect relator', from: 'semantic-edge', priority: 3,
  test: function (e) { return !!e.relator; }, doc: 'Open the reified :relation entity in the Inspector',
  run: function (e, ctx) { ctx.navigate('inspector', e.relator, 'entity'); }});
Cart.translator({name: 'Inspect fact', from: 'semantic-edge', priority: 2,
  test: function (e) { return !!e.fact; },
  run: function (e, ctx) { ctx.navigate('inspector', e.fact.subject, 'entity'); }});
Cart.translator({name: 'Center source in Compass', from: 'semantic-edge', priority: 1, view: 'compass',
  run: function (e, ctx) { ctx.navigate('compass', e.from, 'entity'); }});
Cart.translator({name: 'Center target in Compass', from: 'semantic-edge', priority: 1, view: 'compass',
  run: function (e, ctx) { ctx.navigate('compass', e.to, 'entity'); }});
Cart.translator({name: 'Show raw JSON', from: 'semantic-edge', priority: -10,
  run: function (e) {
    var plain = {};
    Object.keys(e).forEach(function (k) { if (k !== 'edge') plain[k] = e[k]; });
    Cart.toast('semantic edge', Cart.dom.h('pre', null, Cart.dom.pretty(plain)), '', true);
  }});

L.relations = {
  KINDS: KINDS, KIND_META: KIND_META, KIND_RANK: KIND_RANK, PRED_KIND: PRED_KIND,
  humanize: humanize, flipCard: flipCard, flipCardinality: flipCard, withCard: withCard, predicateKind: predicateKind, predicateVerbs: predicateVerbs,
  classifyRelator: classifyRelator, relatorEdge: relatorEdge, factEdge: factEdge, alignmentEdge: alignmentEdge,
  index: index, project: project, incident: incident, hop: hop, findPaths: findPaths, pairKey: pairKey,
  outerOf: outerOf, innerOf: innerOf, edgeMarkers: edgeMarkers, markEdge: markEdge, pill: pill, pillWidth: pillWidth,
  clip: clip, legendGlyph: legendGlyph, PILL_H: PILL_H, entityPicker: entityPicker
};
L.edgeMarkers = edgeMarkers;
