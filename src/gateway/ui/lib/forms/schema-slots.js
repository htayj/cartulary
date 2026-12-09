'use strict';
var S = Cart.store;
var F = Cart.forms = Cart.forms || {};
Cart.lib = Cart.lib || {};
Cart.lib.forms = F;

// Mirrors +pillar-predicates+ in src/catalog/pillars.lisp: used when a cluster has no predicate-def yet.
var PILLAR_PREDICATES = {
  'supertype': ['single', 'entity', 'The concept this one specializes.'],
  'root': ['single', 'literal', 'True for a concept with no supertype.'],
  'identity-basis': ['single', 'literal', 'What makes two instances the same instance.'],
  'lifetime-owner': ['single', 'literal', 'What creates and destroys instances.'],
  'structural-relations': ['multi', 'entity', 'Concepts this one contains or references.'],
  'state-facets': ['multi', 'literal', 'Mutable state an instance carries.'],
  'domain': ['single', 'entity', 'Concept a relation starts from.'],
  'range': ['single', 'entity', 'Concept a relation points to.'],
  'cardinality': ['single', 'literal', 'One of 1:1, 1:N, N:1, M:N.'],
  'mutability': ['single', 'literal', 'Whether and how the relation changes after creation.'],
  'inverse-slug': ['single', 'literal', 'Slug of the inverse relation.'],
  'applies-to': ['multi', 'entity', 'Concepts an invariant constrains.'],
  'invariant-family': ['single', 'literal', 'Controlled invariant family tag.'],
  'statement': ['single', 'literal', 'The law, stated precisely.'],
  'typed-inputs': ['multi', 'entity', 'Concepts an operation takes.'],
  'mutates': ['multi', 'entity', 'Concepts an operation changes.'],
  'preserves-invariants': ['multi', 'entity', 'Invariants an operation keeps.'],
  'failure-or-edge-cases': ['multi', 'literal', 'How the operation fails or degrades.'],
  'anchored-in': ['multi', 'literal', 'Source anchor key an entity was cataloged from.']
};
var LITERAL_CHOICES = {
  'cardinality': ['1:1', '1:N', 'N:1', 'M:N'],
  'invariant-family': ['cardinality-sharing', 'exclusivity', 'topology', 'geometry-authority', 'focus-vs-control',
    'lifetime-decoupling', 'dispatch-order']
};
var META_KINDS = ['concept', 'relation', 'invariant', 'operation', 'lifecycle-state', 'scenario', 'component', 'general'];
var PILLAR_KINDS = ['concept', 'relation', 'invariant', 'operation'];
var HIDDEN_PREDICATES = {'anchored-in': 1};

function inferKind(m, slug) {
  var facts = (m ? (m.byPredicate.get(slug) || []) : []).filter(function (f) { return !S.isAbsentFact(f); });
  if (!facts.length) return 'literal';
  var ents = facts.filter(function (f) { return !!S.objectQid(f); }).length;
  return ents * 2 >= facts.length ? 'entity' : 'literal';
}

function predicateInfo(m, slug) {
  var def = m && slug ? m.predicateDef(slug) : null;
  if (def) {
    var allowed = Array.isArray(def.allowed_values) && def.allowed_values.length ? def.allowed_values.slice() : null;
    var domainTypes = Array.isArray(def.domain_types) && def.domain_types.length ? def.domain_types.slice() : null;
    var rangeTypes = Array.isArray(def.range_types) && def.range_types.length ? def.range_types.slice() : null;
    var hasDefault = def.default_value !== undefined && def.default_value !== null;
    return {
      slug: slug,
      cardinality: def.cardinality || 'multi',
      valueKind: def.value_kind || 'entity',
      inverse: def.inverse || null,
      description: def.description || '',
      defined: true,
      choices: allowed || LITERAL_CHOICES[slug] || null,
      allowedValues: allowed,
      literalDatatype: def.literal_datatype || null,
      domainTypes: domainTypes,
      rangeTypes: rangeTypes,
      unique: !!def.unique,
      readOnly: !!def.read_only,
      defaultValue: hasDefault ? def.default_value : undefined
    };
  }
  var p = PILLAR_PREDICATES[slug];
  if (p) {
    return {
      slug: slug, cardinality: p[0], valueKind: p[1], inverse: null, description: p[2],
      defined: false, pillar: true, choices: LITERAL_CHOICES[slug] || null,
      allowedValues: null, literalDatatype: null, domainTypes: null, rangeTypes: null,
      unique: false, readOnly: false, defaultValue: undefined
    };
  }
  return {
    slug: slug, cardinality: 'multi', valueKind: inferKind(m, slug), inverse: null, description: '',
    defined: false, choices: null,
    allowedValues: null, literalDatatype: null, domainTypes: null, rangeTypes: null,
    unique: false, readOnly: false, defaultValue: undefined
  };
}

function objectKey(obj) {
  if (!obj) return '';
  if (S.isAbsent(obj)) return 'a:true';
  if (typeof obj.entity === 'string') return 'e:' + obj.entity;
  return 'l:' + JSON.stringify(obj.literal);
}

function sameObject(a, b) { return objectKey(a) === objectKey(b); }

function effectiveFacts(m, cluster, qid, predicate) {
  var retracting = Cart.cmd.pendingRetractions(cluster);
  var out = [];
  var own = m.entities.has(qid);
  var src = own ? m : (m.imports.get(String(qid).split('#')[0]) || m);
  src.factsAbout(qid, predicate).forEach(function (f) {
    out.push({fact: f, key: objectKey(f.object), pending: false, retracting: retracting.has(f.id)});
  });
  if (own) {
    Cart.cmd.pendingFacts(cluster, qid).forEach(function (f) {
      if (predicate && f.predicate !== predicate) return;
      out.push({fact: f, key: objectKey(f.object), pending: true, retracting: false});
    });
  }
  return out;
}

function byPredicate(entries) {
  var map = {};
  entries.forEach(function (x) { (map[x.fact.predicate] = map[x.fact.predicate] || []).push(x); });
  return map;
}

function makeSlot(m, entries, spec) {
  var alts = spec.alternatives;
  var values = {};
  alts.forEach(function (p) { values[p] = (entries[p] || []).filter(function (x) { return !x.retracting; }); });
  var chosen = spec.chosen;
  if (!chosen) {
    chosen = alts[0];
    alts.forEach(function (p) { if (chosen === alts[0] && values[p].length && !values[alts[0]].length) chosen = p; });
  }
  return {
    facet: spec.facet, alternatives: alts, chosen: chosen, source: spec.source, required: !!spec.required,
    satisfied: spec.satisfied === undefined ? alts.some(function (p) { return values[p].length > 0; }) : spec.satisfied,
    via: spec.via || null, relations: spec.relations || [], values: values,
    info: alts.reduce(function (acc, p) { acc[p] = predicateInfo(m, p); return acc; }, {}),
    duplicatesPillar: !!spec.duplicatesPillar
  };
}

function entitySlots(m, qid, cluster) {
  var entries = byPredicate(effectiveFacts(m, cluster, qid));
  var slots = [];
  var covered = {};
  Object.keys(HIDDEN_PREDICATES).forEach(function (p) { covered[p] = 1; });
  var status = m.entities.has(qid) ? m.facetStatus(qid) : [];
  status.forEach(function (s) {
    if (s.source === 'schema' && s.duplicatesPillar) return;
    s.alternatives.forEach(function (p) { covered[p] = 1; });
    var chosen = s.via && s.via !== 'relation-entity' && s.via !== 'taxonomy-root' ? s.via : null;
    slots.push(makeSlot(m, entries, {facet: s.facet, alternatives: s.alternatives, chosen: chosen, source: s.source,
      required: s.reported, satisfied: s.satisfied, via: s.via, relations: s.relations}));
  });
  Object.keys(entries).sort().forEach(function (p) {
    if (covered[p]) return;
    slots.push(makeSlot(m, entries, {facet: p, alternatives: [p], source: 'other', required: false}));
  });
  return slots;
}

function templateSlots(m, metaKind, type) {
  var slots = [];
  var seen = {};
  (S.PILLAR_FACETS[metaKind] || []).forEach(function (alts) {
    alts.forEach(function (p) { seen[p] = 1; });
    slots.push(makeSlot(m, {}, {facet: alts[0], alternatives: alts, source: 'pillar', required: true, satisfied: false}));
  });
  if (type && m) {
    m.expectedPredicates(type).forEach(function (p) {
      if (seen[p] || HIDDEN_PREDICATES[p]) return;
      seen[p] = 1;
      slots.push(makeSlot(m, {}, {facet: p, alternatives: [p], source: 'schema', required: true, satisfied: false}));
    });
  }
  return slots;
}

function completeness(m, qid) {
  var e = m.entity(qid);
  if (!e || e.is_stub) return {glyph: '○', cls: 'stub', missing: 0, total: 0, satisfied: 0, label: 'stub'};
  var st = m.entities.has(qid) ? m.facetStatus(qid).filter(function (s) { return s.reported && !(s.source === 'schema' && s.duplicatesPillar); }) : [];
  var sat = st.filter(function (s) { return s.satisfied; }).length;
  var total = st.length;
  var missing = total - sat;
  var glyph = missing === 0 ? '●' : sat === 0 ? '○' : '◐';
  var cls = missing === 0 ? 'complete' : sat === 0 ? 'empty' : 'partial';
  return {glyph: glyph, cls: cls, missing: missing, total: total, satisfied: sat,
    label: total ? sat + '/' + total + ' facets' : 'no expected facets'};
}

function draftFrom(m, cluster, qid, predicates) {
  var entries = byPredicate(effectiveFacts(m, cluster, qid));
  var draft = {};
  predicates.forEach(function (p) {
    draft[p] = (entries[p] || []).filter(function (x) { return !x.retracting; }).map(function (x) { return x.fact.object; });
  });
  return draft;
}

function diff(m, cluster, qid, draft) {
  var entries = byPredicate(effectiveFacts(m, cluster, qid));
  var out = {tells: [], untells: [], stuck: []};
  Object.keys(draft).sort().forEach(function (p) {
    var want = draft[p] || [];
    var wantKeys = {};
    want.forEach(function (o) { wantKeys[objectKey(o)] = 1; });
    var current = (entries[p] || []).filter(function (x) { return !x.retracting; });
    var haveKeys = {};
    current.forEach(function (x) {
      haveKeys[x.key] = 1;
      if (wantKeys[x.key]) return;
      if (x.pending || !x.fact.id) out.stuck.push(x);
      else out.untells.push(x.fact);
    });
    var added = {};
    want.forEach(function (o) {
      var k = objectKey(o);
      if (haveKeys[k] || added[k]) return;
      added[k] = 1;
      out.tells.push({subject: qid, predicate: p, object: o});
    });
  });
  return out;
}

function anchorKeysFor(m, subjects) {
  var keys = [];
  if (!m) return keys;
  subjects.forEach(function (q) {
    if (!m.entities.has(q)) return;
    m.anchorsOfEntity(q).forEach(function (a) { if (!a.missing && keys.indexOf(a.anchor_key) < 0) keys.push(a.anchor_key); });
  });
  return keys;
}

function supertypeChain(m, qid) {
  var chain = [qid];
  var cur = qid;
  for (var i = 0; i < 64; i++) {
    var next = m.firstValue(cur, 'supertype');
    if (typeof next !== 'string' || chain.indexOf(next) >= 0) break;
    chain.push(next);
    cur = next;
  }
  return chain;
}

function rootChoice(m, qid) {
  if (m.factsAbout(qid, 'supertype').length) return 'supertype';
  if (m.factsAbout(qid, 'root').length) return 'root';
  return null;
}

function typeTree(m) {
  var types = {};
  m.schema.forEach(function (card, t) { types[t] = card.parent_type || null; });
  m.entities.forEach(function (e) { if (e.type && !(e.type in types)) types[e.type] = null; });
  var children = {};
  Object.keys(types).forEach(function (t) {
    var p = types[t] && types[t] in types && types[t] !== t ? types[t] : '';
    (children[p] = children[p] || []).push(t);
  });
  var out = [];
  var seen = {};
  function walk(parent, depth) {
    (children[parent] || []).sort().forEach(function (t) {
      if (seen[t]) return;
      seen[t] = 1;
      out.push({type: t, depth: depth, card: m.schema.get(t) || null});
      walk(t, depth + 1);
    });
  }
  walk('', 0);
  Object.keys(types).sort().forEach(function (t) { if (!seen[t]) { seen[t] = 1; out.push({type: t, depth: 0, card: m.schema.get(t) || null}); } });
  return out;
}

function entitiesOfType(m, type) {
  var out = [];
  m.entities.forEach(function (e) { if (e.type && m.typeAncestors(e.type).indexOf(type) >= 0) out.push(e.qid); });
  return out;
}

function resolveRef(m, text) {
  var t = String(text || '').trim();
  if (!t || !m) return t;
  if (m.entity(t)) return t;
  if (t.indexOf('#') > 0) return t;
  if (m.entities.has(m.id + '#' + t)) return m.id + '#' + t;
  var lower = t.toLowerCase();
  var hit = null;
  m.entities.forEach(function (e) {
    if (hit) return;
    if ((e.canonical_name || '').toLowerCase() === lower || (e.aliases || []).some(function (a) { return String(a).toLowerCase() === lower; })) hit = e.qid;
  });
  return hit || t;
}

function parseValue(m, kind, text, datatype) {
  var t = String(text === undefined || text === null ? '' : text);
  if (!t.trim()) throw new Error('A value is required.');
  if (kind === 'entity') return {entity: resolveRef(m, t)};
  if (kind === 'json') {
    var v;
    try { v = JSON.parse(t); } catch (e) { throw new Error('Not valid JSON: ' + e.message); }
    if (v === null) throw new Error('null says nothing; leave the value out.');
    return v !== null && typeof v === 'object' ? {literal: v, datatype: 'json'} : Cart.cmd.parseLiteral(String(v));
  }
  return Cart.cmd.parseLiteral(t, datatype || undefined);
}

function defaultObject(m, info) {
  if (!info || info.defaultValue === undefined || info.defaultValue === null) return null;
  if (info.valueKind === 'entity') return {entity: resolveRef(m, String(info.defaultValue))};
  if (info.literalDatatype === 'json') return Cart.cmd.parseLiteral(info.defaultValue, 'json');
  return Cart.cmd.parseLiteral(String(info.defaultValue), info.literalDatatype || undefined);
}

function valueText(obj) {
  if (!obj) return '';
  if (S.isAbsent(obj)) return 'none (verified)';
  if (typeof obj.entity === 'string') return obj.entity;
  var v = obj.literal;
  return v !== null && typeof v === 'object' ? JSON.stringify(v) : String(v);
}

function kindOf(obj) {
  if (!obj) return 'literal';
  if (S.isAbsent(obj)) return 'absent';
  if (typeof obj.entity === 'string') return 'entity';
  return obj.literal !== null && typeof obj.literal === 'object' ? 'json' : 'literal';
}

function slugify(text) {
  return String(text || '').toLowerCase().replace(/[^a-z0-9*+=!?_.-]+/g, '-').replace(/^-+|-+$/g, '').slice(0, 128);
}

function canTell(m) { return !!m && m.mode !== 'synthesize'; }

F.slots = {
  PILLAR_PREDICATES: PILLAR_PREDICATES, LITERAL_CHOICES: LITERAL_CHOICES, META_KINDS: META_KINDS, PILLAR_KINDS: PILLAR_KINDS,
  predicateInfo: predicateInfo, inferKind: inferKind, objectKey: objectKey, sameObject: sameObject,
  effectiveFacts: effectiveFacts, entitySlots: entitySlots, templateSlots: templateSlots, completeness: completeness,
  draftFrom: draftFrom, diff: diff, anchorKeysFor: anchorKeysFor, supertypeChain: supertypeChain, rootChoice: rootChoice,
  typeTree: typeTree, entitiesOfType: entitiesOfType, resolveRef: resolveRef, parseValue: parseValue, defaultObject: defaultObject, valueText: valueText,
  kindOf: kindOf, slugify: slugify, canTell: canTell
};
