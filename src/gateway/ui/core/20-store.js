'use strict';
var A = Cart.api;

// Mirrors +pillar-facets+ and facet-satisfied-p in src/catalog/pillars.lisp.
var PILLAR_FACETS = {
  concept: [['supertype', 'root'], ['identity-basis'], ['lifetime-owner'], ['structural-relations'], ['state-facets']],
  relation: [['domain'], ['range'], ['cardinality'], ['mutability'], ['inverse-slug']],
  invariant: [['applies-to'], ['invariant-family'], ['statement']],
  operation: [['typed-inputs'], ['mutates'], ['preserves-invariants'], ['failure-or-edge-cases']]
};
var PILLARS = ['concept', 'relation', 'invariant', 'operation'];
var TAXONOMY_PARENT_PREDS = {supertype: 1, 'is-a': 1};
var LIVE = {'active': 1, 'disputed': 1, 'human-verified': 1};

function isLive(fact) { return !!(fact && LIVE[fact.status]); }
function isAbsent(obj) { return !!(obj && obj.absent === true); }
function isAbsentFact(fact) { return !!(fact && isAbsent(fact.object)); }
function objectQid(fact) {
  if (isAbsentFact(fact)) return null;
  return fact && fact.object && typeof fact.object.entity === 'string' ? fact.object.entity : null;
}
function factValue(fact) {
  if (isAbsentFact(fact)) return undefined;
  var q = objectQid(fact);
  return q !== null ? q : (fact && fact.object ? fact.object.literal : undefined);
}
function push(map, key, value) {
  var list = map.get(key);
  if (!list) map.set(key, list = []);
  list.push(value);
}
function byId(a, b) { return a.id < b.id ? -1 : a.id > b.id ? 1 : 0; }

function Model(snap, info) {
  var m = this;
  var R = snap.records;
  m.cluster = snap.cluster;
  m.info = info || {};
  m.id = snap.cluster.id;
  m.version = snap.cluster.version;
  m.layer = m.info.layer_kind || 'general';
  m.mode = A.MODE_FOR[m.layer] || 'general';
  m.entities = new Map(); m.facts = new Map();
  m.bySubject = new Map(); m.byObject = new Map(); m.byPredicate = new Map();
  m.retractedBySubject = new Map();
  m.justsByFact = new Map(); m.consequents = new Map();
  m.schema = new Map(); m.preds = new Map(); m.predicates = m.preds;
  m.anchors = new Map(); m.anchorsById = new Map(); m.cqs = new Map();
  m.alignments = (R['alignment'] || []).slice();
  m.derivations = (R['derivation'] || []).slice();
  m.profiles = (R['synthesis-profile'] || []).slice();
  m.rules = (R['rule'] || []).slice();
  m.imports = new Map();
  m.findings = []; m.findingsBySubject = new Map(); m.findingsError = null;
  m.findingsLoading = false; m.findingsPromise = null;
  m.justificationsLoaded = !!(R['justification'] && R['justification'].length);
  m.justificationsPromise = null;
  m.memo = {};
  (R['entity'] || []).forEach(function (e) { m.entities.set(e.qid, e); });
  (R['fact'] || []).forEach(function (f) {
    m.facts.set(f.id, f);
    if (isLive(f)) {
      push(m.bySubject, f.subject, f);
      push(m.byPredicate, f.predicate, f);
      var q = objectQid(f);
      if (q) push(m.byObject, q, f);
    } else {
      push(m.retractedBySubject, f.subject, f);
    }
  });
  (R['justification'] || []).forEach(function (j) {
    push(m.justsByFact, j.fact_id, j);
    (j.antecedents || []).forEach(function (a) { push(m.consequents, a, j.fact_id); });
  });
  (R['schema-card'] || []).forEach(function (c) { m.schema.set(c.type, c); });
  (R['predicate-def'] || []).forEach(function (p) { m.preds.set(p.slug, p); });
  (R['source-anchor'] || []).forEach(function (a) { m.anchors.set(a.anchor_key, a); m.anchorsById.set(a.id, a); });
  (R['cq-resolution'] || []).forEach(function (c) { m.cqs.set(c.cq_code, c); });
}

Model.prototype.setFindings = function (findings, error) {
  var m = this;
  m.findings = findings || [];
  m.findingsError = error || null;
  m.findingsBySubject = new Map();
  m.findings.forEach(function (f) { (f.subjects || []).forEach(function (q) { push(m.findingsBySubject, q, f); }); });
};

Model.prototype.mergeJustifications = function (snap) {
  var m = this;
  var R = (snap && snap.records) || {};
  m.justsByFact = new Map();
  m.consequents = new Map();
  (R['justification'] || []).forEach(function (j) {
    push(m.justsByFact, j.fact_id, j);
    (j.antecedents || []).forEach(function (a) { push(m.consequents, a, j.fact_id); });
  });
  m.justificationsLoaded = true;
};

Model.prototype.entity = function (qid) {
  var e = this.entities.get(qid);
  if (e) return e;
  var hash = String(qid).indexOf('#');
  if (hash > 0) {
    var imp = this.imports.get(qid.slice(0, hash));
    if (imp) return imp.entities.get(qid) || null;
  }
  return null;
};

Model.prototype.label = function (qid) {
  var e = this.entity(qid);
  if (e) return e.canonical_name || e.slug;
  return String(qid);
};

Model.prototype.factsAbout = function (qid, predicate) {
  var all = this.bySubject.get(qid) || [];
  return predicate ? all.filter(function (f) { return f.predicate === predicate; }) : all;
};

Model.prototype.firstValue = function (qid, predicate) {
  var facts = this.factsAbout(qid, predicate).filter(function (f) { return !isAbsentFact(f); }).sort(byId);
  return facts.length ? factValue(facts[0]) : undefined;
};

Model.prototype.typeAncestors = function (type) {
  var seen = [];
  var current = type;
  while (current && seen.indexOf(current) < 0) {
    seen.push(current);
    var card = this.schema.get(current);
    current = card ? card.parent_type : null;
  }
  return seen;
};

Model.prototype.expectedPredicates = function (type) {
  var m = this, out = [];
  if (!type) return out;
  m.typeAncestors(type).forEach(function (t) {
    var card = m.schema.get(t);
    ((card && card.expected_predicates) || []).forEach(function (p) { if (out.indexOf(p) < 0) out.push(p); });
  });
  return out.sort();
};

Model.prototype.relations = function () {
  var m = this;
  if (!m.memo.relations) {
    m.memo.relations = [];
    m.entities.forEach(function (e) {
      if (e.meta_kind !== 'relation' || e.is_stub) return;
      m.memo.relations.push({qid: e.qid, domain: m.firstValue(e.qid, 'domain'), range: m.firstValue(e.qid, 'range'),
        cardinality: m.firstValue(e.qid, 'cardinality'), mutability: m.firstValue(e.qid, 'mutability'),
        inverse: m.firstValue(e.qid, 'inverse-slug')});
    });
  }
  return m.memo.relations;
};

Model.prototype.relationsTouching = function (qid) {
  return this.relations().filter(function (r) { return r.domain === qid || r.range === qid; });
};

Model.prototype.pillarFacets = function (metaKind) { return PILLAR_FACETS[metaKind] || []; };

Model.prototype.isTaxonomyRoot = function (qid, predicate) {
  if (!TAXONOMY_PARENT_PREDS[predicate]) return false;
  return (this.byObject.get(qid) || []).some(function (f) { return f.predicate === predicate; });
};

Model.prototype.facetStatus = function (qid) {
  var m = this;
  var e = m.entities.get(qid);
  if (!e) return [];
  var out = [];
  var pillarReported = m.layer === 'source-catalog' && !e.is_stub;
  m.pillarFacets(e.meta_kind).forEach(function (alts) {
    var facts = [], via = null;
    alts.forEach(function (p) {
      var fs = m.factsAbout(qid, p);
      if (fs.length && !via) via = p;
      facts = facts.concat(fs);
    });
    var relations = [];
    if (alts[0] === 'structural-relations') {
      relations = m.relationsTouching(qid);
      if (!via && relations.length) via = 'relation-entity';
    }
    var isRoot = !via && !pillarReported && alts.some(function (p) { return m.isTaxonomyRoot(qid, p); });
    if (isRoot) via = 'taxonomy-root';
    var hasPos = facts.some(function (f) { return !isAbsentFact(f); }) || relations.length > 0;
    var hasAbs = facts.some(isAbsentFact);
    var status = hasPos ? 'asserted' : (hasAbs ? 'verified-none' : (isRoot ? 'taxonomy-root' : 'missing'));
    out.push({facet: alts[0], alternatives: alts, satisfied: !!via, via: via, status: status,
      verifiedNone: !hasPos && hasAbs, taxonomyRoot: isRoot, facts: facts, relations: relations,
      source: 'pillar', reported: pillarReported});
  });
  var pillarPreds = {};
  out.forEach(function (s) { s.alternatives.forEach(function (p) { pillarPreds[p] = 1; }); });
  m.expectedPredicates(e.type).forEach(function (p) {
    var facts = m.factsAbout(qid, p);
    var hasPos = facts.some(function (f) { return !isAbsentFact(f); });
    var hasAbs = facts.some(isAbsentFact);
    var isRoot = !facts.length && m.isTaxonomyRoot(qid, p);
    var satisfied = facts.length > 0 || isRoot;
    var via = facts.length ? p : (isRoot ? 'taxonomy-root' : null);
    var status = hasPos ? 'asserted' : (hasAbs ? 'verified-none' : (isRoot ? 'taxonomy-root' : 'missing'));
    out.push({facet: p, alternatives: [p], satisfied: satisfied, via: via, status: status,
      verifiedNone: !hasPos && hasAbs, taxonomyRoot: isRoot, facts: facts,
      relations: [], source: 'schema', reported: !e.is_stub, duplicatesPillar: !!pillarPreds[p]});
  });
  return out;
};

Model.prototype.missingFacets = function (qid) {
  var status = this.facetStatus(qid);
  return {
    pillar: status.filter(function (s) { return s.source === 'pillar' && s.reported && !s.satisfied; }).map(function (s) { return s.facet; }),
    schema: status.filter(function (s) { return s.source === 'schema' && s.reported && !s.satisfied; }).map(function (s) { return s.facet; })
  };
};

Model.prototype.predicateDef = function (slug) {
  var p = this.preds.get(slug);
  if (p) return p;
  var found = null;
  this.imports.forEach(function (imp) { if (!found) found = imp.preds.get(slug) || null; });
  return found;
};

Model.prototype.inverseMap = function () {
  var m = this;
  if (m.memo.inverseMap) return m.memo.inverseMap;
  var inv = new Map();
  function link(a, b) {
    if (!a || !b) return;
    var list = inv.get(a);
    if (!list) inv.set(a, list = []);
    if (list.indexOf(b) < 0) list.push(b);
  }
  function scan(map) {
    if (!map || !map.forEach) return;
    map.forEach(function (p, slug) {
      if (!p) return;
      var s = p.slug || slug;
      if (!s) return;
      var other = p.inverse || p.inverse_slug || null;
      if (other) { link(s, other); link(other, s); }
      if (p.bidirectional) link(s, s);
    });
  }
  scan(m.preds);
  if (m.predicates && m.predicates !== m.preds) scan(m.predicates);
  m.imports.forEach(function (imp) { if (imp) scan(imp.preds); });
  inv.forEach(function (list) { list.sort(); });
  m.memo.inverseMap = inv;
  return inv;
};

Model.prototype.inversePredicates = function (slug) {
  return this.inverseMap().get(slug) || [];
};

Model.prototype.inferredInverseFacts = function (qid) {
  var m = this;
  var inv = m.inverseMap();
  var incoming = m.byObject.get(qid) || [];
  if (!incoming.length || !inv.size) return [];
  var explicit = new Set();
  (m.bySubject.get(qid) || []).forEach(function (f) {
    if (!isLive(f) || isAbsentFact(f)) return;
    var oq = objectQid(f);
    if (oq) explicit.add(f.predicate + '\0' + oq);
  });
  var seen = new Set();
  var out = [];
  incoming.forEach(function (f) {
    if (!isLive(f) || isAbsentFact(f)) return;
    if (objectQid(f) !== qid) return;
    if (!f.subject || typeof f.subject !== 'string') return;
    var invPreds = inv.get(f.predicate);
    if (!invPreds || !invPreds.length) return;
    invPreds.forEach(function (invPred) {
      if (invPred === f.predicate && f.subject === qid) return;
      var key = invPred + '\0' + f.subject;
      if (explicit.has(key) || seen.has(key)) return;
      seen.add(key);
      out.push({
        predicate: invPred,
        subject: qid,
        target: f.subject,
        object: {entity: f.subject},
        inferred: true,
        sourcePredicate: f.predicate,
        sourceFact: f,
        source_ref: f.source_ref || null
      });
    });
  });
  return out.sort(function (a, b) {
    if (a.predicate !== b.predicate) return a.predicate < b.predicate ? -1 : 1;
    var la = m.label(a.target).toLowerCase(), lb = m.label(b.target).toLowerCase();
    if (la !== lb) return la < lb ? -1 : 1;
    return a.target < b.target ? -1 : a.target > b.target ? 1 : 0;
  });
};

Model.prototype.disputesOf = function (qid) {
  var m = this, out = [];
  var groups = new Map();
  m.factsAbout(qid).forEach(function (f) { push(groups, f.predicate, f); });
  groups.forEach(function (facts, pred) {
    var disputed = facts.some(function (f) { return f.status === 'disputed'; });
    var def = m.predicateDef(pred);
    var distinct = {};
    facts.forEach(function (f) { distinct[JSON.stringify(f.object)] = 1; });
    var contradiction = def && def.cardinality === 'single' && Object.keys(distinct).length > 1;
    var hasAbsent = facts.some(isAbsentFact);
    var hasPositive = facts.some(function (f) { return !isAbsentFact(f); });
    if (disputed || contradiction || (hasAbsent && hasPositive)) out.push({predicate: pred, facts: facts});
  });
  return out;
};

Model.prototype.anchorsOfFact = function (fact) {
  var m = this, out = [];
  (fact.anchor_ids || []).forEach(function (id) { var a = m.anchorsById.get(id); if (a) out.push(a); });
  return out;
};

Model.prototype.anchorsOfEntity = function (qid) {
  var m = this, out = [], seen = {};
  function addA(a) { if (a && !seen[a.anchor_key]) { seen[a.anchor_key] = 1; out.push(a); } }
  m.factsAbout(qid, 'anchored-in').forEach(function (f) {
    var key = f.object ? f.object.literal : null;
    addA(m.anchors.get(key) || (key ? {anchor_key: key, kind: '?', locator: key, missing: true} : null));
  });
  m.factsAbout(qid).forEach(function (f) { m.anchorsOfFact(f).forEach(addA); });
  return out;
};

Model.prototype.entitiesAnchoredIn = function (anchorKey) {
  return (this.byPredicate.get('anchored-in') || []).filter(function (f) {
    return f.object && f.object.literal === anchorKey;
  }).map(function (f) { return f.subject; });
};

Model.prototype.alignmentsOf = function (qid) {
  return this.alignments.filter(function (a) { return a.left === qid || a.right === qid; });
};

Model.prototype.derivationsOf = function (qid) {
  return this.derivations.filter(function (dv) {
    return ['source_entities', 'target_entities', 'by', 'connects', 'dropped_invariants', 'added_invariants'].some(function (k) {
      return (dv[k] || []).indexOf(qid) >= 0;
    });
  });
};

Model.prototype.sortedEntities = function () {
  var list = [];
  this.entities.forEach(function (e) { list.push(e); });
  return list.sort(function (a, b) { return a.qid < b.qid ? -1 : a.qid > b.qid ? 1 : 0; });
};

function computeTypeCounts(m, opts) {
  opts = opts || {};
  var counts = new Map();
  var total = 0;
  var untyped = 0;
  var includeAncestors = opts.includeAncestors !== false;
  if (opts.includeZeroSchema && m && m.schema) {
    m.schema.forEach(function (_card, t) { if (t) counts.set(t, 0); });
  }
  var iter = opts.items || (m && m.entities) || [];
  if (iter && typeof iter.forEach === 'function') {
    iter.forEach(function (item) {
      var e = item && item.e !== undefined ? item.e : item;
      if (!e) return;
      if (opts.excludeStubs && e.is_stub) return;
      if (opts.meta && e.meta_kind !== opts.meta) return;
      total++;
      if (!e.type) { untyped++; return; }
      var seen = {};
      var lineage = includeAncestors && m && m.typeAncestors ? m.typeAncestors(e.type) : [e.type];
      lineage.forEach(function (t) {
        if (!t || seen[t]) return;
        seen[t] = 1;
        counts.set(t, (counts.get(t) || 0) + 1);
      });
    });
  }
  var list = [];
  counts.forEach(function (count, type) { list.push({type: type, count: count}); });
  var desc = opts.sort === 'desc';
  list.sort(function (a, b) {
    var diff = desc ? (b.count - a.count) : (a.count - b.count);
    return diff || (a.type < b.type ? -1 : a.type > b.type ? 1 : 0);
  });
  if (opts.includeUntyped && untyped > 0) {
    list.push({type: '__untyped__', label: '(untyped)', count: untyped});
  }
  return {total: total, types: list};
}

Model.prototype.typeCounts = function (opts) {
  return computeTypeCounts(this, opts);
};

Model.prototype.anchorKeysFor = function (qids, opts) {
  var m = this, keys = [];
  opts = opts || {};
  (qids || []).forEach(function (q) {
    if (!q) return;
    if (opts.firstMatch && keys.length) return;
    if (opts.ownOnly && !m.entities.has(q)) return;
    m.anchorsOfEntity(q).forEach(function (a) {
      if (!a.missing && keys.indexOf(a.anchor_key) < 0) keys.push(a.anchor_key);
    });
  });
  return keys;
};

Model.prototype.resolveRef = function (text, opts) {
  opts = opts || {};
  var v = String(text || '').trim();
  if (!v) return opts.fallbackRaw ? v : null;
  if (this.entity(v)) return v;
  if (v.indexOf('#') < 0 && this.entity(this.id + '#' + v)) return this.id + '#' + v;
  var lower = v.toLowerCase(), hit = null;
  this.entities.forEach(function (e) {
    if (hit) return;
    if ((e.canonical_name || '').toLowerCase() === lower ||
        e.slug === v ||
        (e.aliases || []).some(function (a) { return String(a).toLowerCase() === lower; })) {
      hit = e.qid;
    }
  });
  if (hit) return hit;
  if (opts.allowUnknownQid && v.indexOf('#') > 0) return v;
  return opts.fallbackRaw ? v : null;
};

var listeners = [];
var cache = new Map();
var clusterList = null;

function clusters(force) {
  if (!clusterList || force) {
    clusterList = A.tool('list_clusters', 'general').then(function (r) { return r.clusters || []; })
      .catch(function (e) { clusterList = null; throw e; });
  }
  return clusterList;
}

function info(id) {
  return clusters().then(function (list) { return list.filter(function (c) { return c.id === id; })[0] || null; });
}

function notify(id, detail) {
  listeners.slice().forEach(function (fn) { try { fn(id || null, detail || null); } catch (e) { setTimeout(function () { throw e; }); } });
}

function findings(id, mode) {
  return A.tool('get_gaps', mode, {cluster: id}).then(function (r) { return r.findings || []; });
}

function startFindings(id, mode, m, isCurrent) {
  m.findingsLoading = true;
  m.findingsPromise = Promise.resolve().then(function () {
    if (!isCurrent()) { m.findingsLoading = false; return m.findings; }
    return findings(id, mode).then(function (f) {
      m.findingsLoading = false;
      m.setFindings(f || [], null);
      if (isCurrent()) notify(id, {kind: 'findings', model: m});
      return m.findings;
    }, function (e) {
      m.findingsLoading = false;
      m.setFindings([], e || null);
      if (isCurrent()) notify(id, {kind: 'findings', model: m, error: e});
      return m.findings;
    });
  });
  return m.findingsPromise;
}

function load(id, depth, isCurrent) {
  return info(id).then(function (inf) {
    if (!inf) throw new Error('Unknown cluster ' + id);
    var mode = A.MODE_FOR[inf.layer_kind] || 'general';
    return A.exportJsonl(id).then(function (snap) {
      var m = new Model(snap, inf);
      var imports = (m.cluster.imports || inf.imports || []);
      var ready = (!imports.length || depth > 0) ? Promise.resolve(m)
        : imports.reduce(function (p, imp) {
          return p.then(function () {
            return cluster(imp, depth + 1).then(function (im) { m.imports.set(imp, im); }, function () { return null; });
          });
        }, Promise.resolve()).then(function () { return m; });
      return ready.then(function () {
        delete m.memo.inverseMap;
        if (depth === 0) startFindings(id, mode, m, isCurrent);
        return m;
      });
    });
  });
}

function cluster(id, depth) {
  if (!id) return Promise.reject(new Error('No cluster selected.'));
  var hit = cache.get(id);
  if (hit) return hit;
  var p = null;
  var isCurrent = function () { return cache.get(id) === p; };
  p = load(id, depth || 0, isCurrent);
  p.then(function (v) { p.settled = true; p.value = v; }, function () { if (cache.get(id) === p) cache.delete(id); });
  cache.set(id, p);
  return p;
}

function loadJustifications(id) {
  return cluster(id, 0).then(function (m) {
    if (m.justificationsLoaded) return m;
    if (!m.justificationsPromise) {
      m.justificationsPromise = A.exportFullJsonl(id).then(function (snap) {
        m.mergeJustifications(snap);
        return m;
      }, function (e) {
        m.justificationsPromise = null;
        throw e;
      });
    }
    return m.justificationsPromise;
  });
}

function peek(id) {
  var hit = cache.get(id);
  return hit && hit.settled ? hit.value : null;
}

function invalidate(id) {
  if (id) cache.delete(id);
  else cache.clear();
  cache.forEach(function (p, key) {
    var v = p.settled ? p.value : null;
    if (v && id && v.imports.has(id)) cache.delete(key);
  });
  clusterList = null;
  notify(id || null, {kind: 'invalidate'});
}

function subscribe(fn) {
  listeners.push(fn);
  return function () { listeners = listeners.filter(function (x) { return x !== fn; }); };
}

Cart.store = {
  clusters: clusters, info: info, cluster: function (id) { return cluster(id, 0); },
  findings: function (id) {
    return cluster(id, 0).then(function (m) {
      return (m.findingsPromise || Promise.resolve()).then(function () { return m.findings; });
    });
  },
  loadJustifications: loadJustifications,
  peek: peek, invalidate: invalidate, subscribe: subscribe,
  Model: Model, typeCounts: computeTypeCounts, PILLAR_FACETS: PILLAR_FACETS, PILLARS: PILLARS, TAXONOMY_PARENT_PREDS: TAXONOMY_PARENT_PREDS,
  isLive: isLive, isAbsent: isAbsent, isAbsentFact: isAbsentFact, objectQid: objectQid, factValue: factValue
};
