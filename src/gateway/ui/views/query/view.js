'use strict';
var d = Cart.dom, h = d.h, P = Cart.present, S = Cart.store;

var VIEW = 'query';
var PAGE_SIZE = 200;
var GRAPH_SUBSET_CAP = 300;

var OPERATORS = [
  {id: 'eq', label: 'equals', unary: false},
  {id: 'neq', label: 'not equals', unary: false},
  {id: 'contains', label: 'contains', unary: false},
  {id: 'gte', label: '>=', unary: false},
  {id: 'lte', label: '<=', unary: false},
  {id: 'present', label: 'is present', unary: true},
  {id: 'absent', label: 'is absent (verified none)', unary: true},
  {id: 'missing', label: 'is missing (unchecked)', unary: true}
];

var OP_MAP = {};
OPERATORS.forEach(function (o) { OP_MAP[o.id] = o; });
var OP_ALIASES = {'=': 'eq', '==': 'eq', 'equals': 'eq', '!=': 'neq', 'not-equals': 'neq', '>=': 'gte', '<=': 'lte'};

function normalizeOp(op) {
  var key = OP_ALIASES[op] || op || 'eq';
  return OP_MAP[key] ? key : 'eq';
}

function isUnaryOp(op) {
  var spec = OP_MAP[normalizeOp(op)];
  return !!(spec && spec.unary);
}

function slugFromQid(qid) {
  var s = String(qid || '');
  var i = s.indexOf('#');
  return i >= 0 ? s.slice(i + 1) : s;
}

function toNumber(v) {
  if (typeof v === 'number') return isFinite(v) ? v : null;
  if (typeof v === 'string') {
    var s = v.trim();
    if (!s || !/^[+-]?(?:\d+\.?\d*|\.\d+)(?:[eE][+-]?\d+)?$/.test(s)) return null;
    var n = Number(s);
    return isFinite(n) ? n : null;
  }
  return null;
}

function boolVal(v) {
  if (Cart.attrs && Cart.attrs.boolValue) return Cart.attrs.boolValue(v);
  if (typeof v === 'boolean') return v;
  if (typeof v === 'string') {
    var s = v.trim().toLowerCase();
    if (s === 'true') return true;
    if (s === 'false') return false;
  }
  return null;
}

function formatScalar(v) {
  if (Cart.attrs && Cart.attrs.formatScalar) return Cart.attrs.formatScalar(v);
  if (v === null || v === undefined) return '';
  return typeof v === 'string' ? v : String(v);
}

function buildInverseMap(m) {
  if (m && typeof m.inverseMap === 'function') return m.inverseMap();
  var inv = new Map();
  function link(a, b) {
    if (!a || !b) return;
    var list = inv.get(a);
    if (!list) inv.set(a, list = []);
    if (list.indexOf(b) < 0) list.push(b);
  }
  function scanPreds(map) {
    if (!map || !map.forEach) return;
    map.forEach(function (p, slug) {
      var s = (p && p.slug) || slug;
      var other = p && (p.inverse || p.inverse_slug);
      if (s && other) { link(s, other); link(other, s); }
      if (s && p && p.bidirectional) link(s, s);
    });
  }
  if (m) {
    scanPreds(m.preds);
    if (m.predicates && m.predicates !== m.preds) scanPreds(m.predicates);
    if (m.imports && m.imports.forEach) {
      m.imports.forEach(function (imp) { if (imp) scanPreds(imp.preds); });
    }
  }
  return inv;
}

function entityMatchesType(m, e, type) {
  if (!type) return true;
  if (type === '__untyped__') return !e.type;
  if (!e.type) return false;
  if (e.type === type) return true;
  return m.typeAncestors ? m.typeAncestors(e.type).indexOf(type) >= 0 : false;
}

function typeCounts(m, opts) {
  opts = opts || {};
  var counts = new Map();
  var total = 0;
  var untyped = 0;
  if (m && m.schema) {
    m.schema.forEach(function (_card, t) { if (t) counts.set(t, 0); });
  }
  if (m && m.entities) {
    m.entities.forEach(function (e) {
      if (opts.excludeStubs && e.is_stub) return;
      total++;
      if (!e.type) { untyped++; return; }
      var seen = {};
      var lineage = m.typeAncestors ? m.typeAncestors(e.type) : [e.type];
      lineage.forEach(function (t) {
        if (!t || seen[t]) return;
        seen[t] = 1;
        counts.set(t, (counts.get(t) || 0) + 1);
      });
    });
  }
  var list = [];
  counts.forEach(function (count, type) { list.push({type: type, count: count}); });
  list.sort(function (a, b) {
    return (b.count - a.count) || (a.type < b.type ? -1 : a.type > b.type ? 1 : 0);
  });
  if (untyped > 0) list.push({type: '__untyped__', label: '(untyped)', count: untyped});
  return {total: total, types: list};
}

function resolvePredicateValues(m, qid, predicate, invMap) {
  var direct = m.factsAbout(qid, predicate) || [];
  var values = [];
  var absentFacts = [];
  var seenQids = {};
  direct.forEach(function (f) {
    if (S.isAbsentFact(f)) {
      absentFacts.push(f);
      return;
    }
    var q = S.objectQid(f);
    if (q) {
      if (!seenQids[q]) {
        seenQids[q] = 1;
        var te = m.entity(q);
        values.push({
          kind: 'entity', qid: q, slug: te ? te.slug : slugFromQid(q),
          label: m.label(q), aliases: (te && te.aliases) || [], fact: f, viaInverse: null
        });
      }
    } else {
      values.push({
        kind: 'literal', value: f.object ? f.object.literal : undefined,
        fact: f, viaInverse: null
      });
    }
  });
  var invPreds = invMap ? invMap.get(predicate) : null;
  if (invPreds && invPreds.length) {
    var incoming = m.byObject.get(qid) || [];
    incoming.forEach(function (f) {
      if (S.isAbsentFact(f) || invPreds.indexOf(f.predicate) < 0) return;
      var q = f.subject;
      if (q && !seenQids[q]) {
        seenQids[q] = 1;
        var se = m.entity(q);
        values.push({
          kind: 'entity', qid: q, slug: se ? se.slug : slugFromQid(q),
          label: m.label(q), aliases: (se && se.aliases) || [], fact: f, viaInverse: f.predicate
        });
      }
    });
  }
  return {
    values: values,
    absentFacts: absentFacts,
    hasPositive: values.length > 0,
    isVerifiedAbsent: values.length === 0 && absentFacts.length > 0,
    isMissing: values.length === 0 && absentFacts.length === 0
  };
}

function availablePredicates(m, type, invMap, opts) {
  opts = opts || {};
  var inv = invMap || buildInverseMap(m);
  var counts = new Map();
  var directSeen = new Set();
  var inc = function (p, isDirect) {
    if (!p) return;
    counts.set(p, (counts.get(p) || 0) + 1);
    if (isDirect) directSeen.add(p);
  };
  m.entities.forEach(function (e) {
    if (opts.excludeStubs && e.is_stub) return;
    if (!entityMatchesType(m, e, type)) return;
    var seenOnEntity = {};
    (m.factsAbout(e.qid) || []).forEach(function (f) {
      if (!seenOnEntity[f.predicate]) {
        seenOnEntity[f.predicate] = 1;
        inc(f.predicate, true);
      }
    });
    (m.byObject.get(e.qid) || []).forEach(function (f) {
      if (S.isAbsentFact(f)) return;
      var invs = inv.get(f.predicate);
      if (!invs) return;
      invs.forEach(function (ip) {
        if (!seenOnEntity[ip]) {
          seenOnEntity[ip] = 1;
          inc(ip, false);
        }
      });
    });
  });
  if (type && type !== '__untyped__') {
    (m.expectedPredicates(type) || []).forEach(function (p) { if (!counts.has(p)) counts.set(p, 0); });
  } else {
    if (m.schema) {
      m.schema.forEach(function (card) {
        ((card && card.expected_predicates) || []).forEach(function (p) { if (!counts.has(p)) counts.set(p, 0); });
      });
    }
    if (m.preds) {
      m.preds.forEach(function (p, slug) {
        var s = (p && p.slug) || slug;
        if (s && !counts.has(s)) counts.set(s, 0);
        var o = p && (p.inverse || p.inverse_slug);
        if (o && !counts.has(o)) counts.set(o, 0);
      });
    }
  }
  var out = [];
  counts.forEach(function (count, predicate) {
    out.push({predicate: predicate, count: count, viaInverseOnly: count > 0 && !directSeen.has(predicate)});
  });
  return out.sort(function (a, b) {
    return a.predicate < b.predicate ? -1 : a.predicate > b.predicate ? 1 : 0;
  });
}

function valueSuggestions(m, type, predicate, invMap, limit, opts) {
  if (!predicate) return [];
  opts = opts || {};
  limit = limit || 200;
  var inv = invMap || buildInverseMap(m);
  var bucket = new Map();
  function bump(key, value, label, kind) {
    var cur = bucket.get(key);
    if (!cur) bucket.set(key, cur = {value: value, label: label, kind: kind, count: 0});
    cur.count++;
  }
  m.entities.forEach(function (e) {
    if (opts.excludeStubs && e.is_stub) return;
    if (!entityMatchesType(m, e, type)) return;
    var res = resolvePredicateValues(m, e.qid, predicate, inv);
    res.values.forEach(function (v) {
      if (v.kind === 'entity') {
        var sameCluster = v.qid.indexOf(m.id + '#') === 0;
        var val = sameCluster ? v.slug : v.qid;
        var lbl = v.label && v.label.toLowerCase() !== val.toLowerCase() ? v.label + ' (' + val + ')' : val;
        bump('e:' + v.qid, val, lbl, 'entity');
      } else {
        var bv = boolVal(v.value);
        if (bv !== null) {
          var bs = bv ? 'true' : 'false';
          bump('b:' + bs, bs, bs, 'bool');
        } else {
          var sv = formatScalar(v.value);
          if (sv && sv.length <= 100) bump('l:' + sv.toLowerCase(), sv, sv, 'literal');
        }
      }
    });
  });
  var list = [];
  bucket.forEach(function (item) { list.push(item); });
  list.sort(function (a, b) {
    return (b.count - a.count) || (a.value < b.value ? -1 : a.value > b.value ? 1 : 0);
  });
  return list.slice(0, limit);
}

function valueEquals(item, targetRaw) {
  var targetStr = String(targetRaw).trim();
  var targetLow = targetStr.toLowerCase();
  if (item.kind === 'entity') {
    if (item.qid.toLowerCase() === targetLow) return true;
    if (item.slug && item.slug.toLowerCase() === targetLow) return true;
    if (item.label && item.label.toLowerCase() === targetLow) return true;
    if (item.aliases && item.aliases.some(function (a) { return String(a).toLowerCase() === targetLow; })) return true;
    return false;
  }
  var tb = boolVal(targetRaw);
  var vb = boolVal(item.value);
  if (tb !== null && vb !== null) return tb === vb;
  var tn = toNumber(targetRaw);
  var vn = toNumber(item.value);
  if (tn !== null && vn !== null) return vn === tn;
  return formatScalar(item.value).trim().toLowerCase() === targetLow;
}

function valueContains(item, targetRaw) {
  var needle = String(targetRaw).trim().toLowerCase();
  if (!needle) return true;
  if (item.kind === 'entity') {
    if (item.label && item.label.toLowerCase().indexOf(needle) >= 0) return true;
    if (item.slug && item.slug.toLowerCase().indexOf(needle) >= 0) return true;
    if (item.qid && item.qid.toLowerCase().indexOf(needle) >= 0) return true;
    if (item.aliases && item.aliases.some(function (a) { return String(a).toLowerCase().indexOf(needle) >= 0; })) return true;
    return false;
  }
  return formatScalar(item.value).toLowerCase().indexOf(needle) >= 0;
}

function valueCompare(item, targetRaw, op) {
  if (item.kind !== 'literal') return false;
  var tn = toNumber(targetRaw);
  if (tn !== null) {
    var vn = toNumber(item.value);
    if (vn === null) return false;
    return op === 'gte' ? vn >= tn : vn <= tn;
  }
  var vs = formatScalar(item.value).trim().toLowerCase();
  var ts = String(targetRaw).trim().toLowerCase();
  return op === 'gte' ? vs >= ts : vs <= ts;
}

function isClauseActive(clause) {
  if (!clause || !clause.predicate) return false;
  var op = normalizeOp(clause.op);
  if (isUnaryOp(op)) return true;
  return clause.value !== null && clause.value !== undefined && String(clause.value).trim() !== '';
}

function matchClause(resolved, clause) {
  var op = normalizeOp(clause.op);
  if (op === 'present') return resolved.hasPositive;
  if (op === 'absent') return resolved.isVerifiedAbsent;
  if (op === 'missing') return resolved.isMissing;
  var vals = resolved.values;
  if (op === 'eq') return vals.some(function (v) { return valueEquals(v, clause.value); });
  if (op === 'neq') return !vals.some(function (v) { return valueEquals(v, clause.value); });
  if (op === 'contains') return vals.some(function (v) { return valueContains(v, clause.value); });
  if (op === 'gte' || op === 'lte') return vals.some(function (v) { return valueCompare(v, clause.value, op); });
  return true;
}

function matchesSearch(e, tokens) {
  if (!tokens.length) return true;
  var hay = [e.canonical_name || '', e.slug || '', e.qid || '', e.summary || '']
    .concat(e.aliases || []).join(' ').toLowerCase();
  for (var i = 0; i < tokens.length; i++) {
    if (hay.indexOf(tokens[i]) < 0) return false;
  }
  return true;
}

function sortKeyForPred(resolved, dir) {
  if (!resolved || !resolved.hasPositive) return {empty: true};
  var nums = [], bools = [], strs = [];
  resolved.values.forEach(function (v) {
    if (v.kind === 'entity') {
      strs.push((v.label || v.slug || v.qid).toLowerCase());
      return;
    }
    var n = toNumber(v.value);
    if (n !== null) { nums.push(n); return; }
    var b = boolVal(v.value);
    if (b !== null) { bools.push(b ? 1 : 0); return; }
    strs.push(formatScalar(v.value).toLowerCase());
  });
  if (nums.length) {
    nums.sort(function (a, b) { return a - b; });
    return {empty: false, kind: 0, val: dir === 'desc' ? nums[nums.length - 1] : nums[0]};
  }
  if (bools.length) {
    bools.sort(function (a, b) { return a - b; });
    return {empty: false, kind: 1, val: dir === 'desc' ? bools[bools.length - 1] : bools[0]};
  }
  strs.sort();
  return {empty: false, kind: 2, val: dir === 'desc' ? strs[strs.length - 1] : strs[0]};
}

function compareRows(a, b, sort) {
  var nameCmp = function () {
    var na = a.nameLower, nb = b.nameLower;
    if (na !== nb) return na < nb ? -1 : 1;
    return a.qid < b.qid ? -1 : a.qid > b.qid ? 1 : 0;
  };
  if (!sort || sort === 'name:asc') return nameCmp();
  if (sort === 'name:desc') return -nameCmp();
  var m = /^pred:(.+):(asc|desc)$/.exec(sort);
  if (m) {
    var pred = m[1], dir = m[2];
    var ka = sortKeyForPred(a.valuesByPred[pred], dir);
    var kb = sortKeyForPred(b.valuesByPred[pred], dir);
    if (ka.empty && kb.empty) return nameCmp();
    if (ka.empty) return 1;
    if (kb.empty) return -1;
    var cmp = 0;
    if (ka.kind !== kb.kind) cmp = ka.kind - kb.kind;
    else if (ka.val < kb.val) cmp = -1;
    else if (ka.val > kb.val) cmp = 1;
    if (cmp !== 0) return dir === 'desc' ? -cmp : cmp;
    return nameCmp();
  }
  return nameCmp();
}

function evaluateQuery(m, spec) {
  spec = spec || {};
  var inv = buildInverseMap(m);
  var type = spec.type || '';
  var excludeStubs = !!spec.excludeStubs;
  var searchTokens = String(spec.search || '').trim().toLowerCase().split(/\s+/).filter(Boolean);
  var activeClauses = (spec.clauses || []).filter(isClauseActive).map(function (c) {
    return {predicate: c.predicate, op: normalizeOp(c.op), value: c.value};
  });
  var activePredicates = [];
  activeClauses.forEach(function (c) {
    if (activePredicates.indexOf(c.predicate) < 0) activePredicates.push(c.predicate);
  });
  var sort = spec.sort || 'name:asc';
  var sortPredMatch = /^pred:(.+):(asc|desc)$/.exec(sort);
  var sortPred = sortPredMatch ? sortPredMatch[1] : null;
  var totalEntities = 0;
  var matches = [];

  m.entities.forEach(function (e) {
    if (excludeStubs && e.is_stub) return;
    totalEntities++;
    if (!entityMatchesType(m, e, type)) return;
    if (!matchesSearch(e, searchTokens)) return;
    var valuesByPred = {};
    for (var i = 0; i < activeClauses.length; i++) {
      var c = activeClauses[i];
      var res = valuesByPred[c.predicate];
      if (!res) res = valuesByPred[c.predicate] = resolvePredicateValues(m, e.qid, c.predicate, inv);
      if (!matchClause(res, c)) return;
    }
    if (sortPred && !valuesByPred[sortPred]) {
      valuesByPred[sortPred] = resolvePredicateValues(m, e.qid, sortPred, inv);
    }
    var name = e.canonical_name || e.slug || e.qid;
    matches.push({
      qid: e.qid,
      entity: e,
      name: name,
      nameLower: name.toLowerCase(),
      type: e.type || '',
      summary: e.summary || '',
      valuesByPred: valuesByPred
    });
  });

  matches.sort(function (a, b) { return compareRows(a, b, sort); });
  var offset = Math.max(0, Number(spec.offset) || 0);
  var limit = spec.limit === undefined ? PAGE_SIZE : Number(spec.limit);
  var rows = limit > 0 ? matches.slice(offset, offset + limit) : matches.slice(offset);
  return {
    matches: matches,
    rows: rows,
    totalMatches: matches.length,
    totalEntities: totalEntities,
    activePredicates: activePredicates,
    offset: offset,
    limit: limit,
    hasMore: offset + rows.length < matches.length
  };
}

function cellPlainText(resolved) {
  if (!resolved) return '';
  if (resolved.isVerifiedAbsent) return 'none (verified)';
  if (!resolved.hasPositive) return '';
  return resolved.values.map(function (v) {
    if (v.kind === 'entity') return v.label || v.slug || v.qid;
    return formatScalar(v.value);
  }).join(', ');
}

function cellJsonValue(resolved) {
  if (!resolved) return null;
  if (resolved.isVerifiedAbsent) return {absent: true};
  if (!resolved.hasPositive) return null;
  var out = resolved.values.map(function (v) {
    return v.kind === 'entity' ? {qid: v.qid, label: v.label} : v.value;
  });
  return out.length === 1 ? out[0] : out;
}

function formatTsv(evalResult) {
  var preds = evalResult.activePredicates || [];
  var clean = function (s) { return String(s === null || s === undefined ? '' : s).replace(/[\t\r\n]+/g, ' ').trim(); };
  var header = ['qid', 'name', 'type'].concat(preds).concat(['summary']).join('\t');
  var lines = [header];
  (evalResult.matches || []).forEach(function (row) {
    var cols = [row.qid, row.name, row.type];
    preds.forEach(function (p) { cols.push(cellPlainText(row.valuesByPred[p])); });
    cols.push(row.summary);
    lines.push(cols.map(clean).join('\t'));
  });
  return lines.join('\n');
}

function formatJson(evalResult) {
  var preds = evalResult.activePredicates || [];
  var items = (evalResult.matches || []).map(function (row) {
    var rec = {qid: row.qid, name: row.name, type: row.type || null};
    preds.forEach(function (p) { rec[p] = cellJsonValue(row.valuesByPred[p]); });
    rec.summary = row.summary || null;
    return rec;
  });
  return JSON.stringify(items, null, 2);
}

function concreteTypeStats(m) {
  var directNonStub = new Map();
  var directAll = new Map();
  if (m && m.entities) {
    m.entities.forEach(function (e) {
      if (!e || !e.type) return;
      directAll.set(e.type, (directAll.get(e.type) || 0) + 1);
      if (!e.is_stub) directNonStub.set(e.type, (directNonStub.get(e.type) || 0) + 1);
    });
  }
  var counts = directNonStub.size ? directNonStub : directAll;
  var hasConcreteSubtype = {};
  counts.forEach(function (_c, t) {
    var anc = m.typeAncestors ? m.typeAncestors(t) : [t];
    for (var i = 1; i < anc.length; i++) {
      if (counts.has(anc[i])) hasConcreteSubtype[anc[i]] = 1;
    }
  });
  var list = [];
  counts.forEach(function (count, type) {
    list.push({type: type, count: count, isLeaf: !hasConcreteSubtype[type]});
  });
  list.sort(function (a, b) {
    if (a.isLeaf !== b.isLeaf) return a.isLeaf ? -1 : 1;
    if ((a.count >= 2) !== (b.count >= 2)) return a.count >= 2 ? -1 : 1;
    if (b.count !== a.count) return b.count - a.count;
    return a.type < b.type ? -1 : a.type > b.type ? 1 : 0;
  });
  return list;
}

function collectTypeCandidates(m, ti, inv) {
  var t = ti.type;
  var boolStats = new Map(), numStats = new Map(), entStats = new Map(), absStats = new Map(), litStats = new Map();
  m.entities.forEach(function (e) {
    if (e.type !== t) return;
    (m.factsAbout(e.qid) || []).forEach(function (f) {
      if (f.predicate === 'anchored-in') return;
      if (S.isAbsentFact(f)) {
        absStats.set(f.predicate, (absStats.get(f.predicate) || 0) + 1);
        return;
      }
      var q = S.objectQid(f);
      if (q) {
        var te = m.entity(q);
        var slug = te ? te.slug : slugFromQid(q);
        var k = f.predicate + '|' + slug;
        var cur = entStats.get(k);
        if (!cur) entStats.set(k, cur = {pred: f.predicate, slug: slug, count: 0, viaInverse: false});
        cur.count++;
        return;
      }
      var lit = f.object ? f.object.literal : undefined;
      var bv = boolVal(lit);
      if (bv !== null) {
        var bk = f.predicate + '|' + (bv ? 'true' : 'false');
        var bcur = boolStats.get(bk);
        if (!bcur) boolStats.set(bk, bcur = {pred: f.predicate, val: bv ? 'true' : 'false', count: 0});
        bcur.count++;
        return;
      }
      var n = toNumber(lit);
      if (n !== null) {
        var list = numStats.get(f.predicate);
        if (!list) numStats.set(f.predicate, list = []);
        list.push(n);
        return;
      }
      var sv = formatScalar(lit).trim();
      if (sv && sv.length <= 40) {
        var lk = f.predicate + '|' + sv.toLowerCase();
        var lcur = litStats.get(lk);
        if (!lcur) litStats.set(lk, lcur = {pred: f.predicate, val: sv, count: 0});
        lcur.count++;
      }
    });
    (m.byObject.get(e.qid) || []).forEach(function (f) {
      if (S.isAbsentFact(f)) return;
      var invs = inv.get(f.predicate);
      if (!invs || !invs.length) return;
      var se = m.entity(f.subject);
      var slug = se ? se.slug : slugFromQid(f.subject);
      var k = invs[0] + '|' + slug;
      var cur = entStats.get(k);
      if (!cur) entStats.set(k, cur = {pred: invs[0], slug: slug, count: 0, viaInverse: true});
      cur.count++;
    });
  });

  var out = {};
  var boolCand = null;
  boolStats.forEach(function (st) {
    if (st.count >= 1 && st.count < ti.count) {
      if (!boolCand || (st.val === 'false' && boolCand.val !== 'false') || (st.val === boolCand.val && st.count > boolCand.count)) {
        boolCand = {
          kind: 'bool', type: t, pred: st.pred,
          label: t + ': ' + st.pred + ' = ' + st.val,
          spec: {type: t, search: '', clauses: [{predicate: st.pred, op: 'eq', value: st.val}], sort: 'name:asc'}
        };
      }
    }
  });
  if (boolCand) out.bool = boolCand;

  var numCand = null;
  numStats.forEach(function (nums, pred) {
    if (nums.length < 3) return;
    nums.sort(function (a, b) { return a - b; });
    if (nums[0] === nums[nums.length - 1]) return;
    var thresh = nums[Math.floor(nums.length * 0.7)];
    if (!numCand || nums.length > numCand.n) {
      numCand = {
        kind: 'num', type: t, pred: pred, n: nums.length,
        label: t + ': ' + pred + ' >= ' + thresh,
        spec: {type: t, search: '', clauses: [{predicate: pred, op: 'gte', value: String(thresh)}], sort: 'pred:' + pred + ':desc'}
      };
    }
  });
  if (numCand) out.num = numCand;

  var entCand = null;
  var minEntCount = ti.count >= 3 ? 2 : 1;
  entStats.forEach(function (st) {
    if (st.count >= minEntCount && st.count < ti.count) {
      var stNonSup = st.pred !== 'supertype';
      var curNonSup = entCand ? entCand.pred !== 'supertype' : false;
      var better = !entCand
        || (st.viaInverse && !entCand.viaInverse)
        || (!!st.viaInverse === !!entCand.viaInverse && stNonSup && !curNonSup)
        || (!!st.viaInverse === !!entCand.viaInverse && stNonSup === curNonSup && st.count > entCand.count);
      if (better) {
        entCand = {
          kind: 'ent', type: t, pred: st.pred, count: st.count, viaInverse: st.viaInverse,
          label: t + ': ' + st.pred + ' = ' + st.slug,
          spec: {type: t, search: '', clauses: [{predicate: st.pred, op: 'eq', value: st.slug}], sort: 'name:asc'}
        };
      }
    }
  });
  if (entCand) out.ent = entCand;

  var absCand = null;
  absStats.forEach(function (count, pred) {
    if (count >= 1 && (!absCand || count > absCand.count)) {
      absCand = {
        kind: 'abs', type: t, pred: pred, count: count,
        label: t + ': ' + pred + ' absent',
        spec: {type: t, search: '', clauses: [{predicate: pred, op: 'absent', value: ''}], sort: 'name:asc'}
      };
    }
  });
  if (absCand) out.abs = absCand;

  var litCand = null;
  litStats.forEach(function (st) {
    if (st.count >= 2 && st.count < ti.count && (!litCand || st.count > litCand.count)) {
      litCand = {
        kind: 'lit', type: t, pred: st.pred, count: st.count,
        label: t + ': ' + st.pred + ' = ' + st.val,
        spec: {type: t, search: '', clauses: [{predicate: st.pred, op: 'eq', value: st.val}], sort: 'name:asc'}
      };
    }
  });
  if (litCand) out.lit = litCand;

  return out;
}

function suggestPresets(m, invMap) {
  var inv = invMap || buildInverseMap(m);
  var concrete = concreteTypeStats(m);
  if (!concrete.length) return [];
  var multiTypes = concrete.filter(function (ti) { return ti.count >= 2; });
  var pool = multiTypes.length ? multiTypes : concrete;
  var perType = pool.map(function (ti) {
    var cands = collectTypeCandidates(m, ti, inv);
    var primaryCount = ['bool', 'num', 'ent', 'abs'].filter(function (k) { return !!cands[k]; }).length;
    return {info: ti, cands: cands, primaryCount: primaryCount};
  }).filter(function (entry) { return Object.keys(entry.cands).length > 0; });

  var presets = [];
  var usedKeys = {};
  var usedTypes = {};
  var usedKinds = {};

  function addPreset(cand) {
    if (!cand || presets.length >= 4) return false;
    var key = cand.kind + ':' + cand.type + ':' + cand.pred;
    if (usedKeys[key]) return false;
    var check = evaluateQuery(m, Object.assign({limit: 1}, cand.spec));
    if (check.totalMatches > 0) {
      usedKeys[key] = 1;
      usedTypes[cand.type] = 1;
      usedKinds[cand.kind] = 1;
      presets.push({label: cand.label + ' (' + check.totalMatches + ')', spec: cand.spec, type: cand.type, kind: cand.kind});
      return true;
    }
    return false;
  }

  // Pass 1: diversify across DISTINCT concrete types AND distinct primary kinds (rarest kind first)
  var primaryKinds = ['bool', 'num', 'ent', 'abs'].slice().sort(function (ka, kb) {
    var ca = perType.filter(function (e) { return !!e.cands[ka]; }).length;
    var cb = perType.filter(function (e) { return !!e.cands[kb]; }).length;
    return ca - cb;
  });
  primaryKinds.forEach(function (k) {
    if (presets.length >= 4) return;
    var eligible = perType.filter(function (e) { return !usedTypes[e.info.type] && e.cands[k]; });
    eligible.sort(function (a, b) {
      if (a.info.isLeaf !== b.info.isLeaf) return a.info.isLeaf ? -1 : 1;
      if (a.primaryCount !== b.primaryCount) return a.primaryCount - b.primaryCount;
      return b.info.count - a.info.count;
    });
    for (var i = 0; i < eligible.length; i++) {
      if (addPreset(eligible[i].cands[k])) break;
    }
  });

  // Pass 2: fill up to 4 with remaining unused concrete types (preferring bool/num/ent/abs/lit)
  if (presets.length < 4) {
    var order = ['bool', 'num', 'ent', 'abs', 'lit'];
    perType.forEach(function (e) {
      if (presets.length >= 4 || usedTypes[e.info.type]) return;
      for (var i = 0; i < order.length; i++) {
        if (e.cands[order[i]] && addPreset(e.cands[order[i]])) break;
      }
    });
  }

  // Pass 3: only if fewer than 4 distinct concrete types have candidates, allow additional predicates
  if (presets.length < 4) {
    ['bool', 'num', 'ent', 'abs', 'lit'].forEach(function (k) {
      if (presets.length >= 4) return;
      if (usedKinds[k]) return;
      for (var i = 0; i < perType.length && presets.length < 4; i++) {
        if (perType[i].cands[k]) addPreset(perType[i].cands[k]);
      }
    });
  }
  if (presets.length < 4) {
    ['bool', 'num', 'ent', 'abs', 'lit'].forEach(function (k) {
      for (var i = 0; i < perType.length && presets.length < 4; i++) {
        if (perType[i].cands[k]) addPreset(perType[i].cands[k]);
      }
    });
  }

  return presets;
}

function safeDec(s) {
  try { return decodeURIComponent(String(s || '').replace(/\+/g, ' ')); } catch (e) { return String(s || ''); }
}

function encodeQueryHash(st) {
  if (!st) return '';
  var parts = [];
  if (st.type) parts.push('type=' + encodeURIComponent(st.type));
  var search = String(st.search || '').trim();
  if (search) parts.push('search=' + encodeURIComponent(search));
  if (st.sort && st.sort !== 'name:asc') parts.push('sort=' + encodeURIComponent(st.sort));
  if (st.excludeStubs) parts.push('hideStubs=1');
  (st.clauses || []).forEach(function (c) {
    if (!isClauseActive(c)) return;
    var op = normalizeOp(c.op);
    var opTok = op === 'eq' ? 'equals' : op;
    var pred = encodeURIComponent(c.predicate);
    if (isUnaryOp(op)) {
      parts.push('w=' + pred + ':' + opTok);
    } else {
      parts.push('w=' + pred + ':' + opTok + ':' + encodeURIComponent(String(c.value).trim()));
    }
  });
  return parts.join('&');
}

function decodeClauseParam(rawVal) {
  var s = String(rawVal || '');
  if (s.indexOf(':') < 0) s = safeDec(s);
  var i1 = s.indexOf(':');
  if (i1 <= 0) return null;
  var pred = safeDec(s.slice(0, i1));
  var rest = s.slice(i1 + 1);
  var i2 = rest.indexOf(':');
  var opRaw = i2 >= 0 ? rest.slice(0, i2) : rest;
  var valRaw = i2 >= 0 ? rest.slice(i2 + 1) : '';
  var op = normalizeOp(safeDec(opRaw));
  var val = isUnaryOp(op) ? '' : safeDec(valRaw);
  if (!pred) return null;
  return {predicate: pred, op: op, value: val};
}

function decodeQueryHash(input) {
  if (!input) return null;
  var raw = String(input);
  var qIdx = raw.indexOf('?');
  if (qIdx >= 0) raw = raw.slice(qIdx + 1);
  raw = raw.replace(/^\?/, '').trim();
  if (!raw) return null;
  var st = {
    type: '',
    search: '',
    clauses: [],
    sort: 'name:asc',
    excludeStubs: false
  };
  var recognized = false;
  raw.split('&').forEach(function (pair) {
    if (!pair) return;
    var eq = pair.indexOf('=');
    var k = safeDec(eq >= 0 ? pair.slice(0, eq) : pair);
    var rawV = eq >= 0 ? pair.slice(eq + 1) : '';
    if (k === 'type') {
      st.type = safeDec(rawV);
      recognized = true;
    } else if (k === 'search' || k === 'q') {
      st.search = safeDec(rawV);
      recognized = true;
    } else if (k === 'sort') {
      st.sort = safeDec(rawV) || 'name:asc';
      recognized = true;
    } else if (k === 'hideStubs' || k === 'excludeStubs') {
      var lv = safeDec(rawV).toLowerCase();
      st.excludeStubs = lv === '1' || lv === 'true' || lv === 'yes';
      recognized = true;
    } else if (k === 'w') {
      var cl = decodeClauseParam(rawV);
      if (cl) { st.clauses.push(cl); recognized = true; }
    }
  });
  if (!recognized) return null;
  if (!st.clauses.length) st.clauses = [{predicate: '', op: 'eq', value: ''}];
  return st;
}

function buildShareUrl(clusterId, st) {
  var qs = encodeQueryHash(st);
  var hash = '#query/' + encodeURIComponent(clusterId || '') + (qs ? '?' + qs : '');
  if (typeof location !== 'undefined' && location.origin && location.origin !== 'null') {
    return location.origin + (location.pathname || '') + (location.search || '') + hash;
  }
  return hash;
}

function buildGraphSubset(clusterId, evalResult, cap) {
  cap = cap || GRAPH_SUBSET_CAP;
  var matches = (evalResult && evalResult.matches) || [];
  var total = matches.length;
  var capped = total > cap;
  var qids = (capped ? matches.slice(0, cap) : matches).map(function (r) { return r.qid; });
  return {
    cluster: clusterId,
    qids: qids,
    total: total,
    capped: capped,
    label: 'Query (' + total + ' ' + (total === 1 ? 'match' : 'matches') + (capped ? ', first ' + cap : '') + ')'
  };
}

function copyText(text, label, count, customMsg) {
  function ok() {
    var msg = customMsg || (count + ' matching ' + (count === 1 ? 'entity' : 'entities') + ' copied to clipboard.');
    if (Cart.toast) Cart.toast('Copied ' + label, msg, 'ok');
  }
  function fallback() {
    try {
      var ta = h('textarea', {style: {position: 'fixed', left: '-9999px', top: '0'}});
      ta.value = text;
      document.body.appendChild(ta);
      ta.select();
      var copied = document.execCommand && document.execCommand('copy');
      document.body.removeChild(ta);
      if (copied) { ok(); return; }
    } catch (e) { /* fall through */ }
    if (Cart.toast) Cart.toast(customMsg ? label : (label + ' export (' + count + ' rows)'), h('pre', null, text), '', true);
  }
  if (navigator && navigator.clipboard && navigator.clipboard.writeText) {
    navigator.clipboard.writeText(text).then(ok, fallback);
  } else {
    fallback();
  }
}

function renderCellValue(resolved) {
  if (!resolved) return h('span', {'class': 'mut'}, '—');
  if (resolved.isVerifiedAbsent) {
    var f = resolved.absentFacts[0];
    var tip = Cart.attrs ? Cart.attrs.absentTitle(f) : ('Verified absent' + (f && f.source_ref ? ' — source: ' + f.source_ref : ''));
    return h('span', {'class': 'attr-absent', title: tip}, 'none (verified)');
  }
  if (!resolved.hasPositive) return h('span', {'class': 'mut'}, '—');
  var maxShow = 4;
  var shown = resolved.values.slice(0, maxShow);
  var nodes = [];
  shown.forEach(function (v, idx) {
    if (idx > 0) nodes.push(h('span', {'class': 'q-sep'}, ', '));
    if (v.kind === 'entity') {
      nodes.push(P(v.qid, 'entity', v.viaInverse ? {title: 'via inverse: ' + v.viaInverse} : null));
    } else {
      var bv = boolVal(v.value);
      if (bv !== null) {
        nodes.push(h('span', {'class': 'attr-bool ' + (bv ? 'is-true' : 'is-false')},
          h('span', {'class': 'attr-bmark', 'aria-hidden': 'true'}, bv ? '✓' : '×'),
          bv ? 'true' : 'false'));
      } else {
        nodes.push(h('span', {'class': 'q-scalar'}, formatScalar(v.value)));
      }
    }
  });
  if (resolved.values.length > maxShow) {
    var rest = resolved.values.slice(maxShow).map(function (v) {
      return v.kind === 'entity' ? (v.label || v.slug) : formatScalar(v.value);
    }).join(', ');
    nodes.push(' ', h('span', {'class': 'mut q-more-vals', title: rest}, '+' + (resolved.values.length - maxShow)));
  }
  return h('span', {'class': 'q-cell-vals'}, nodes);
}

var HISTORY_LIMIT = 15;
var savedByCluster = {};
var historyByCluster = {};
var histSeq = 0;
var dlSeq = 0;

function freshPatternState() {
  return {
    input: '',
    select: '',
    orderBy: '',
    includeProofs: true,
    includeInferred: true,
    doBackwardRules: true,
    includeImports: false,
    lastResult: null
  };
}

function freshState() {
  return {
    mode: 'faceted',
    type: '',
    search: '',
    clauses: [{predicate: '', op: 'eq', value: ''}],
    sort: 'name:asc',
    excludeStubs: false,
    pattern: freshPatternState()
  };
}

function cloneFacetedSpec(st) {
  return {
    type: st.type || '',
    search: st.search || '',
    clauses: (st.clauses || []).map(function (c) { return {predicate: c.predicate, op: c.op, value: c.value}; }),
    sort: st.sort || 'name:asc',
    excludeStubs: !!st.excludeStubs
  };
}

function pad2(n) { return n < 10 ? '0' + n : String(n); }
function formatHistTime(ts) {
  var dt = new Date(ts || Date.now());
  if (isNaN(dt.getTime())) return '';
  return pad2(dt.getHours()) + ':' + pad2(dt.getMinutes()) + ':' + pad2(dt.getSeconds());
}

function facetedSummaryLabel(st) {
  var parts = [];
  if (st.type) parts.push(st.type === '__untyped__' ? '(untyped)' : st.type);
  if (st.search && st.search.trim()) parts.push('"' + st.search.trim() + '"');
  (st.clauses || []).filter(isClauseActive).forEach(function (c) {
    var op = normalizeOp(c.op);
    if (isUnaryOp(op)) parts.push(c.predicate + ' ' + op);
    else parts.push(c.predicate + ' ' + (op === 'eq' ? '=' : op === 'neq' ? '!=' : op) + ' ' + String(c.value).trim());
  });
  var lbl = parts.length ? parts.join(' · ') : 'All entities';
  return lbl.length > 46 ? lbl.slice(0, 45) + '…' : lbl;
}

function patternSummaryLabel(raw) {
  var s = String(raw || '').replace(/\s+/g, ' ').trim();
  if (!s) return 'Pattern query';
  return s.length > 46 ? s.slice(0, 45) + '…' : s;
}

function getHistory(clusterId) {
  if (!clusterId) return [];
  return (historyByCluster[clusterId] || []).slice();
}

function clearHistory(clusterId) {
  if (clusterId) historyByCluster[clusterId] = [];
}

function recordHistory(clusterId, entry) {
  if (!clusterId || !entry) return null;
  var list = historyByCluster[clusterId] || (historyByCluster[clusterId] = []);
  var existingIdx = -1;
  for (var i = 0; i < list.length; i++) {
    if (list[i].key === entry.key && list[i].mode === entry.mode) { existingIdx = i; break; }
  }
  var item = Object.assign({id: ++histSeq, ts: Date.now()}, entry);
  if (existingIdx >= 0) {
    item.id = list[existingIdx].id;
    list.splice(existingIdx, 1);
  }
  list.unshift(item);
  if (list.length > HISTORY_LIMIT) list.length = HISTORY_LIMIT;
  return item;
}

function tokenizeBracket(inner) {
  var toks = [], i = 0, n = inner.length;
  while (i < n) {
    while (i < n && /\s/.test(inner.charAt(i))) i++;
    if (i >= n) break;
    var ch = inner.charAt(i);
    if (ch === '"' || ch === '\'') {
      var q = ch, s = '';
      i++;
      while (i < n && inner.charAt(i) !== q) {
        if (inner.charAt(i) === '\\' && i + 1 < n) { i++; s += inner.charAt(i++); }
        else s += inner.charAt(i++);
      }
      if (i >= n) throw new Error('Unterminated string literal in bracket clause.');
      i++;
      toks.push({quoted: true, value: s});
    } else {
      var start = i;
      while (i < n && !/\s/.test(inner.charAt(i))) i++;
      toks.push({quoted: false, value: inner.slice(start, i)});
    }
  }
  return toks;
}

function parseAtomVal(tok) {
  if (!tok) return '_';
  if (tok.quoted) return {literal: tok.value};
  var v = tok.value;
  if (v === '_' || v.charAt(0) === '?') return v;
  if (v === 'true') return {literal: true};
  if (v === 'false') return {literal: false};
  if (v === 'absent' || v === 'ABSENT') return {absent: true};
  if (/^-?\d+$/.test(v)) return {literal: parseInt(v, 10)};
  if (/^-?\d+\.\d+$/.test(v)) return {literal: parseFloat(v)};
  return v;
}

function parseSingleBracket(inner) {
  var toks = tokenizeBracket(inner);
  if (toks.length < 2) throw new Error('Bracket clause [' + inner + '] needs at least 2 terms.');
  var head = toks[0].value;
  var headLow = head.toLowerCase();
  if (headLow === 'type' && toks.length === 3 && toks[1].value.charAt(0) === '?') {
    return {type: {var: toks[1].value, type: toks[2].value}};
  }
  if ((headLow === 'meta_kind' || headLow === 'meta-kind') && toks.length === 3 && toks[1].value.charAt(0) === '?') {
    return {meta_kind: {var: toks[1].value, meta_kind: toks[2].value}};
  }
  if (headLow === 'absent' && toks.length === 3) {
    return {absent: {subject: toks[1].value, predicate: toks[2].value}};
  }
  if (headLow === 'filter' && toks.length >= 3) {
    var f = {var: toks[1].value, op: toks[2].value};
    if (toks.length >= 4) {
      var fv = parseAtomVal(toks[3]);
      f.value = fv && typeof fv === 'object' && 'literal' in fv ? fv.literal : fv;
    }
    return {filter: f};
  }
  if (head.charAt(0) === '?' && toks.length >= 2 && /^(?:=|!=|<=|>=|<|>|contains|contains-exact|prefix|prefix-exact|present|absent|missing)$/i.test(toks[1].value)) {
    var ff = {var: head, op: toks[1].value};
    if (toks.length >= 3) {
      var v2 = parseAtomVal(toks[2]);
      ff.value = v2 && typeof v2 === 'object' && 'literal' in v2 ? v2.literal : v2;
    }
    return {filter: ff};
  }
  if (toks.length !== 3) throw new Error('Triple clause [' + inner + '] expects [predicate subject object].');
  return {predicate: toks[0].value, subject: toks[1].value, object: parseAtomVal(toks[2])};
}

function parsePatternInput(raw) {
  var text = String(raw || '').trim();
  if (!text) throw new Error('Enter JSON clauses or bracket patterns like [grants-intrinsic ?armor ?i] & [blocks-attack ?i ?atk].');
  if (text.charAt(0) === '{' || (text.charAt(0) === '[' && /^\[\s*[\{\[]/.test(text))) {
    var parsed;
    try { parsed = JSON.parse(text); } catch (e) { throw new Error('Invalid JSON: ' + e.message); }
    if (parsed && !Array.isArray(parsed) && typeof parsed === 'object' && (parsed.clauses || parsed.where)) {
      return parsed;
    }
    return {clauses: parsed};
  }
  var orGroups = [], curGroup = [];
  var i = 0, n = text.length, pendingMod = null;
  while (i < n) {
    while (i < n && /[\s,&;]/.test(text.charAt(i))) i++;
    if (i >= n) break;
    var rest = text.slice(i);
    if (/^(?:\||OR\b)/i.test(rest)) {
      if (!curGroup.length) throw new Error('Unexpected OR/| without preceding clause.');
      orGroups.push(curGroup.length === 1 ? curGroup[0] : {and: curGroup});
      curGroup = [];
      i += rest.charAt(0) === '|' ? 1 : 2;
      continue;
    }
    if (/^AND\b/i.test(rest)) { i += 3; continue; }
    if (/^(?:NOT\b|!|¬)/i.test(rest)) {
      pendingMod = 'not';
      i += /^NOT\b/i.test(rest) ? 3 : 1;
      continue;
    }
    if (/^OPTIONAL\b/i.test(rest)) {
      pendingMod = 'optional';
      i += 8;
      continue;
    }
    if (text.charAt(i) !== '[') {
      throw new Error('Expected "[" near "' + rest.slice(0, 24) + '" (use JSON or [predicate subject object]).');
    }
    var end = -1, inStr = null;
    for (var j = i + 1; j < n; j++) {
      var c = text.charAt(j);
      if (inStr) {
        if (c === '\\') { j++; continue; }
        if (c === inStr) inStr = null;
      } else if (c === '"' || c === '\'') {
        inStr = c;
      } else if (c === ']') {
        end = j;
        break;
      }
    }
    if (end < 0) throw new Error('Unclosed "[" in pattern.');
    var cl = parseSingleBracket(text.slice(i + 1, end));
    if (pendingMod === 'not') cl = {not: [cl]};
    else if (pendingMod === 'optional') cl = {optional: [cl]};
    pendingMod = null;
    curGroup.push(cl);
    i = end + 1;
  }
  if (!curGroup.length) throw new Error('No clauses parsed.');
  if (orGroups.length) {
    orGroups.push(curGroup.length === 1 ? curGroup[0] : {and: curGroup});
    return {clauses: {or: orGroups}};
  }
  return {clauses: curGroup};
}

function parseOrderByText(text) {
  var raw = String(text || '').trim();
  if (!raw) return null;
  var out = [];
  raw.split(/[,;]+/).forEach(function (part) {
    var toks = part.trim().split(/\s+/).filter(Boolean);
    if (!toks.length) return;
    var v = toks[0];
    if (v.charAt(0) !== '?') return;
    var dir = toks[1] && /^desc/i.test(toks[1]) ? 'desc' : 'asc';
    out.push(toks[1] ? {var: v, direction: dir} : v);
  });
  return out.length ? out : null;
}

function buildPatternRequest(clusterId, pat) {
  var parsed = parsePatternInput(pat.input);
  var req = Object.assign({
    cluster: clusterId,
    include_proofs: pat.includeProofs !== false,
    include_inferred: pat.includeInferred !== false,
    do_backward_rules: pat.doBackwardRules !== false,
    include_imports: !!pat.includeImports
  }, parsed);
  req.cluster = clusterId;
  if (!req.select && pat.select && pat.select.trim()) {
    var sel = pat.select.trim().split(/[\s,]+/).filter(function (s) { return s.charAt(0) === '?'; });
    if (sel.length) req.select = sel;
  }
  if (!req.order_by && pat.orderBy && pat.orderBy.trim()) {
    var ob = parseOrderByText(pat.orderBy);
    if (ob) req.order_by = ob;
  }
  return req;
}

function openPatternForCluster(clusterId, patternText) {
  var st = savedByCluster[clusterId] || (savedByCluster[clusterId] = freshState());
  st.mode = 'pattern';
  st.pattern = st.pattern || freshPatternState();
  if (patternText !== undefined) st.pattern.input = patternText;
}

function isEntityLike(m, v) {
  if (typeof v !== 'string') return false;
  if (m && m.entity && m.entity(v)) return true;
  return v.indexOf('#') > 0 && v.indexOf(' ') < 0;
}

function primaryQidForBinding(m, row, vars) {
  for (var i = 0; i < vars.length; i++) {
    var v = row[vars[i]];
    if (isEntityLike(m, v)) return v;
  }
  return null;
}

function renderPatternCell(m, val) {
  if (val === null || val === undefined) return h('span', {'class': 'mut'}, '—');
  if (typeof val === 'object' && val.absent === true) {
    return h('span', {'class': 'attr-absent'}, 'none (verified)');
  }
  if (isEntityLike(m, val)) return P(val, 'entity');
  var bv = boolVal(val);
  if (bv !== null) {
    return h('span', {'class': 'attr-bool ' + (bv ? 'is-true' : 'is-false')},
      h('span', {'class': 'attr-bmark', 'aria-hidden': 'true'}, bv ? '✓' : '×'),
      bv ? 'true' : 'false');
  }
  if (typeof val === 'object') return h('code', {'class': 'q-scalar'}, JSON.stringify(val));
  return h('span', {'class': 'q-scalar'}, formatScalar(val));
}

function isTextInputEl(el) {
  if (!el) return false;
  var tag = String(el.tagName || '').toUpperCase();
  return tag === 'INPUT' || tag === 'TEXTAREA' || tag === 'SELECT' || !!el.isContentEditable;
}

Cart.queryView = {
  OPERATORS: OPERATORS,
  PAGE_SIZE: PAGE_SIZE,
  GRAPH_SUBSET_CAP: GRAPH_SUBSET_CAP,
  HISTORY_LIMIT: HISTORY_LIMIT,
  normalizeOp: normalizeOp,
  isUnaryOp: isUnaryOp,
  toNumber: toNumber,
  buildInverseMap: buildInverseMap,
  typeCounts: typeCounts,
  concreteTypeStats: concreteTypeStats,
  resolvePredicateValues: resolvePredicateValues,
  availablePredicates: availablePredicates,
  valueSuggestions: valueSuggestions,
  evaluateQuery: evaluateQuery,
  suggestPresets: suggestPresets,
  buildExamples: suggestPresets,
  encodeQueryHash: encodeQueryHash,
  decodeQueryHash: decodeQueryHash,
  buildShareUrl: buildShareUrl,
  buildGraphSubset: buildGraphSubset,
  formatTsv: formatTsv,
  formatJson: formatJson,
  parsePatternInput: parsePatternInput,
  buildPatternRequest: buildPatternRequest,
  recordHistory: recordHistory,
  getHistory: getHistory,
  clearHistory: clearHistory,
  openPatternForCluster: openPatternForCluster
};

Cart.registerView({
  id: VIEW, label: 'Query', group: 'explore', order: 25, needs: ['jsonl'],
  mount: function (el, ctx) {
    var m = ctx.model;
    var inv = buildInverseMap(m);
    var st = savedByCluster[m.id] || (savedByCluster[m.id] = freshState());
    if (!st.clauses || !st.clauses.length) st.clauses = [{predicate: '', op: 'eq', value: ''}];
    if (!st.pattern) st.pattern = freshPatternState();
    if (!st.mode) st.mode = 'faceted';

    function applyDecoded(decoded) {
      if (!decoded) return false;
      st.mode = 'faceted';
      st.type = decoded.type || '';
      st.search = decoded.search || '';
      st.clauses = (decoded.clauses && decoded.clauses.length)
        ? decoded.clauses.map(function (c) { return {predicate: c.predicate, op: c.op, value: c.value}; })
        : [{predicate: '', op: 'eq', value: ''}];
      st.sort = decoded.sort || 'name:asc';
      st.excludeStubs = !!decoded.excludeStubs;
      return true;
    }

    var hashApplied = applyDecoded(decodeQueryHash(ctx.hashQuery));
    if (!hashApplied && ctx.focus) {
      if (ctx.focus.type === 'type' && typeof ctx.focus.obj === 'string') {
        st.mode = 'faceted';
        st.type = ctx.focus.obj;
      } else if (ctx.focus.type === 'predicate' && typeof ctx.focus.obj === 'string') {
        st.mode = 'faceted';
        st.clauses = [{predicate: ctx.focus.obj, op: 'present', value: ''}];
      }
    }

    var shownLimit = PAGE_SIZE;
    var lastResult = null;
    var lastActiveKey = '';
    var activeHistId = null;
    var cursorIdx = -1;
    var currentRowQids = [];
    var currentTableWrap = null;
    var currentRowEls = [];
    var unmounted = false;

    var modeFacetBtn = h('button', {type: 'button', 'class': 'act q-mode-btn', 'data-mode': 'faceted',
      onclick: function () { setMode('faceted'); }}, 'Faceted');
    var modePatBtn = h('button', {type: 'button', 'class': 'act q-mode-btn', 'data-mode': 'pattern',
      onclick: function () { setMode('pattern'); }}, 'Pattern (?var)');
    var cursorInfoEl = h('span', {'class': 'q-cursor-info mut'});
    var historyEl = h('div', {'class': 'q-history', hidden: true});

    // Faceted controls
    var typeWrap = h('span', {'class': 'q-type-wrap'});
    var searchInput = h('input', {
      type: 'search', size: 26, value: st.search || '',
      placeholder: 'Search name, slug, alias, summary…',
      'aria-label': 'Search entities'
    });
    var stubChk = h('input', {type: 'checkbox', checked: !!st.excludeStubs, 'aria-label': 'Hide stubs'});
    var clausesEl = h('div', {'class': 'q-clauses'});
    var presetsEl = h('div', {'class': 'q-presets'});
    var sortWrap = h('span', {'class': 'q-sort-wrap'});
    var countEl = h('span', {'class': 'q-count'});

    // Pattern (?var) controls
    var patInput = h('textarea', {
      rows: 3, cols: 64, 'class': 'q-pat-input', value: st.pattern.input || '',
      placeholder: '[grants-intrinsic ?armor ?i] & [blocks-attack ?i ?atk]   (or JSON clauses)',
      'aria-label': 'Pattern query clauses'
    });
    var patSelectIn = h('input', {type: 'text', size: 18, 'class': 'q-pat-select', value: st.pattern.select || '',
      placeholder: '?armor ?atk', 'aria-label': 'Select variables'});
    var patOrderIn = h('input', {type: 'text', size: 18, 'class': 'q-pat-order', value: st.pattern.orderBy || '',
      placeholder: '?armor asc', 'aria-label': 'Order by variables'});
    var patProofsChk = h('input', {type: 'checkbox', 'class': 'q-pat-proofs', checked: st.pattern.includeProofs !== false, 'aria-label': 'Include proofs'});
    var patInferredChk = h('input', {type: 'checkbox', checked: st.pattern.includeInferred !== false, 'aria-label': 'Include inferred'});
    var patBwdChk = h('input', {type: 'checkbox', checked: st.pattern.doBackwardRules !== false, 'aria-label': 'Backward rules'});
    var patImportsChk = h('input', {type: 'checkbox', checked: !!st.pattern.includeImports, 'aria-label': 'Include imports'});
    var patCountEl = h('span', {'class': 'q-count q-pat-count'});
    var patErrEl = h('div', {'class': 'err-inline q-pat-err', role: 'alert'});
    var patRunBtn = d.button('Run Pattern', function () { runPatternQuery(); }, {'class': 'act primary q-pat-run'});

    var resultsEl = h('div', {'class': 'q-results'});

    var compassEnabled = !!(ctx.isEnabled && ctx.isEnabled('compass'));
    var graphEnabled = !ctx.isEnabled || !!ctx.isEnabled('graph');
    var jtmsEnabled = !ctx.isEnabled || !!ctx.isEnabled('jtms');

    function syncCursorUi(notifyFocus) {
      for (var i = 0; i < currentRowEls.length; i++) {
        var on = i === cursorIdx;
        currentRowEls[i].classList.toggle('q-cursor', on);
        currentRowEls[i].setAttribute('aria-selected', String(on));
        if (on && currentRowEls[i].scrollIntoView) currentRowEls[i].scrollIntoView({block: 'nearest'});
      }
      if (currentRowQids.length && cursorIdx >= 0 && cursorIdx < currentRowQids.length) {
        d.replace(cursorInfoEl, 'candidate ' + (cursorIdx + 1) + '/' + currentRowQids.length + ' · C-n/C-p or j/k');
        var qid = currentRowQids[cursorIdx];
        if (notifyFocus && qid && ctx.setFocus) ctx.setFocus(qid, 'entity');
      } else {
        d.replace(cursorInfoEl, currentRowQids.length ? 'C-n/C-p or j/k to step candidates' : '');
      }
    }

    function stepCandidate(delta) {
      if (!currentRowQids.length) return;
      if (cursorIdx < 0) {
        cursorIdx = delta > 0 ? 0 : currentRowQids.length - 1;
      } else {
        cursorIdx = Math.max(0, Math.min(currentRowQids.length - 1, cursorIdx + delta));
      }
      syncCursorUi(true);
    }

    function attachTableKeys(wrap) {
      wrap.addEventListener('keydown', function (ev) {
        if (ev.__cartQueryHandled) return;
        if (ev.ctrlKey && !ev.metaKey && !ev.altKey) {
          var k = String(ev.key || '').toLowerCase();
          if (k === 'n') { ev.__cartQueryHandled = true; ev.preventDefault(); stepCandidate(1); return; }
          if (k === 'p') { ev.__cartQueryHandled = true; ev.preventDefault(); stepCandidate(-1); return; }
        }
        if (!ev.ctrlKey && !ev.metaKey && !ev.altKey && !isTextInputEl(ev.target)) {
          if (ev.key === 'j') { ev.__cartQueryHandled = true; ev.preventDefault(); stepCandidate(1); return; }
          if (ev.key === 'k') { ev.__cartQueryHandled = true; ev.preventDefault(); stepCandidate(-1); return; }
        }
      });
    }

    function onDocKeydown(ev) {
      if (unmounted || ev.__cartQueryHandled) return;
      if (ev.ctrlKey && !ev.metaKey && !ev.altKey) {
        var k = String(ev.key || '').toLowerCase();
        if (k === 'n') { ev.__cartQueryHandled = true; ev.preventDefault(); stepCandidate(1); return; }
        if (k === 'p') { ev.__cartQueryHandled = true; ev.preventDefault(); stepCandidate(-1); return; }
      }
      if (!ev.ctrlKey && !ev.metaKey && !ev.altKey && !isTextInputEl(ev.target)) {
        var tableFocused = currentTableWrap && (document.activeElement === currentTableWrap ||
          (currentTableWrap.contains && currentTableWrap.contains(document.activeElement)));
        if (tableFocused) {
          if (ev.key === 'j') { ev.__cartQueryHandled = true; ev.preventDefault(); stepCandidate(1); return; }
          if (ev.key === 'k') { ev.__cartQueryHandled = true; ev.preventDefault(); stepCandidate(-1); return; }
        }
      }
    }
    document.addEventListener('keydown', onDocKeydown);

    function renderHistory() {
      var list = getHistory(m.id);
      d.clear(historyEl);
      if (!list.length) { historyEl.hidden = true; return; }
      historyEl.hidden = false;
      d.add(historyEl,
        h('span', {'class': 'mut q-hist-lbl-h'}, 'Queries:'),
        list.map(function (item) {
          var cls = 'q-hist-chip' + (item.id === activeHistId ? ' active' : '') + (item.mode === 'pattern' ? ' is-pattern' : '');
          return h('button', {
            type: 'button', 'class': cls, 'data-hist-id': String(item.id),
            title: (item.mode === 'pattern' ? 'Pattern: ' : 'Faceted: ') + item.label + ' (' + item.count + ' at ' + formatHistTime(item.ts) + ')',
            onclick: function () { restoreHistory(item); }
          },
          item.mode === 'pattern' ? h('span', {'class': 'q-hist-tag'}, '?var') : null,
          h('span', {'class': 'q-hist-txt'}, item.label),
          h('span', {'class': 'q-hist-meta mut'}, ' (' + item.count + ' · ' + formatHistTime(item.ts) + ')'));
        }),
        list.length > 1 ? h('button', {
          type: 'button', 'class': 'q-hist-clear mut', title: 'Clear query history for this cluster',
          onclick: function () { clearHistory(m.id); activeHistId = null; renderHistory(); }
        }, 'Clear') : null);
    }

    function restoreHistory(item) {
      if (!item) return;
      activeHistId = item.id;
      if (item.mode === 'pattern' && item.patternState) {
        st.mode = 'pattern';
        st.pattern = Object.assign(freshPatternState(), item.patternState);
        patInput.value = st.pattern.input || '';
        patSelectIn.value = st.pattern.select || '';
        patOrderIn.value = st.pattern.orderBy || '';
        patProofsChk.checked = st.pattern.includeProofs !== false;
        patInferredChk.checked = st.pattern.includeInferred !== false;
        patBwdChk.checked = st.pattern.doBackwardRules !== false;
        patImportsChk.checked = !!st.pattern.includeImports;
        syncModePanels();
        if (st.pattern.lastResult) {
          renderPatternResults(st.pattern.lastResult);
        } else {
          runPatternQuery({skipHistory: true});
        }
        renderHistory();
      } else if (item.spec) {
        st.mode = 'faceted';
        st.type = item.spec.type || '';
        st.search = item.spec.search || '';
        st.clauses = (item.spec.clauses || []).map(function (c) { return {predicate: c.predicate, op: c.op, value: c.value}; });
        if (!st.clauses.length) st.clauses = [{predicate: '', op: 'eq', value: ''}];
        st.sort = item.spec.sort || 'name:asc';
        st.excludeStubs = !!item.spec.excludeStubs;
        searchInput.value = st.search;
        stubChk.checked = st.excludeStubs;
        shownLimit = PAGE_SIZE;
        lastActiveKey = '';
        syncModePanels();
        buildTypeSelect();
        renderClauses();
        runQuery({skipHistory: true});
        renderHistory();
      }
    }

    function buildTypeSelect() {
      var tc = typeCounts(m, {excludeStubs: st.excludeStubs});
      var opts = [['', 'All types (' + tc.total + ')']].concat(tc.types.map(function (t) {
        return [t.type, (t.label || t.type) + ' (' + t.count + ')'];
      }));
      var sel = d.select(opts, st.type, {'aria-label': 'Entity type', 'class': 'q-type-sel'});
      sel.addEventListener('change', function () {
        st.type = sel.value;
        shownLimit = PAGE_SIZE;
        renderClauses();
        runQuery();
      });
      d.replace(typeWrap, d.field('Type', sel));
    }

    function buildSortSelect(activePreds) {
      var opts = [
        ['name:asc', 'Name A–Z'],
        ['name:desc', 'Name Z–A']
      ];
      activePreds.forEach(function (p) {
        opts.push(['pred:' + p + ':asc', p + ' ↑']);
        opts.push(['pred:' + p + ':desc', p + ' ↓']);
      });
      var valid = opts.some(function (o) { return o[0] === st.sort; });
      if (!valid) st.sort = 'name:asc';
      var sel = d.select(opts, st.sort, {'aria-label': 'Sort by', 'class': 'q-sort-sel'});
      sel.addEventListener('change', function () {
        st.sort = sel.value;
        shownLimit = PAGE_SIZE;
        runQuery();
      });
      d.replace(sortWrap, d.field('Sort', sel));
    }

    function populateDatalist(dl, pred) {
      d.clear(dl);
      if (!pred) return;
      var suggs = valueSuggestions(m, st.type, pred, inv, 200, {excludeStubs: st.excludeStubs});
      suggs.forEach(function (s) {
        d.add(dl, h('option', {value: s.value, label: s.label + ' · ' + s.count}));
      });
    }

    function renderClauses() {
      var preds = availablePredicates(m, st.type, inv, {excludeStubs: st.excludeStubs});
      d.clear(clausesEl);
      st.clauses.forEach(function (clause, idx) {
        var predOpts = [['', '— predicate —']].concat(preds.map(function (p) {
          var suffix = p.viaInverseOnly ? ' (' + p.count + ' · inv)' : ' (' + p.count + ')';
          return [p.predicate, p.predicate + suffix];
        }));
        if (clause.predicate && !preds.some(function (p) { return p.predicate === clause.predicate; })) {
          predOpts.push([clause.predicate, clause.predicate + ' (0)']);
        }
        var predSel = d.select(predOpts, clause.predicate || '', {
          'aria-label': 'Filter predicate ' + (idx + 1), 'class': 'q-pred-sel'
        });
        var opSel = d.select(OPERATORS.map(function (o) { return [o.id, o.label]; }), normalizeOp(clause.op), {
          'aria-label': 'Filter operator ' + (idx + 1), 'class': 'q-op-sel'
        });
        var dlId = 'q-dl-' + (++dlSeq);
        var dl = h('datalist', {id: dlId});
        populateDatalist(dl, clause.predicate);
        var unary = isUnaryOp(clause.op);
        var valInput = h('input', {
          type: 'text', list: dlId, size: 22, value: clause.value || '',
          disabled: unary,
          placeholder: unary ? '(no value needed)' : 'value or entity slug…',
          'aria-label': 'Filter value ' + (idx + 1),
          'class': 'q-val-in'
        });

        predSel.addEventListener('change', function () {
          clause.predicate = predSel.value;
          populateDatalist(dl, clause.predicate);
          shownLimit = PAGE_SIZE;
          runQuery();
        });
        opSel.addEventListener('change', function () {
          clause.op = opSel.value;
          var isU = isUnaryOp(clause.op);
          valInput.disabled = isU;
          valInput.placeholder = isU ? '(no value needed)' : 'value or entity slug…';
          shownLimit = PAGE_SIZE;
          runQuery();
        });
        var onVal = d.debounce(function () {
          clause.value = valInput.value;
          shownLimit = PAGE_SIZE;
          runQuery();
        }, 120);
        valInput.addEventListener('input', onVal);
        valInput.addEventListener('change', function () {
          clause.value = valInput.value;
          shownLimit = PAGE_SIZE;
          runQuery();
        });

        var rmBtn = h('button', {
          type: 'button', 'class': 'act q-rm', title: 'Remove filter clause',
          'aria-label': 'Remove filter ' + (idx + 1),
          onclick: function () {
            if (st.clauses.length <= 1) {
              st.clauses = [{predicate: '', op: 'eq', value: ''}];
            } else {
              st.clauses.splice(idx, 1);
            }
            shownLimit = PAGE_SIZE;
            renderClauses();
            runQuery();
          }
        }, '×');

        d.add(clausesEl, h('div', {'class': 'q-clause'},
          h('span', {'class': 'q-conj mut'}, idx === 0 ? 'WHERE' : 'AND'),
          predSel, opSel, valInput, dl, rmBtn));
      });
    }

    function renderPresets() {
      var presets = suggestPresets(m, inv);
      d.clear(presetsEl);
      if (!presets.length) { presetsEl.hidden = true; return; }
      presetsEl.hidden = false;
      d.add(presetsEl, h('span', {'class': 'mut q-pre-lbl'}, 'Examples:'),
        presets.map(function (pr) {
          return h('button', {
            type: 'button', 'class': 'q-pre-chip',
            onclick: function () {
              st.type = pr.spec.type || '';
              st.search = pr.spec.search || '';
              st.clauses = (pr.spec.clauses || []).map(function (c) {
                return {predicate: c.predicate, op: c.op, value: c.value};
              });
              if (!st.clauses.length) st.clauses = [{predicate: '', op: 'eq', value: ''}];
              st.sort = pr.spec.sort || 'name:asc';
              searchInput.value = st.search;
              shownLimit = PAGE_SIZE;
              buildTypeSelect();
              renderClauses();
              lastActiveKey = '';
              runQuery();
            }
          }, pr.label);
        }));
    }

    function renderRow(row, activePreds, idx) {
      var compassBtn = compassEnabled ? h('button', {
        type: 'button', 'class': 'q-compass-btn',
        title: 'Open ' + row.name + ' in Compass',
        'aria-label': 'Open ' + row.name + ' in Compass',
        onclick: function () { ctx.navigate('compass', row.qid, 'entity'); }
      }, '⌖') : null;
      var entityCell = h('td', {'class': 'q-ent-cell'},
        h('span', {'class': 'q-ent-wrap'},
          P(row.qid, 'entity'),
          row.entity.is_stub ? h('span', {'class': 'meta meta-stub'}, 'stub') : null,
          compassBtn));
      var typeCell = h('td', {'class': 'q-type-cell'},
        row.type ? P(row.type, 'type', {'class': 'q-type'}) : h('span', {'class': 'mut'}, row.entity.meta_kind || '—'));
      var dynCells = activePreds.map(function (pred) {
        return h('td', {'class': 'q-pred-cell'}, renderCellValue(row.valuesByPred[pred]));
      });
      var sumCell = h('td', {'class': 'q-sum-cell'},
        row.summary ? h('div', {'class': 'q-sum', title: row.summary}, row.summary) : h('span', {'class': 'mut'}, '—'));
      return h('tr', {
        'data-qid': row.qid, 'data-row-idx': String(idx), 'class': 'q-row',
        onclick: function () { cursorIdx = idx; syncCursorUi(true); }
      }, entityCell, typeCell, dynCells, sumCell);
    }

    function renderResults(res) {
      var countText = res.hasMore
        ? 'Showing ' + res.rows.length + ' of ' + res.totalMatches + ' matches (' + res.totalEntities + ' entities)'
        : 'Showing ' + res.totalMatches + ' of ' + res.totalEntities + ' entities';
      d.replace(countEl, countText);
      if (graphBtn) {
        graphBtn.disabled = !res.totalMatches;
        graphBtn.title = !res.totalMatches
          ? 'No matched entities to show in Graph'
          : (res.totalMatches > GRAPH_SUBSET_CAP
            ? 'Show first ' + GRAPH_SUBSET_CAP + ' of ' + res.totalMatches + ' matched entities in Graph'
            : 'Show ' + res.totalMatches + ' matched ' + (res.totalMatches === 1 ? 'entity' : 'entities') + ' in Graph');
      }
      d.clear(resultsEl);
      currentRowQids = [];
      currentRowEls = [];
      currentTableWrap = null;
      cursorIdx = -1;
      if (!res.totalMatches) {
        syncCursorUi(false);
        d.add(resultsEl, h('p', {'class': 'mut q-empty'}, 'No entities match the current filters.'));
        return;
      }
      var preds = res.activePredicates;
      var thead = h('thead', null, h('tr', null,
        h('th', null, 'Entity'),
        h('th', null, 'Type'),
        preds.map(function (p) { return h('th', {'class': 'q-pred-th'}, P(p, 'predicate')); }),
        h('th', null, 'Summary')));
      var trs = res.rows.map(function (row, idx) {
        currentRowQids.push(row.qid);
        return renderRow(row, preds, idx);
      });
      currentRowEls = trs;
      var tbody = h('tbody', null, trs);
      var wrap = h('div', {'class': 'q-table-wrap', tabindex: '0', 'aria-label': 'Query results table'}, h('table', {'class': 'grid q-table'}, thead, tbody));
      attachTableKeys(wrap);
      currentTableWrap = wrap;
      cursorIdx = trs.length ? 0 : -1;
      syncCursorUi(false);
      d.add(resultsEl, wrap);
      if (res.hasMore) {
        var remaining = res.totalMatches - res.rows.length;
        var nextStep = Math.min(PAGE_SIZE, remaining);
        var foot = h('div', {'class': 'q-more-bar'},
          h('button', {
            type: 'button', 'class': 'more',
            onclick: function () {
              shownLimit += PAGE_SIZE;
              runQuery();
            }
          }, 'Show more (+' + nextStep + ', ' + remaining + ' remaining)'),
          remaining <= 1000 ? d.button('Show all (' + res.totalMatches + ')', function () {
            shownLimit = res.totalMatches;
            runQuery();
          }) : null);
        d.add(resultsEl, foot);
      }
    }

    function renderPatternResults(res) {
      d.clear(resultsEl);
      currentRowQids = [];
      currentRowEls = [];
      currentTableWrap = null;
      cursorIdx = -1;
      if (!res) {
        d.replace(patCountEl, '');
        syncCursorUi(false);
        d.add(resultsEl, h('p', {'class': 'mut q-empty'}, 'Enter a ?var pattern (JSON or bracket clauses like [grants-intrinsic ?armor ?i] & [blocks-attack ?i ?atk]) and click Run Pattern.'));
        return;
      }
      var bindings = res.bindings || [];
      var vars = Array.isArray(res.variables) && res.variables.length
        ? res.variables.slice()
        : (bindings.length ? Object.keys(bindings[0]).filter(function (k) { return k !== '_proof'; }) : []);
      var hasProofs = bindings.some(function (b) { return b && b._proof; });
      var total = typeof res.total === 'number' ? res.total : bindings.length;
      d.replace(patCountEl, total + ' binding' + (total === 1 ? '' : 's') + (vars.length ? ' · ' + vars.join(', ') : ''));
      if (!bindings.length) {
        syncCursorUi(false);
        d.add(resultsEl, h('p', {'class': 'mut q-empty'}, 'Pattern matched 0 bindings.'));
        return;
      }
      var thead = h('thead', null, h('tr', null,
        vars.map(function (v) { return h('th', {'class': 'q-pred-th'}, v); }),
        hasProofs ? h('th', null, 'Proof') : null));
      var trs = bindings.map(function (row, idx) {
        var qid = primaryQidForBinding(m, row, vars);
        currentRowQids.push(qid);
        var cells = vars.map(function (v) {
          return h('td', {'class': 'q-pat-cell'}, renderPatternCell(m, row[v]));
        });
        var proofCell = null;
        if (hasProofs) {
          var pf = row._proof;
          var fids = pf && Array.isArray(pf.fact_ids) ? pf.fact_ids : [];
          var primaryFid = fids.filter(function (fid) { return m.facts && m.facts.has(fid); })[0] || fids[0] || null;
          var explainBtn = primaryFid && jtmsEnabled ? d.button('Explain', function (ev) {
            if (ev && ev.stopPropagation) ev.stopPropagation();
            var fObj = (m.facts && m.facts.get(primaryFid)) || {id: primaryFid};
            ctx.navigate('jtms', fObj, 'fact');
          }, {'class': 'act q-explain-btn', 'data-fact-id': primaryFid, title: 'Inspect proof fact ' + d.shortId(primaryFid) + ' in JTMS'}) : null;
          proofCell = h('td', {'class': 'q-proof-cell'},
            fids.length ? h('span', {'class': 'q-proof-wrap'},
              h('span', {'class': 'mut q-proof-cnt'}, fids.length + ' fact' + (fids.length === 1 ? '' : 's')),
              explainBtn) : h('span', {'class': 'mut'}, '—'));
        }
        return h('tr', {
          'data-qid': qid || null, 'data-row-idx': String(idx), 'class': 'q-row',
          onclick: function () { cursorIdx = idx; syncCursorUi(true); }
        }, cells, proofCell);
      });
      currentRowEls = trs;
      var tbody = h('tbody', null, trs);
      var wrap = h('div', {'class': 'q-table-wrap', tabindex: '0', 'aria-label': 'Pattern query results table'}, h('table', {'class': 'grid q-table q-pat-table'}, thead, tbody));
      attachTableKeys(wrap);
      currentTableWrap = wrap;
      cursorIdx = trs.length ? 0 : -1;
      syncCursorUi(false);
      d.add(resultsEl, wrap);
    }

    function runPatternQuery(opts) {
      d.clear(patErrEl);
      st.pattern.input = patInput.value;
      st.pattern.select = patSelectIn.value;
      st.pattern.orderBy = patOrderIn.value;
      st.pattern.includeProofs = !!patProofsChk.checked;
      st.pattern.includeInferred = !!patInferredChk.checked;
      st.pattern.doBackwardRules = !!patBwdChk.checked;
      st.pattern.includeImports = !!patImportsChk.checked;
      var req;
      try {
        req = buildPatternRequest(m.id, st.pattern);
      } catch (e) {
        d.replace(patErrEl, e.message);
        return Promise.resolve(null);
      }
      var api = ctx.api || Cart.api;
      if (!api || typeof api.tool !== 'function') {
        d.replace(patErrEl, 'Query API is unavailable.');
        return Promise.resolve(null);
      }
      d.replace(patCountEl, 'Running…');
      return Promise.resolve(api.tool('query', 'general', req)).then(function (res) {
        if (unmounted) return res;
        st.pattern.lastResult = res;
        if (!(opts && opts.skipHistory)) {
          var hist = recordHistory(m.id, {
            mode: 'pattern',
            key: JSON.stringify(req),
            label: patternSummaryLabel(st.pattern.input),
            count: typeof res.total === 'number' ? res.total : (res.bindings ? res.bindings.length : 0),
            patternState: Object.assign({}, st.pattern, {lastResult: res})
          });
          if (hist) activeHistId = hist.id;
          renderHistory();
        }
        renderPatternResults(res);
        return res;
      }, function (e) {
        if (unmounted) return null;
        d.replace(patCountEl, '');
        d.replace(patErrEl, e && e.message ? e.message : String(e));
        return null;
      });
    }

    function runQuery(opts) {
      var res = evaluateQuery(m, {
        type: st.type,
        search: st.search,
        clauses: st.clauses,
        sort: st.sort,
        excludeStubs: st.excludeStubs,
        limit: shownLimit,
        offset: 0
      });
      lastResult = res;
      var activeKey = res.activePredicates.join('|');
      if (activeKey !== lastActiveKey) {
        lastActiveKey = activeKey;
        buildSortSelect(res.activePredicates);
      }
      var qs = encodeQueryHash(st);
      if (!(opts && opts.skipHash) && ctx.setHashQuery) {
        ctx.setHashQuery(qs);
      }
      if (!(opts && opts.skipHistory)) {
        var hist = recordHistory(m.id, {
          mode: 'faceted',
          key: qs || '__all__',
          label: facetedSummaryLabel(st),
          count: res.totalMatches,
          spec: cloneFacetedSpec(st)
        });
        if (hist) activeHistId = hist.id;
        renderHistory();
      }
      renderResults(res);
    }

    searchInput.addEventListener('input', d.debounce(function () {
      st.search = searchInput.value;
      shownLimit = PAGE_SIZE;
      runQuery();
    }, 120));
    searchInput.addEventListener('change', function () {
      st.search = searchInput.value;
      shownLimit = PAGE_SIZE;
      runQuery();
    });
    stubChk.addEventListener('change', function () {
      st.excludeStubs = stubChk.checked;
      shownLimit = PAGE_SIZE;
      buildTypeSelect();
      renderClauses();
      runQuery();
    });
    patInput.addEventListener('keydown', function (ev) {
      if ((ev.ctrlKey || ev.metaKey) && ev.key === 'Enter') { ev.preventDefault(); runPatternQuery(); }
    });

    var addBtn = d.button('+ Add filter', function () {
      st.clauses.push({predicate: '', op: 'eq', value: ''});
      renderClauses();
    }, {'class': 'act primary'});

    var clearBtn = d.button('Clear filters', function () {
      st.type = '';
      st.search = '';
      st.clauses = [{predicate: '', op: 'eq', value: ''}];
      st.sort = 'name:asc';
      st.excludeStubs = false;
      searchInput.value = '';
      stubChk.checked = false;
      shownLimit = PAGE_SIZE;
      lastActiveKey = '';
      buildTypeSelect();
      renderClauses();
      runQuery();
    });

    var graphBtn = graphEnabled ? d.button('Show in Graph', function () {
      if (!lastResult || !lastResult.totalMatches) return;
      var subset = buildGraphSubset(m.id, lastResult, GRAPH_SUBSET_CAP);
      if (Cart.state) Cart.state.graphSubset = subset;
      ctx.navigate('graph', null, null, {clearFocus: true});
    }, {'class': 'act q-graph-btn', disabled: true, title: 'Open matched entities in Graph'}) : null;

    var linkBtn = d.button('Copy link', function () {
      var url = buildShareUrl(m.id, st);
      copyText(url, 'link', lastResult ? lastResult.totalMatches : 0, 'Shareable query URL copied to clipboard.');
    }, {title: 'Copy shareable deep link URL for this query'});

    var tsvBtn = d.button('Copy TSV', function () {
      if (!lastResult) return;
      copyText(formatTsv(lastResult), 'TSV', lastResult.totalMatches);
    }, {title: 'Copy all matching rows as tab-separated values'});

    var jsonBtn = d.button('Copy JSON', function () {
      if (!lastResult) return;
      copyText(formatJson(lastResult), 'JSON', lastResult.totalMatches);
    }, {title: 'Copy all matching rows as JSON'});

    var facetedPanel = h('div', {'class': 'q-faceted-panel'},
      h('div', {'class': 'bar q-top-bar'},
        typeWrap,
        d.field('Search', searchInput),
        d.field('Hide stubs', stubChk),
        sortWrap,
        clearBtn),
      clausesEl,
      h('div', {'class': 'bar q-actions'},
        addBtn,
        h('span', {'class': 'q-spacer'}),
        countEl,
        graphBtn,
        linkBtn,
        tsvBtn,
        jsonBtn),
      presetsEl);

    var patternPanel = h('div', {'class': 'q-pattern-panel', hidden: true},
      h('div', {'class': 'q-pat-box'}, patInput),
      h('div', {'class': 'bar q-pat-opts'},
        d.field('Select', patSelectIn),
        d.field('Order by', patOrderIn),
        d.field('Include proofs', patProofsChk),
        d.field('Inferred', patInferredChk),
        d.field('Backward rules', patBwdChk),
        d.field('Imports', patImportsChk),
        h('span', {'class': 'q-spacer'}),
        patCountEl,
        patRunBtn),
      patErrEl);

    var modeBar = h('div', {'class': 'bar q-mode-bar'},
      h('span', {'class': 'mut q-mode-lbl'}, 'Mode:'),
      h('span', {'class': 'q-mode-group', role: 'group', 'aria-label': 'Query mode'}, modeFacetBtn, modePatBtn),
      h('span', {'class': 'q-spacer'}),
      cursorInfoEl);

    function syncModePanels() {
      var isPat = st.mode === 'pattern';
      facetedPanel.hidden = isPat;
      patternPanel.hidden = !isPat;
      modeFacetBtn.classList.toggle('primary', !isPat);
      modeFacetBtn.setAttribute('aria-pressed', String(!isPat));
      modePatBtn.classList.toggle('primary', isPat);
      modePatBtn.setAttribute('aria-pressed', String(isPat));
    }

    function setMode(nextMode) {
      if (nextMode !== 'faceted' && nextMode !== 'pattern') return;
      st.mode = nextMode;
      syncModePanels();
      if (nextMode === 'faceted') {
        runQuery({skipHistory: true});
      } else {
        renderPatternResults(st.pattern.lastResult);
      }
    }

    var builderCard = h('div', {'class': 'card q-builder'}, modeBar, historyEl, facetedPanel, patternPanel);

    d.replace(el, h('div', {'class': 'query-view'}, builderCard, resultsEl));
    buildTypeSelect();
    renderClauses();
    renderPresets();
    buildSortSelect([]);
    syncModePanels();
    renderHistory();
    if (st.mode === 'pattern') {
      renderPatternResults(st.pattern.lastResult);
    } else {
      runQuery();
    }

    return {
      onQuery: function (qs) {
        if (applyDecoded(decodeQueryHash(qs))) {
          searchInput.value = st.search;
          stubChk.checked = !!st.excludeStubs;
          shownLimit = PAGE_SIZE;
          lastActiveKey = '';
          syncModePanels();
          buildTypeSelect();
          renderClauses();
          runQuery({skipHash: true});
        }
      },
      focus: function (obj, type) {
        if (type === 'type' && typeof obj === 'string') {
          st.mode = 'faceted';
          st.type = obj;
          shownLimit = PAGE_SIZE;
          syncModePanels();
          buildTypeSelect();
          renderClauses();
          runQuery();
        } else if (type === 'predicate' && typeof obj === 'string') {
          st.mode = 'faceted';
          st.clauses = [{predicate: obj, op: 'present', value: ''}];
          shownLimit = PAGE_SIZE;
          lastActiveKey = '';
          syncModePanels();
          renderClauses();
          runQuery();
        }
      },
      refresh: function (nm) {
        m = nm;
        inv = buildInverseMap(m);
        buildTypeSelect();
        renderClauses();
        renderPresets();
        lastActiveKey = '';
        if (st.mode === 'faceted') runQuery({skipHistory: true});
        else renderPatternResults(st.pattern.lastResult);
      },
      unmount: function () {
        unmounted = true;
        document.removeEventListener('keydown', onDocKeydown);
      }
    };
  }
});

Cart.translator({name: 'Query this type', from: 'type', view: VIEW, priority: -1,
  doc: function (t) { return 'Filter ' + t + ' entities in Query'; },
  run: function (t, ctx) { ctx.navigate(VIEW, t, 'type'); }});
Cart.translator({name: 'Query this predicate', from: 'predicate', view: VIEW, priority: -1,
  doc: function (p) { return 'Find entities with ' + p + ' in Query'; },
  run: function (p, ctx) { ctx.navigate(VIEW, p, 'predicate'); }});
