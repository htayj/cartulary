'use strict';
var S = Cart.store;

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
  return (m && typeof m.inverseMap === 'function') ? m.inverseMap() : new Map();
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
  return m && m.typeCounts
    ? m.typeCounts({excludeStubs: !!opts.excludeStubs, includeZeroSchema: true, includeAncestors: true, includeUntyped: true, sort: 'desc'})
    : {total: 0, types: []};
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

var QV = Cart.queryView = Cart.queryView || {};
Object.assign(QV, {
  OPERATORS: OPERATORS,
  PAGE_SIZE: PAGE_SIZE,
  GRAPH_SUBSET_CAP: GRAPH_SUBSET_CAP,
  normalizeOp: normalizeOp,
  isUnaryOp: isUnaryOp,
  slugFromQid: slugFromQid,
  toNumber: toNumber,
  boolVal: boolVal,
  formatScalar: formatScalar,
  buildInverseMap: buildInverseMap,
  typeCounts: typeCounts,
  resolvePredicateValues: resolvePredicateValues,
  availablePredicates: availablePredicates,
  valueSuggestions: valueSuggestions,
  isClauseActive: isClauseActive,
  evaluateQuery: evaluateQuery,
  formatTsv: formatTsv,
  formatJson: formatJson
});
