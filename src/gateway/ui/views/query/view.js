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

var savedByCluster = {};
var dlSeq = 0;

function freshState() {
  return {
    type: '',
    search: '',
    clauses: [{predicate: '', op: 'eq', value: ''}],
    sort: 'name:asc',
    excludeStubs: false
  };
}

Cart.queryView = {
  OPERATORS: OPERATORS,
  PAGE_SIZE: PAGE_SIZE,
  GRAPH_SUBSET_CAP: GRAPH_SUBSET_CAP,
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
  formatJson: formatJson
};

Cart.registerView({
  id: VIEW, label: 'Query', group: 'explore', order: 25, needs: ['jsonl'],
  mount: function (el, ctx) {
    var m = ctx.model;
    var inv = buildInverseMap(m);
    var st = savedByCluster[m.id] || (savedByCluster[m.id] = freshState());
    if (!st.clauses || !st.clauses.length) st.clauses = [{predicate: '', op: 'eq', value: ''}];

    function applyDecoded(decoded) {
      if (!decoded) return false;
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
        st.type = ctx.focus.obj;
      } else if (ctx.focus.type === 'predicate' && typeof ctx.focus.obj === 'string') {
        st.clauses = [{predicate: ctx.focus.obj, op: 'present', value: ''}];
      }
    }

    var shownLimit = PAGE_SIZE;
    var lastResult = null;
    var lastActiveKey = '';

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
    var resultsEl = h('div', {'class': 'q-results'});

    var compassEnabled = !!(ctx.isEnabled && ctx.isEnabled('compass'));
    var graphEnabled = !ctx.isEnabled || !!ctx.isEnabled('graph');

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

    function renderRow(row, activePreds) {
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
      return h('tr', {'data-qid': row.qid}, entityCell, typeCell, dynCells, sumCell);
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
      if (!res.totalMatches) {
        d.add(resultsEl, h('p', {'class': 'mut q-empty'}, 'No entities match the current filters.'));
        return;
      }
      var preds = res.activePredicates;
      var thead = h('thead', null, h('tr', null,
        h('th', null, 'Entity'),
        h('th', null, 'Type'),
        preds.map(function (p) { return h('th', {'class': 'q-pred-th'}, P(p, 'predicate')); }),
        h('th', null, 'Summary')));
      var tbody = h('tbody', null, res.rows.map(function (row) { return renderRow(row, preds); }));
      d.add(resultsEl, h('div', {'class': 'q-table-wrap'}, h('table', {'class': 'grid q-table'}, thead, tbody)));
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
      if (!(opts && opts.skipHash) && ctx.setHashQuery) {
        ctx.setHashQuery(encodeQueryHash(st));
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

    var builderCard = h('div', {'class': 'card q-builder'},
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

    d.replace(el, h('div', {'class': 'query-view'}, builderCard, resultsEl));
    buildTypeSelect();
    renderClauses();
    renderPresets();
    buildSortSelect([]);
    runQuery();

    return {
      onQuery: function (qs) {
        if (applyDecoded(decodeQueryHash(qs))) {
          searchInput.value = st.search;
          stubChk.checked = !!st.excludeStubs;
          shownLimit = PAGE_SIZE;
          lastActiveKey = '';
          buildTypeSelect();
          renderClauses();
          runQuery({skipHash: true});
        }
      },
      focus: function (obj, type) {
        if (type === 'type' && typeof obj === 'string') {
          st.type = obj;
          shownLimit = PAGE_SIZE;
          buildTypeSelect();
          renderClauses();
          runQuery();
        } else if (type === 'predicate' && typeof obj === 'string') {
          st.clauses = [{predicate: obj, op: 'present', value: ''}];
          shownLimit = PAGE_SIZE;
          lastActiveKey = '';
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
        runQuery();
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
