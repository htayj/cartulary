'use strict';
var QV = Cart.queryView;
var parsePatternInput = Cart.lib.query.clauses.parsePatternInput;

var HISTORY_LIMIT = 15;
var savedByCluster = {};
var historyByCluster = {};
var histSeq = 0;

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
    if (!QV.isClauseActive(c)) return;
    var op = QV.normalizeOp(c.op);
    var opTok = op === 'eq' ? 'equals' : op;
    var pred = encodeURIComponent(c.predicate);
    if (QV.isUnaryOp(op)) {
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
  var op = QV.normalizeOp(safeDec(opRaw));
  var val = QV.isUnaryOp(op) ? '' : safeDec(valRaw);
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
  cap = cap || QV.GRAPH_SUBSET_CAP;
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

function getSavedState(clusterId) {
  return savedByCluster[clusterId] || (savedByCluster[clusterId] = freshState());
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
  (st.clauses || []).filter(QV.isClauseActive).forEach(function (c) {
    var op = QV.normalizeOp(c.op);
    if (QV.isUnaryOp(op)) parts.push(c.predicate + ' ' + op);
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
  var st = getSavedState(clusterId);
  st.mode = 'pattern';
  st.pattern = st.pattern || freshPatternState();
  if (patternText !== undefined) st.pattern.input = patternText;
}

Object.assign(QV, {
  HISTORY_LIMIT: HISTORY_LIMIT,
  encodeQueryHash: encodeQueryHash,
  decodeQueryHash: decodeQueryHash,
  buildShareUrl: buildShareUrl,
  buildGraphSubset: buildGraphSubset,
  freshPatternState: freshPatternState,
  freshState: freshState,
  getSavedState: getSavedState,
  cloneFacetedSpec: cloneFacetedSpec,
  formatHistTime: formatHistTime,
  facetedSummaryLabel: facetedSummaryLabel,
  patternSummaryLabel: patternSummaryLabel,
  parsePatternInput: parsePatternInput,
  buildPatternRequest: buildPatternRequest,
  recordHistory: recordHistory,
  getHistory: getHistory,
  clearHistory: clearHistory,
  openPatternForCluster: openPatternForCluster
});
