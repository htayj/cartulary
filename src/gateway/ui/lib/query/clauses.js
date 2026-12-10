'use strict';
Cart.lib = Cart.lib || {};
var Q = Cart.lib.query = Cart.lib.query || {};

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

function parseAtom(tok) {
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
      var fv = parseAtom(toks[3]);
      f.value = fv && typeof fv === 'object' && 'literal' in fv ? fv.literal : fv;
    }
    return {filter: f};
  }
  if (head.charAt(0) === '?' && toks.length >= 2 && /^(?:=|!=|<=|>=|<|>|contains|contains-exact|prefix|prefix-exact|present|absent|missing)$/i.test(toks[1].value)) {
    var ff = {var: head, op: toks[1].value};
    if (toks.length >= 3) {
      var v2 = parseAtom(toks[2]);
      ff.value = v2 && typeof v2 === 'object' && 'literal' in v2 ? v2.literal : v2;
    }
    return {filter: ff};
  }
  if (toks.length !== 3) throw new Error('Triple clause [' + inner + '] expects [predicate subject object].');
  return {predicate: toks[0].value, subject: toks[1].value, object: parseAtom(toks[2])};
}

function parseBracketExpression(text, opts) {
  opts = opts || {};
  var orGroups = [];
  var curGroup = [];
  var i = 0, n = text.length;
  var pendingMod = null;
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
    if (end < 0) throw new Error(opts.unclosedError || 'Unclosed "[" in clause expression.');
    var cl = parseSingleBracket(text.slice(i + 1, end));
    if (pendingMod === 'not') cl = {not: [cl]};
    else if (pendingMod === 'optional') cl = {optional: [cl]};
    pendingMod = null;
    curGroup.push(cl);
    i = end + 1;
  }
  if (!curGroup.length) throw new Error(opts.emptyParsedError || 'No clauses found.');
  if (orGroups.length) {
    orGroups.push(curGroup.length === 1 ? curGroup[0] : {and: curGroup});
    return {or: orGroups};
  }
  return opts.unwrapSingle && curGroup.length === 1 ? curGroup[0] : curGroup;
}

function isJsonStart(text) {
  return text.charAt(0) === '{' || (text.charAt(0) === '[' && /^\[\s*[\{\[]/.test(text));
}

function parseClauseInput(raw) {
  var text = String(raw || '').trim();
  if (!text) throw new Error('Clause expression cannot be empty.');
  if (isJsonStart(text)) {
    try { return JSON.parse(text); } catch (e) { throw new Error('Invalid JSON clause: ' + e.message); }
  }
  return parseBracketExpression(text, {unwrapSingle: true});
}

function parsePatternInput(raw) {
  var text = String(raw || '').trim();
  if (!text) throw new Error('Enter JSON clauses or bracket patterns like [grants-intrinsic ?armor ?i] & [blocks-attack ?i ?atk].');
  if (isJsonStart(text)) {
    var parsed;
    try { parsed = JSON.parse(text); } catch (e) { throw new Error('Invalid JSON: ' + e.message); }
    if (parsed && !Array.isArray(parsed) && typeof parsed === 'object' && (parsed.clauses || parsed.where)) {
      return parsed;
    }
    return {clauses: parsed};
  }
  return {clauses: parseBracketExpression(text, {
    unwrapSingle: false,
    unclosedError: 'Unclosed "[" in pattern.',
    emptyParsedError: 'No clauses parsed.'
  })};
}

Q.clauses = {
  tokenizeBracket: tokenizeBracket,
  parseAtom: parseAtom,
  parseSingleBracket: parseSingleBracket,
  parseClauseInput: parseClauseInput,
  parsePatternInput: parsePatternInput
};
Cart.queryClauses = Q.clauses;
