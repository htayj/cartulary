'use strict';
var d = Cart.dom, h = d.h, P = Cart.present, S = Cart.store;

var SHORT_MAX = 56;
var PROSE_PREDS = {
  'statement': 1, 'description': 1, 'rule-text': 1, 'rationale': 1,
  'failure-or-edge-cases': 1, 'identity-basis': 1, 'state-facets': 1,
  'notes': 1, 'comment': 1, 'summary': 1, 'invariant-statement': 1
};

function boolValue(v) {
  if (typeof v === 'boolean') return v;
  if (typeof v === 'string') {
    var s = v.trim().toLowerCase();
    if (s === 'true') return true;
    if (s === 'false') return false;
  }
  return null;
}

function isProsePredicate(pred) { return !!PROSE_PREDS[pred]; }

function absentTitle(f) {
  return 'Verified absent' + (f && f.source_ref ? ' — source: ' + f.source_ref : '');
}

function absentChip(f, opts) {
  opts = opts || {};
  var cls = 'attr-absent' + (opts['class'] ? ' ' + opts['class'] : '');
  return P(f, 'fact', {label: 'none (verified)', 'class': cls, title: absentTitle(f)});
}

function isShortScalarLiteral(f) {
  if (!f || !f.object || S.objectQid(f) !== null) return false;
  if (S.isAbsentFact(f)) return true;
  var v = f.object.literal;
  if (v === null || v === undefined) return true;
  if (typeof v === 'boolean' || typeof v === 'number') return true;
  if (typeof v === 'string') {
    if (v.indexOf('\n') >= 0 || v.indexOf('\r') >= 0) return false;
    return v.length <= SHORT_MAX;
  }
  try { return JSON.stringify(v).length <= 48; } catch (e) { return false; }
}

function formatScalar(v) {
  if (v === null || v === undefined) return '∅';
  if (typeof v === 'string') return v;
  if (typeof v === 'number' || typeof v === 'boolean') return String(v);
  return JSON.stringify(v);
}

function isWideScalar(v) {
  var text = formatScalar(v);
  if (text.length > 30) return true;
  if (text.length > 24 && /[:/_-]/.test(text)) return true;
  return false;
}

function literalFactsOf(m, qid) {
  return (m.factsAbout(qid) || []).filter(function (f) {
    return S.objectQid(f) === null && f.predicate !== 'anchored-in';
  });
}

function classify(facts) {
  var groups = new Map();
  var totalFacts = 0;
  var absentCount = 0;
  (facts || []).forEach(function (f) {
    if (!f || S.objectQid(f) !== null || f.predicate === 'anchored-in') return;
    totalFacts++;
    if (S.isAbsentFact(f)) absentCount++;
    var list = groups.get(f.predicate);
    if (!list) groups.set(f.predicate, list = []);
    list.push(f);
  });
  var scalars = [], bools = [], tags = [], prose = [];
  var compactPredicates = new Set();
  Array.from(groups.keys()).sort().forEach(function (pred) {
    var list = groups.get(pred);
    if (list.every(S.isAbsentFact)) {
      scalars.push({predicate: pred, fact: list[0], value: null, absent: true});
      compactPredicates.add(pred);
      return;
    }
    var allShort = list.every(isShortScalarLiteral);
    if (isProsePredicate(pred) || !allShort) {
      prose.push({predicate: pred, facts: list});
      return;
    }
    if (list.length === 1) {
      var lit = list[0].object ? list[0].object.literal : undefined;
      var bv = boolValue(lit);
      if (bv !== null) {
        bools.push({predicate: pred, fact: list[0], value: bv});
        compactPredicates.add(pred);
      } else {
        scalars.push({predicate: pred, fact: list[0], value: lit, absent: false});
        compactPredicates.add(pred);
      }
    } else {
      tags.push({predicate: pred, facts: list});
      compactPredicates.add(pred);
    }
  });
  return {
    scalars: scalars, bools: bools, tags: tags, prose: prose,
    compactCount: scalars.length + bools.length + tags.length,
    absentCount: absentCount,
    totalFacts: totalFacts, compactPredicates: compactPredicates
  };
}

function defaultFactNode(f, kind) {
  if (S.isAbsentFact(f)) return absentChip(f);
  var lit = f.object ? f.object.literal : undefined;
  if (kind === 'bool') {
    var b = boolValue(lit);
    return P(f, 'fact', {label: b ? 'true' : 'false', 'class': 'attr-bval', title: f.predicate + ': ' + (b ? 'true' : 'false')});
  }
  if (kind === 'tag') {
    return P(f, 'fact', {label: formatScalar(lit), 'class': 'attr-tag', title: f.predicate + ': ' + formatScalar(lit)});
  }
  if (kind === 'prose') {
    return P(f, 'fact', {label: formatScalar(lit), 'class': 'attr-prose-val'});
  }
  return P(f, 'fact', {label: formatScalar(lit), 'class': 'attr-val', title: f.predicate + ': ' + formatScalar(lit)});
}

function renderTagRow(entry, opts) {
  var renderVal = opts.renderValue || defaultFactNode;
  var maxTags = opts.maxTags || 0;
  var box = h('span', {'class': 'attr-tag-list'});
  var facts = entry.facts;
  function show(n) {
    d.clear(box);
    facts.slice(0, n).forEach(function (f) {
      d.add(box, h('span', {'class': 'attr-chip-wrap'}, renderVal(f, 'tag')));
    });
    if (facts.length > n) {
      d.add(box, h('button', {type: 'button', 'class': 'attr-more', onclick: function () { show(facts.length); }},
        '+' + (facts.length - n) + ' more'));
    }
  }
  show(maxTags > 0 && facts.length > maxTags ? maxTags : facts.length);
  return h('div', {'class': 'attr-tags-row', 'data-pred': entry.predicate},
    h('span', {'class': 'attr-k'}, P(entry.predicate, 'predicate')),
    box);
}

function render(classified, opts) {
  opts = opts || {};
  var renderVal = opts.renderValue || defaultFactNode;
  var includeProse = opts.includeProse !== false;
  var m = opts.m || null;
  var parts = [];
  if (classified.scalars.length) {
    parts.push(h('div', {'class': 'attr-grid'}, classified.scalars.map(function (item) {
      var def = opts.showCardinality && m ? m.predicateDef(item.predicate) : null;
      var isAbs = !!item.absent || S.isAbsentFact(item.fact);
      var wide = !isAbs && isWideScalar(item.value);
      return h('div', {'class': 'attr-cell' + (isAbs ? ' is-absent' : '') + (wide ? ' is-wide' : ''), 'data-pred': item.predicate},
        h('span', {'class': 'attr-k'}, P(item.predicate, 'predicate'), def && def.cardinality === 'single' ? h('span', {'class': 'mut'}, ' ¹') : null),
        h('span', {'class': 'attr-v'}, renderVal(item.fact, isAbs ? 'absent' : 'scalar')));
    })));
  }
  if (classified.bools.length) {
    parts.push(h('div', {'class': 'attr-bools'}, classified.bools.map(function (item) {
      var cls = 'attr-bool ' + (item.value ? 'is-true' : 'is-false');
      return h('span', {'class': cls, 'data-pred': item.predicate},
        h('span', {'class': 'attr-bmark', 'aria-hidden': 'true'}, item.value ? '✓' : '×'),
        P(item.predicate, 'predicate', {'class': 'attr-bk'}),
        h('span', {'class': 'attr-bv'}, renderVal(item.fact, 'bool')));
    })));
  }
  if (classified.tags.length) {
    parts.push(h('div', {'class': 'attr-tags'}, classified.tags.map(function (entry) {
      return renderTagRow(entry, opts);
    })));
  }
  if (includeProse && classified.prose.length) {
    parts.push(h('div', {'class': 'attr-prose'}, classified.prose.map(function (entry) {
      return h('div', {'class': 'attr-prose-row', 'data-pred': entry.predicate},
        h('span', {'class': 'attr-k'}, P(entry.predicate, 'predicate'), ': '),
        entry.facts.map(function (f, i) { return [i ? ' · ' : '', renderVal(f, 'prose')]; }));
    })));
  }
  if (!parts.length) return null;
  return h('div', {'class': 'attr-block' + (opts.dense ? ' dense' : '')}, parts);
}

Cart.attrs = {
  SHORT_MAX: SHORT_MAX, PROSE_PREDS: PROSE_PREDS,
  boolValue: boolValue, isProsePredicate: isProsePredicate, isShortScalarLiteral: isShortScalarLiteral,
  isWideScalar: isWideScalar,
  absentTitle: absentTitle, absentChip: absentChip,
  formatScalar: formatScalar, literalFactsOf: literalFactsOf, classify: classify, render: render
};
