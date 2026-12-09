'use strict';
var d = Cart.dom, h = d.h, P = Cart.present, S = Cart.store;

var SET_LIMIT = 3;
var INFERRED_LIMIT = 12;
var STACK_DEPTH = 3;
var INSPECTABLE = ['entity', 'fact', 'justification', 'anchor', 'predicate', 'type', 'cq', 'derivation', 'alignment', 'profile', 'finding'];
var live = {modify: false, showRetracted: false, instance: null};

function fold(items, render, limit) {
  limit = limit || SET_LIMIT;
  var box = h('span', {'class': 'fold'});
  function show(n) {
    d.clear(box);
    items.slice(0, n).forEach(function (x, i) { d.add(box, i ? h('span', {'class': 'sep'}, ', ') : null, render(x)); });
    if (items.length > n) {
      d.add(box, ', ', h('button', {type: 'button', 'class': 'linkish', onclick: function () { show(items.length); }}, '… ' + (items.length - n) + ' more'));
    }
  }
  show(limit);
  return box;
}

function kv(rows) {
  return h('div', {'class': 'kv'}, rows.filter(Boolean).map(function (r) {
    return [h('div', {'class': 'k'}, r[0]), h('div', {'class': 'v'}, r[1] === undefined || r[1] === null || r[1] === '' ? h('span', {'class': 'mut'}, '—') : r[1])];
  }));
}

function metaBadge(kind) { return h('span', {'class': 'meta meta-' + kind}, kind); }

function valueNode(f, opts) {
  opts = opts || {};
  var q = S.objectQid(f);
  var cls = (f.pending ? 'pending ' : '') + (S.isLive(f) || f.pending ? '' : 'retracted ') + (f.status === 'disputed' ? 'disputed ' : '') +
    (live.modify && f.id && S.isLive(f) ? 'modifiable' : '');
  if (S.isAbsentFact(f)) {
    var tip = Cart.attrs ? Cart.attrs.absentTitle(f) : ('Verified absent' + (f.source_ref ? ' — source: ' + f.source_ref : ''));
    var absVal = P(f, 'fact', {label: 'none (verified)', 'class': 'attr-absent', title: tip});
    return h('span', {'class': 'val ' + cls}, absVal,
      f.status && f.status !== 'active' && !f.pending ? h('span', {'class': 'mut'}, ' ' + f.status) : null);
  }
  var litLabel = opts.unquoted && Cart.attrs ? Cart.attrs.formatScalar(f.object.literal) : d.literalText(f.object.literal);
  var val = q ? P(q, 'entity') : P(f.object.literal, 'literal', {label: litLabel});
  var handle = f.id ? P(f, 'fact', {label: '•', title: 'fact ' + d.shortId(f.id) + ' (' + f.status + ')', 'class': 'fact-handle'}) : h('span', {'class': 'mut'}, '(pending)');
  return h('span', {'class': 'val ' + cls}, val, ' ', handle, f.status && f.status !== 'active' && !f.pending ? h('span', {'class': 'mut'}, ' ' + f.status) : null);
}

function factsByPredicate(facts) {
  var groups = new Map();
  facts.forEach(function (f) {
    var list = groups.get(f.predicate);
    if (!list) groups.set(f.predicate, list = []);
    list.push(f);
  });
  return Array.from(groups.keys()).sort().map(function (k) { return [k, groups.get(k)]; });
}

function openInverseInQuery(m, qid, sourcePredicate, cluster) {
  if (!Cart.shell || !Cart.shell.navigate) return;
  var e = m.entity(qid);
  var val = (e && e.slug && String(qid).indexOf(m.id + '#') === 0) ? e.slug : qid;
  var qs = 'w=' + encodeURIComponent(sourcePredicate) + ':equals:' + encodeURIComponent(val);
  Cart.shell.navigate('query', null, null, {cluster: cluster, clearFocus: true, query: qs});
}

function section(title, body, count) {
  return h('div', {'class': 'isec'}, h('div', {'class': 'isec-h'}, title, count !== undefined ? h('span', {'class': 'mut'}, ' (' + count + ')') : null), body);
}

function inspectEntity(m, qid, cluster) {
  var e = m.entity(qid);
  var own = m.entities.has(qid);
  var out = [];
  if (!e) {
    out.push(h('div', {'class': 'ihead'}, h('strong', null, qid), ' ', h('span', {'class': 'mut'}, 'not in this cluster or its imports')));
  } else {
    out.push(h('div', {'class': 'ihead'}, h('strong', {'class': 'ititle'}, e.canonical_name || e.slug), ' ', metaBadge(e.is_stub ? 'stub' : e.meta_kind),
      e.type ? [' type ', P(e.type, 'type')] : null, ' ', h('span', {'class': 'mut'}, e.qid)));
    out.push(kv([
      ['summary', e.summary], ['aliases', (e.aliases || []).join(', ')], ['created by', e.created_by],
      ['created', d.fmtDate(e.created_at)], own ? null : ['from', P(e.cluster, 'cluster')]
    ]));
  }
  var src = own ? m : (m.imports.get(String(qid).split('#')[0]) || m);
  var facts = src.factsAbout(qid).slice();
  var pending = own ? Cart.cmd.pendingFacts(cluster, qid) : [];
  var pendingRetract = Cart.cmd.pendingRetractions(cluster);
  if (live.showRetracted) facts = facts.concat(src.retractedBySubject.get(qid) || []);
  var allFacts = facts.concat(pending);
  var classified = Cart.attrs ? Cart.attrs.classify(allFacts) : null;
  var useCompact = !!(classified && (classified.compactCount >= 2 || classified.tags.length > 0 || classified.bools.length > 0 || classified.absentCount > 0));
  var compactNode = useCompact ? Cart.attrs.render(classified, {
    m: m, showCardinality: true, includeProse: false,
    renderValue: function (f) {
      var n = valueNode(f, {unquoted: true});
      if (f.id && pendingRetract.has(f.id)) n.classList.add('pending', 'retracted');
      return n;
    }
  }) : null;
  var tableFacts = useCompact ? allFacts.filter(function (f) {
    return S.objectQid(f) !== null || !classified.compactPredicates.has(f.predicate);
  }) : allFacts;
  var rows = factsByPredicate(tableFacts).map(function (pair) {
    var def = m.predicateDef(pair[0]);
    return h('tr', null, h('td', null, P(pair[0], 'predicate'), def && def.cardinality === 'single' ? h('span', {'class': 'mut'}, ' ¹') : null),
      h('td', null, fold(pair[1], function (f) {
        var n = valueNode(f);
        if (f.id && pendingRetract.has(f.id)) n.classList.add('pending', 'retracted');
        return n;
      })));
  });
  var factsBody = (compactNode || rows.length)
    ? h('div', {'class': 'ifacts-wrap'}, compactNode, rows.length ? h('table', {'class': 'grid facts'}, h('tbody', null, rows)) : null)
    : h('p', {'class': 'mut'}, 'No live facts.');
  out.push(section('Facts', factsBody, facts.length));
  var inferred = src.inferredInverseFacts ? src.inferredInverseFacts(qid) : [];
  if (inferred.length) {
    var invGroups = factsByPredicate(inferred);
    var queryAvail = !Cart.shell || !Cart.shell.isEnabled || Cart.shell.isEnabled('query');
    var invRows = invGroups.map(function (pair) {
      var pred = pair[0], items = pair[1];
      var srcPreds = [];
      items.forEach(function (it) { if (srcPreds.indexOf(it.sourcePredicate) < 0) srcPreds.push(it.sourcePredicate); });
      var shown = items.slice(0, INFERRED_LIMIT);
      var vals = [];
      shown.forEach(function (it, i) {
        if (i) vals.push(h('span', {'class': 'sep'}, ', '));
        vals.push(h('span', {'class': 'val inferred-val'},
          P(it.target, 'entity'), ' ',
          P(it.sourceFact, 'fact', {label: '•', 'class': 'fact-handle',
            title: 'inferred from ' + src.label(it.target) + ' ' + it.sourcePredicate + ' ' + src.label(qid)})));
      });
      if (items.length > INFERRED_LIMIT) {
        var extra = items.length - INFERRED_LIMIT;
        vals.push(h('span', {'class': 'mut inv-more'}, ' … +' + extra + ' more '));
        if (queryAvail && srcPreds.length) {
          vals.push(h('button', {
            type: 'button', 'class': 'linkish inv-query-link',
            title: 'Open all ' + items.length + ' entities with ' + srcPreds[0] + ' = ' + src.label(qid) + ' in Query',
            onclick: function () { openInverseInQuery(src, qid, srcPreds[0], cluster); }
          }, '→ open in Query'));
        }
      }
      return h('tr', {'class': 'inferred-row'},
        h('td', null, P(pred, 'predicate'), ' ',
          h('span', {'class': 'inv-badge mut', title: 'Inferred inverse of ' + srcPreds.join(', ')}, '(inverse)')),
        h('td', null, h('span', {'class': 'fold'}, vals)));
    });
    out.push(section('Inferred inverses', h('table', {'class': 'grid facts inferred-table'}, h('tbody', null, invRows)), inferred.length));
  }
  var rel = e && Cart.relprose ? Cart.relprose.prose(src, qid) : null;
  if (rel && rel.node) out.push(section('Relations (reading)', h('div', {'class': 'irel'}, rel.node), rel.lines.length || undefined));
  if (own && e) {
    var isSourceCatalog = (m.layer || (m.cluster && m.cluster.layer_kind)) === 'source-catalog';
    var status = m.facetStatus(qid).filter(function (s) { return isSourceCatalog || s.source !== 'pillar'; });
    if (status.length) {
      out.push(section('Facets', h('div', {'class': 'facets'}, status.map(function (s) {
        var note = s.verifiedNone
          ? h('span', {'class': 'attr-absent', title: s.facts[0] && Cart.attrs ? Cart.attrs.absentTitle(s.facts[0]) : 'Verified absent'}, 'none (verified)')
          : (s.taxonomyRoot ? h('span', {'class': 'mut'}, 'taxonomy root')
            : (s.via && s.via !== s.facet ? h('span', {'class': 'mut'}, 'via ' + s.via) : null));
        return h('div', {'class': 'facet ' + (s.satisfied ? 'ok' : 'missing') + (s.verifiedNone ? ' verified-none' : '')}, s.satisfied ? '✓ ' : '✕ ',
          s.satisfied ? h('span', null, s.facet, note ? [' ', note] : null)
            : P({qid: qid, predicate: s.alternatives[0], cluster: cluster}, 'missing-facet', {label: s.alternatives.join(' | ')}),
          h('span', {'class': 'mut'}, ' ' + s.source + (s.reported ? '' : ' (not reported)')));
      }))));
    }
  }
  var incoming = src.byObject.get(qid) || [];
  out.push(section('Incoming (backlinks)', incoming.length ? h('table', {'class': 'grid'}, h('tbody', null,
    factsByPredicate(incoming).map(function (pair) {
      return h('tr', null, h('td', null, P(pair[0], 'predicate')), h('td', null, fold(pair[1], function (f) {
        return h('span', null, P(f.subject, 'entity'), ' ', P(f, 'fact', {label: '•', 'class': 'fact-handle'}));
      })));
    }))) : h('p', {'class': 'mut'}, 'None.'), incoming.length));
  var anchors = src.anchorsOfEntity(qid);
  if (anchors.length) out.push(section('Anchors', fold(anchors, function (a) { return a.missing ? h('span', {'class': 'mut'}, a.anchor_key + ' (unknown)') : P(a, 'anchor'); }, 6), anchors.length));
  var findings = m.findingsBySubject.get(qid) || [];
  if (findings.length) out.push(section('Findings', h('ul', {'class': 'plain'}, findings.map(function (f) {
    return h('li', null, P(f, 'finding', {label: f.kind}), ' ', d.pill(f.severity, f.severity));
  })), findings.length));
  var al = m.alignmentsOf(qid), dv = m.derivationsOf(qid);
  if (al.length) out.push(section('Alignments', h('ul', {'class': 'plain'}, al.map(function (a) { return h('li', null, P(a, 'alignment')); })), al.length));
  if (dv.length) out.push(section('Derivations', h('ul', {'class': 'plain'}, dv.map(function (x) {
    return h('li', null, P(x, 'derivation'), ' ', d.pill(x.status, x.status === 'active' ? 'ok' : 'advisory'));
  })), dv.length));
  return out;
}

function justTree(m, factId, depth, seen) {
  var js = m.justsByFact.get(factId) || [];
  if (!js.length) return h('span', {'class': 'mut'}, 'no justifications');
  return h('ul', {'class': 'tree'}, js.map(function (j) {
    return h('li', null, P(j, 'justification'), depth > 0 ? h('ul', {'class': 'tree'}, (j.antecedents || []).map(function (a) {
      var f = m.facts.get(a);
      if (!f) return h('li', {'class': 'mut'}, a);
      var shared = seen.has(a);
      seen.add(a);
      return h('li', {'class': S.isLive(f) ? '' : 'retracted'}, P(f, 'fact'), ' ', h('span', {'class': 'mut'}, f.status), shared ? h('span', {'class': 'mut'}, ' ⎘ shared') : null,
        !shared && depth > 1 ? justTree(m, a, depth - 1, seen) : null);
    })) : null);
  }));
}

function inspectFact(m, f, cluster) {
  var q = S.objectQid(f);
  var isAbs = S.isAbsentFact(f);
  var consequents = m.consequents.get(f.id) || [];
  var objNode = isAbs
    ? P(f, 'fact', {label: 'none (verified)', 'class': 'attr-absent', title: Cart.attrs ? Cart.attrs.absentTitle(f) : 'Verified absent'})
    : (q ? P(q, 'entity') : P(f.object.literal, 'literal', {label: d.literalText(f.object.literal)}));
  return [
    h('div', {'class': 'ihead'}, h('strong', null, 'fact ' + d.shortId(f.id)), ' ', d.pill(f.status, S.isLive(f) ? (f.status === 'disputed' ? 'bad' : 'ok') : 'advisory'),
      S.isLive(f) ? [' ', d.button('Retract…', function () { Cart.cmd.retractFact(cluster, f); })] : null),
    h('div', {'class': 'fact-line'}, P(f.subject, 'entity'), ' —', P(f.predicate, 'predicate'), '→ ', objNode),
    kv([['id', f.id], ['asserted by', f.asserted_by], ['source_ref', f.source_ref], ['confidence', String(f.confidence)],
      isAbs ? ['verified absent', 'true'] : ['datatype', f.object && f.object.datatype],
      ['anchors', fold(m.anchorsOfFact(f), function (a) { return P(a, 'anchor'); })],
      ['created', d.fmtDate(f.created_at)], ['retracted', d.fmtDate(f.retracted_at)],
      ['retraction cause', f.retraction_cause ? (m.facts.get(f.retraction_cause) ? P(m.facts.get(f.retraction_cause), 'fact') : f.retraction_cause) : null]]),
    section('Justifications (depth 2)', justTree(m, f.id, 2, new Set([f.id]))),
    section('Consequents', consequents.length ? fold(consequents.map(function (id) { return m.facts.get(id); }).filter(Boolean), function (c) { return P(c, 'fact'); }, 6)
      : h('span', {'class': 'mut'}, 'none'), consequents.length)
  ];
}

function inspectJustification(m, j) {
  var f = m.facts.get(j.fact_id);
  var disabled = !!(j.detail && j.detail.disabled === true);
  var src = (j.detail && j.detail.source_ref) || (j.support === 'source' && f && f.source_ref) || null;
  var mnemonic = j.rule_name || (src ? (j.support ? j.support + ':' : '') + src : j.support) || null;
  return [
    h('div', {'class': 'ihead'}, h('strong', null, 'justification ' + d.shortId(j.id)), ' ',
      d.pill(j.support), disabled ? [' ', d.pill('disabled', 'advisory')] : null),
    kv([['supports', f ? P(f, 'fact') : j.fact_id], ['mnemonic', mnemonic], ['rule', j.rule_name],
      disabled && j.detail.disabled_reason ? ['disabled reason', j.detail.disabled_reason] : null,
      ['created', d.fmtDate(j.created_at)]]),
    section('Antecedents', (j.antecedents || []).length ? h('ul', {'class': 'plain'}, j.antecedents.map(function (a) {
      var af = m.facts.get(a);
      if (af) return h('li', {'class': S.isLive(af) ? '' : 'retracted'}, P(af, 'fact'), ' ', h('span', {'class': 'mut'}, af.status));
      if (/^gate:/.test(a)) return h('li', null, 'gate ', P(a.slice(5), 'cluster'));
      return h('li', {'class': 'mut'}, a);
    })) : h('span', {'class': 'mut'}, 'premise (no antecedents)'), (j.antecedents || []).length),
    j.detail ? d.raw('detail', j.detail) : null
  ];
}

function inspectAnchor(m, a, cluster) {
  var ents = m.entitiesAnchoredIn(a.anchor_key);
  var citing = [];
  m.facts.forEach(function (f) { if ((f.anchor_ids || []).indexOf(a.id) >= 0) citing.push(f); });
  return [
    h('div', {'class': 'ihead'}, h('strong', null, a.title || a.anchor_key), ' ', d.pill(a.coverage_status, a.coverage_status === 'cataloged' ? 'ok' : 'advisory'),
      a.coverage_status === 'uncataloged' && m.layer === 'source-catalog' ? [' ', d.button('Mark out of scope…', function () {
        Cart.ui.form('Mark ' + a.anchor_key + ' out of scope', [{name: 'rationale', label: 'Rationale', type: 'textarea', required: true, minLength: 20}], {ok: 'Mark'})
          .then(function (v) { if (v) return Cart.cmd.markOutOfScope(cluster, [a.anchor_key], v.rationale.trim()); });
      })] : null),
    kv([['key', a.anchor_key], ['kind', a.kind], ['locator', a.locator], ['scope rationale', a.scope_rationale]]),
    section('Entities anchored in it', ents.length ? fold(ents, function (q) { return P(q, 'entity'); }, 8) : h('span', {'class': 'mut'}, 'none'), ents.length),
    section('Facts citing it', citing.length ? fold(citing, function (f) { return P(f, 'fact'); }, 6) : h('span', {'class': 'mut'}, 'none'), citing.length)
  ];
}

function inspectPredicate(m, slug) {
  var def = m.predicateDef(slug);
  var facts = m.byPredicate.get(slug) || [];
  var rows = def ? [
    ['cardinality', def.cardinality],
    ['value kind', def.value_kind],
    def.literal_datatype ? ['literal datatype', def.literal_datatype] : null,
    def.domain_types && def.domain_types.length ? ['domain types', fold(def.domain_types, function (t) { return P(t, 'type'); }, 8)] : null,
    def.range_types && def.range_types.length ? ['range types', fold(def.range_types, function (t) { return P(t, 'type'); }, 8)] : null,
    def.allowed_values && def.allowed_values.length ? ['allowed values', fold(def.allowed_values, function (v) { return h('code', null, String(v)); }, 12)] : null,
    def.unique ? ['unique', 'true'] : null,
    def.read_only ? ['read only', 'true'] : null,
    def.default_value !== undefined && def.default_value !== null
      ? ['default value', h('code', null, typeof def.default_value === 'object' ? JSON.stringify(def.default_value) : String(def.default_value))] : null,
    ['inverse', def.inverse ? P(def.inverse, 'predicate') : null],
    ['description', def.description]
  ] : null;
  return [
    h('div', {'class': 'ihead'}, h('strong', null, slug), ' ', h('span', {'class': 'mut'}, 'predicate')),
    def ? kv(rows) : h('p', {'class': 'mut'}, 'No predicate-def in this cluster.'),
    section('Facts', d.more(facts, 50, function (f) { return h('li', null, P(f, 'fact')); }, h('ul', {'class': 'plain'})), facts.length)
  ];
}

function inspectType(m, type) {
  var card = m.schema.get(type);
  var ents = [];
  m.entities.forEach(function (e) { if (e.type && m.typeAncestors(e.type).indexOf(type) >= 0) ents.push(e.qid); });
  return [
    h('div', {'class': 'ihead'}, h('strong', null, type), ' ', h('span', {'class': 'mut'}, 'type'), card ? [' ', metaBadge(card.meta_kind)] : null),
    kv([['ancestors', m.typeAncestors(type).slice(1).map(function (t, i) { return [i ? ' → ' : '', P(t, 'type')]; })],
      ['expected', fold(m.expectedPredicates(type), function (p) { return P(p, 'predicate'); }, 8)]]),
    section('Entities', ents.length ? fold(ents.sort(), function (q) { return P(q, 'entity'); }, 12) : h('span', {'class': 'mut'}, 'none'), ents.length)
  ];
}

function inspectGeneric(m, obj, type) {
  var rows = Object.keys(obj).filter(function (k) { return k !== 'record'; }).map(function (k) {
    var v = obj[k];
    var node;
    if (Array.isArray(v) && v.every(function (x) { return typeof x === 'string' && x.indexOf('#') > 0; })) {
      node = v.length ? fold(v, function (q) { return P(q, 'entity'); }, 6) : '';
    } else if (typeof v === 'string' && v.indexOf('#') > 0 && m.entity(v)) {
      node = P(v, 'entity');
    } else if (v !== null && typeof v === 'object') {
      node = h('code', null, JSON.stringify(v));
    } else {
      node = v === null || v === undefined ? '' : String(v);
    }
    return [k, node];
  });
  return [h('div', {'class': 'ihead'}, h('strong', null, Cart.presentation.describe(obj, type)), ' ', h('span', {'class': 'mut'}, type)), kv(rows)];
}

function inspect(m, item, cluster) {
  switch (item.type) {
    case 'entity': case 'stub': return inspectEntity(m, item.obj, cluster);
    case 'fact': return inspectFact(m, item.obj, cluster);
    case 'justification': return inspectJustification(m, item.obj);
    case 'anchor': return inspectAnchor(m, item.obj, cluster);
    case 'predicate': return inspectPredicate(m, item.obj);
    case 'type': return inspectType(m, item.obj);
    default: return inspectGeneric(m, item.obj, item.type);
  }
}

function modifyFact(cluster, m, f) {
  var def = m.predicateDef(f.predicate);
  var isEntity = !!S.objectQid(f);
  var single = def && def.cardinality === 'single';
  var dt = def && def.literal_datatype ? def.literal_datatype : undefined;
  var valueField = {
    name: 'value', label: 'New value',
    value: S.isAbsentFact(f) ? '' : (isEntity ? S.objectQid(f) : String(f.object.literal)),
    required: true, accept: isEntity ? 'entity' : null
  };
  if (!isEntity && def && def.allowed_values && def.allowed_values.length) {
    valueField.type = 'select';
    valueField.options = def.allowed_values;
  } else if (!isEntity && dt === 'boolean') {
    valueField.type = 'select';
    valueField.options = ['true', 'false'];
  }
  return Cart.ui.form('Modify ' + f.predicate + ' of ' + m.label(f.subject), [
    valueField,
    {name: 'kind', label: 'Value kind', type: 'select', value: isEntity ? 'entity' : 'literal', options: ['entity', 'literal']},
    {name: 'retract', label: 'Retract old value', type: 'checkbox', value: true,
      hint: single ? 'Single-valued predicate: keeping the old value makes the new one a single-valued-contradiction.' : 'Multi-valued: unchecking keeps both values.'},
    {name: 'reason', label: 'Reason', type: 'textarea', value: '', hint: 'Recorded on the untell.'}
  ], {
    intro: 'Replace value atomically via mutate (untell + tell in one commit).',
    ok: 'Replace',
    validate: function (v) {
      if (v.retract && !v.reason.trim()) return 'A reason is required to retract the old value.';
      try { Cart.cmd.objectFor(v.kind, v.value, v.kind === 'literal' ? dt : undefined); }
      catch (e) { return e.message; }
      return null;
    }
  }).then(function (v) {
    if (!v) return null;
    var fact = {subject: f.subject, predicate: f.predicate, object: Cart.cmd.objectFor(v.kind, v.value, v.kind === 'literal' ? dt : undefined)};
    var payload = {facts: [fact]};
    if (v.retract) payload.untells = [{fact_id: f.id, reason: v.reason.trim()}];
    if (m && typeof m.version === 'number') payload.expected_version = m.version;
    return Cart.cmd.mutate(cluster, payload, {view: 'inspector', label: 'modify ' + f.predicate});
  });
}

function itemKey(item) { return Cart.shell.focusKey(item.obj, item.type) || ('obj:' + Cart.presentation.describe(item.obj, item.type)); }

Cart.registerView({
  id: 'inspector', label: 'Inspector', order: 60, needs: ['jsonl'],
  mount: function (el, ctx) {
    var m = ctx.model;
    var stack = [];
    var history = [];
    var beside = null;
    var histEl = h('div', {'class': 'ihist', role: 'list'});
    var panesEl = h('div', {'class': 'istack'});
    var modifyBtn = d.button('Modify', function () { live.modify = !live.modify; render(); }, {'aria-pressed': 'false'});
    var retractedBox = h('input', {type: 'checkbox', checked: live.showRetracted, onchange: function () { live.showRetracted = retractedBox.checked; render(); }});
    var lookup = h('input', {placeholder: 'qid, slug, or fact id', size: 22, 'aria-label': 'Inspect by id'});
    lookup.addEventListener('keydown', function (ev) {
      if (ev.key !== 'Enter') return;
      var v = lookup.value.trim();
      if (!v) return;
      var hit = null;
      if (m.facts.has(v)) hit = {obj: m.facts.get(v), type: 'fact'};
      else if (m.entity(v)) hit = {obj: v, type: 'entity'};
      else if (m.entity(m.id + '#' + v)) hit = {obj: m.id + '#' + v, type: 'entity'};
      else {
        var lower = v.toLowerCase();
        m.entities.forEach(function (e) { if (!hit && ((e.canonical_name || '').toLowerCase() === lower || (e.aliases || []).some(function (a) { return a.toLowerCase() === lower; }))) hit = {obj: e.qid, type: 'entity'}; });
      }
      if (hit) ctx.navigate('inspector', hit.obj, hit.type);
      else Cart.toast('Not found', v, 'warn');
    });

    function remember(item) {
      var key = itemKey(item);
      history = history.filter(function (x) { return itemKey(x) !== key; });
      history.unshift(item);
      if (history.length > 60) history.length = 60;
    }

    function push(item) {
      var key = itemKey(item);
      if (stack.length && itemKey(stack[stack.length - 1]) === key) stack[stack.length - 1] = item;
      else {
        stack = stack.filter(function (x) { return itemKey(x) !== key; });
        stack.push(item);
        if (stack.length > STACK_DEPTH) stack.shift();
      }
      remember(item);
      render();
    }

    function renderHistory() {
      d.replace(histEl, history.length ? history.map(function (item, i) {
        return h('div', {'class': 'ihist-row' + (i === 0 ? ' top' : ''), role: 'listitem'}, i === 0 ? '▸ ' : '  ',
          P(item.obj, item.type, {label: Cart.presentation.describe(item.obj, item.type)}));
      }) : h('p', {'class': 'mut'}, 'Inspect something: click any presentation.'));
    }

    function paneFor(item, label, cls) {
      var body;
      try { body = inspect(m, item, ctx.cluster); } catch (e) { body = d.fail(e); setTimeout(function () { throw e; }); }
      return h('section', {'class': 'ipane ' + cls, 'aria-label': label},
        h('div', {'class': 'ipane-h'}, h('span', {'class': 'mut'}, label + ' · '), P(item.obj, item.type, {label: item.type + ' ' + Cart.presentation.describe(item.obj, item.type)}),
          cls === 'beside' ? [' ', d.button('×', function () { beside = null; render(); }, {'aria-label': 'Close beside pane'})] : null),
        h('div', {'class': 'ipane-b'}, body));
    }

    function render() {
      modifyBtn.setAttribute('aria-pressed', String(live.modify));
      modifyBtn.classList.toggle('primary', live.modify);
      el.classList.toggle('modify-mode', live.modify);
      renderHistory();
      d.clear(panesEl);
      if (!stack.length) {
        d.add(panesEl, h('div', {'class': 'ipane current'}, h('p', {'class': 'mut'}, 'Nothing inspected yet. Pick an entity:'),
          d.more(m.sortedEntities().filter(function (e) { return !e.is_stub; }), 40, function (e) { return h('div', null, P(e.qid, 'entity'), ' ', metaBadge(e.meta_kind)); })));
        return;
      }
      var labels = ['older', 'previous', 'current'];
      var offset = STACK_DEPTH - stack.length;
      stack.forEach(function (item, i) {
        var isCurrent = i === stack.length - 1;
        var node = paneFor(item, labels[offset + i], isCurrent ? 'current' : 'old');
        if (isCurrent && beside) d.add(panesEl, h('div', {'class': 'ibeside'}, node, paneFor(beside, 'beside', 'beside')));
        else d.add(panesEl, node);
      });
    }

    function refocus(obj, type) { push({obj: obj, type: type}); }

    live.instance = {
      beside: function (obj, type) { beside = {obj: obj, type: type}; remember(beside); render(); }
    };

    d.replace(el, h('div', {'class': 'inspector'},
      h('aside', {'class': 'iside'}, h('div', {'class': 'isec-h'}, 'History'), histEl,
        h('div', {'class': 'bar'}, d.button('Clear', function () { history = []; stack = []; beside = null; render(); }),
          d.button('DeCache', function () { ctx.refresh(); }, {title: 'Drop cached export and findings, reload'}))),
      h('div', {'class': 'imain'},
        h('div', {'class': 'bar'}, lookup, modifyBtn, d.field('show retracted', retractedBox),
          h('span', {'class': 'mut'}, ' cluster ' + m.id + ' v' + m.version)),
        panesEl)));
    if (ctx.focus) push({obj: ctx.focus.obj, type: ctx.focus.type});
    else render();

    return {
      focus: refocus,
      refresh: function (nm) {
        m = nm;
        var re = function (item) {
          var key = Cart.shell.focusKey(item.obj, item.type);
          var r = key ? Cart.shell.resolveFocus(m, key) : null;
          return r ? {obj: r.obj, type: r.type} : item;
        };
        stack = stack.map(re); history = history.map(re); if (beside) beside = re(beside);
        render();
      },
      unmount: function () { live.instance = null; }
    };
  }
});

INSPECTABLE.forEach(function (type) {
  Cart.translator({name: 'Inspect', from: type, gesture: 'left', view: 'inspector', priority: 1,
    doc: function (o) { return 'Inspect ' + Cart.presentation.describe(o, type); },
    run: function (o, ctx, p) { ctx.navigate('inspector', o, p ? p.type : type); }});
  Cart.translator({name: 'Inspect beside', from: type, gesture: 'middle', view: 'inspector',
    test: function (o, ctx) { return ctx.view === 'inspector' && !!live.instance; },
    priority: 5, doc: 'Inspect in a pane beside the current one',
    run: function (o, ctx, p) { live.instance.beside(o, p ? p.type : type); }});
});

Cart.translator({name: 'Modify value…', from: 'fact', gesture: 'left', view: 'inspector', priority: 10,
  test: function (f, ctx) { return live.modify && ctx.view === 'inspector' && !!f.id && S.isLive(f); },
  doc: 'Replace this value atomically (mutate)',
  run: function (f, ctx) { return modifyFact(ctx.cluster, ctx.model, f); }});

Cart.translator({name: 'Modify value…', from: 'fact', view: 'inspector', priority: -2,
  test: function (f, ctx) { return !!f.id && S.isLive(f) && !!ctx.model && ctx.model.facts.has(f.id); },
  run: function (f, ctx) { return modifyFact(ctx.cluster, ctx.model, f); }});
