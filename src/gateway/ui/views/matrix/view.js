'use strict';
var d = Cart.dom, h = d.h, P = Cart.present, S = Cart.store, F = Cart.forms;

var PAGE = 250;
var LARGE_MATRIX_THRESHOLD = 120;
var LARGE_MATRIX_CAP = 80;
var ADJ_GUARD_CAP = 40;
var PALETTE = 8;
var MAX_COMPARE = 8;
var MODES = [['completeness', 'Facet completeness'], ['adjacency', 'Adjacency'], ['compare', 'Compare pinned']];
var live = {instance: null};

function typeCounts(m, opts) {
  opts = opts || {};
  var counts = new Map();
  var total = 0;
  if (m && m.entities) {
    m.entities.forEach(function (e) {
      if (e.is_stub) return;
      if (opts.meta && e.meta_kind !== opts.meta) return;
      total++;
      if (!e.type) return;
      var seen = {};
      var lineage = m.typeAncestors ? m.typeAncestors(e.type) : [e.type];
      lineage.forEach(function (t) {
        if (!t || seen[t]) return;
        seen[t] = 1;
        counts.set(t, (counts.get(t) || 0) + 1);
      });
    });
  }
  var types = Array.from(counts.keys()).sort(function (a, b) {
    var da = counts.get(a), db = counts.get(b);
    return (da - db) || (a < b ? -1 : a > b ? 1 : 0);
  }).map(function (t) { return {type: t, count: counts.get(t)}; });
  return {total: total, types: types};
}

function matchesSearch(m, e, query) {
  var needle = String(query || '').trim().toLowerCase();
  if (!needle) return true;
  if (e.qid && e.qid.toLowerCase().indexOf(needle) >= 0) return true;
  if (e.slug && e.slug.toLowerCase().indexOf(needle) >= 0) return true;
  if (e.canonical_name && e.canonical_name.toLowerCase().indexOf(needle) >= 0) return true;
  if (e.type && e.type.toLowerCase().indexOf(needle) >= 0) return true;
  if (Array.isArray(e.aliases) && e.aliases.some(function (a) { return String(a).toLowerCase().indexOf(needle) >= 0; })) return true;
  return false;
}

function applyLargeMatrixGuard(items, opts) {
  opts = opts || {};
  var threshold = opts.threshold || LARGE_MATRIX_THRESHOLD;
  var cap = opts.cap || LARGE_MATRIX_CAP;
  var total = items.length;
  if (opts.showAll || opts.typeFilter || opts.searchFilter || opts.pinnedFilter || total <= threshold) {
    return {items: items, guarded: false, total: total, shown: total};
  }
  var kept = items.slice(0, cap);
  return {items: kept, guarded: true, total: total, shown: kept.length};
}

function pickKey(p) { return p.qid + '\u0000' + p.predicate; }

function facetColumns(m, qids) {
  var order = [];
  var seen = {};
  var pillarOrder = {};
  S.PILLARS.forEach(function (k, i) { (S.PILLAR_FACETS[k] || []).forEach(function (alts, j) { pillarOrder[alts[0]] = i * 10 + j; }); });
  qids.forEach(function (q) {
    m.facetStatus(q).forEach(function (s) {
      if (s.source === 'schema' && s.duplicatesPillar) return;
      if (seen[s.facet]) return;
      seen[s.facet] = {facet: s.facet, alternatives: s.alternatives, source: s.source};
      order.push(seen[s.facet]);
    });
  });
  return order.sort(function (a, b) {
    var pa = a.source === 'pillar' ? pillarOrder[a.facet] : 1000, pb = b.source === 'pillar' ? pillarOrder[b.facet] : 1000;
    return (pa - pb) || (a.facet < b.facet ? -1 : a.facet > b.facet ? 1 : 0);
  });
}

function statusMap(m, qid) {
  var map = {};
  m.facetStatus(qid).forEach(function (s) { if (!(s.source === 'schema' && s.duplicatesPillar)) map[s.facet] = s; });
  return map;
}

function hashIndex(list, x) { var i = list.indexOf(x); return i < 0 ? 0 : i % PALETTE; }

var PRED_GLYPHS = {'supertype': ['▷', 'is-a'], 'is-a': ['▷', 'is-a'], 'owned-by': ['━', 'owns'], 'mutates': ['✎', 'mutates'],
  'applies-to': ['§', 'constrains'], 'typed-inputs': ['→', 'uses']};
var GLYPH_LEGEND = [['▷', 'is-a'], ['◆', 'contains / part of'], ['━', 'owns'], ['→', 'relates / uses'], ['✎', 'mutates'], ['§', 'constrains']];

function mermaidText(s) { return String(s).replace(/"/g, '#quot;').replace(/[\r\n]+/g, ' '); }

function mermaidNode(m, id, qid) {
  var e = m.entity(qid) || {};
  var label = mermaidText(m.label(qid));
  if (e.meta_kind === 'invariant') return id + '{{"' + label + '"}}';
  if (e.meta_kind === 'operation') return id + '(["' + label + '"])';
  if (e.meta_kind === 'concept') return id + '["' + label + '"]';
  return id + '("' + label + '")';
}

function linkText(x) {
  if (x.type === 'relation') return x.glyph + ' ' + x.verb + (x.cardinality ? ' ' + x.cardinality : '');
  var g = PRED_GLYPHS[x.label];
  return (g ? g[0] + ' ' : '') + x.label;
}

function mermaidFlowchart(m, data) {
  var ids = {};
  data.ents.forEach(function (q, i) { ids[q] = 'n' + i; });
  var inverted = {};
  data.ents.forEach(function (a) {
    data.ents.forEach(function (b) {
      (data.links[a + '\u0000' + b] || []).forEach(function (x) { if (x.type === 'relation' && x.inverse) inverted[x.qid] = 1; });
    });
  });
  var lines = ['flowchart LR', '  %% ' + mermaidText(m.id) + ' v' + m.version];
  data.ents.forEach(function (q) { lines.push('  ' + mermaidNode(m, ids[q], q)); });
  var edges = 0;
  data.ents.forEach(function (a) {
    data.ents.forEach(function (b) {
      var seen = {};
      (data.links[a + '\u0000' + b] || []).forEach(function (x) {
        if (x.type === 'relation' && !x.inverse && inverted[x.qid]) return;
        var label = linkText(x);
        if (seen[label]) return;
        seen[label] = 1;
        edges++;
        lines.push('  ' + ids[a] + ' -->|"' + mermaidText(label) + '"| ' + ids[b]);
      });
    });
  });
  return {text: lines.join('\n') + '\n', nodes: data.ents.length, edges: edges};
}

function copyMermaid(diagram) {
  var preview = h('pre', {style: {maxHeight: '220px', maxWidth: '460px', overflow: 'auto', fontSize: '11px', margin: '4px 0 0', whiteSpace: 'pre'}},
    diagram.text.split('\n').slice(0, 14).join('\n') + (diagram.text.split('\n').length > 15 ? '\n  …' : ''));
  var summary = diagram.nodes + ' node(s), ' + diagram.edges + ' edge(s) as a Mermaid flowchart';
  function fallback() {
    var ta = h('textarea', {rows: 10, cols: 60, readonly: true, value: diagram.text, 'aria-label': 'Mermaid diagram'});
    Cart.toast('Copy Mermaid', [h('p', {'class': 'mut'}, 'Clipboard unavailable; select and copy:'), ta], 'warn', true);
    setTimeout(function () { ta.focus(); ta.select(); }, 0);
  }
  if (navigator.clipboard && navigator.clipboard.writeText) {
    return navigator.clipboard.writeText(diagram.text).then(function () {
      Cart.toast('Mermaid copied', [h('p', null, summary), preview], 'ok');
    }, fallback);
  }
  fallback();
  return Promise.resolve();
}

function layerDepth(m, qid, memo) {
  if (memo[qid] !== undefined) return memo[qid];
  memo[qid] = F.slots.supertypeChain(m, qid).length - 1;
  return memo[qid];
}

Cart.registerView({
  id: 'matrix', label: 'Matrix', group: 'explore', order: 82, needs: ['jsonl'],
  mount: function (el, ctx) {
    var m = ctx.model;
    var saved = d.storeJson('cart.matrix') || {};
    var mode = saved.mode || 'completeness';
    var picks = [];
    var limit = PAGE;
    var adjSel = null;
    var focusQid = null;
    var tsvRows = [];
    var cSearch = '';
    var cPinned = false;
    var cShowAll = false;
    var aSearch = '';
    var aPinned = false;
    var aShowAll = false;

    var modeBar = h('div', {'class': 'xmodes', role: 'tablist', 'aria-label': 'Matrix mode'});
    var filtersEl = h('div', {'class': 'xfilters'});
    var fillerEl = h('div', {'class': 'xfiller'});
    var bodyEl = h('div', {'class': 'xbody'});
    var sideEl = h('div', {'class': 'xside'});
    var tsvBtn = d.button('Copy TSV', function () { F.tsv.copy(tsvRows, 'Matrix TSV'); }, {title: 'Copy the visible matrix as tab-separated values'});
    var mermaidBtn = d.button('Copy Mermaid', function () {
      try { copyMermaid(mermaidFlowchart(m, adjacencyData())); } catch (e) { Cart.toast('Copy Mermaid', String(e && e.message || e), 'bad'); }
    }, {title: 'Copy the adjacency entities and their labeled semantic relations as a Mermaid flowchart (LR)'});

    function save() { d.storeJson('cart.matrix', saved); }
    function metaOptions() {
      var metas = {};
      m.entities.forEach(function (e) { if (!e.is_stub) metas[e.meta_kind] = 1; });
      return [['', 'all meta kinds']].concat(Object.keys(metas).sort().map(function (k) { return [k, k]; }));
    }
    function typeOptions(meta) {
      var tc = typeCounts(m, {meta: meta || ''});
      return [['', 'All types']].concat(tc.types.map(function (t) { return [t.type, t.type + ' (' + t.count + ')']; }));
    }
    function defaultMeta() {
      if (m.layer !== 'source-catalog') return '';
      var opts = metaOptions().map(function (o) { return o[0]; });
      for (var i = 0; i < S.PILLARS.length; i++) if (opts.indexOf(S.PILLARS[i]) >= 0) return S.PILLARS[i];
      return '';
    }

    function renderModes() {
      d.replace(modeBar, MODES.map(function (md) {
        return h('button', {type: 'button', role: 'tab', 'class': 'xmode', 'aria-selected': String(md[0] === mode),
          onclick: function () { mode = md[0]; saved.mode = mode; save(); render(); }}, md[1]);
      }), ' ', tsvBtn, ' ', mermaidBtn);
    }

    var cm = {meta: null, type: null, search: null, pinned: null, incomplete: null, sort: null};
    function completenessFilters() {
      var metaOpts = metaOptions();
      if (saved.cmeta === undefined || !metaOpts.some(function (o) { return o[0] === saved.cmeta; })) saved.cmeta = defaultMeta();
      var typeOpts = typeOptions(saved.cmeta);
      var curType = saved.ctype && typeOpts.some(function (o) { return o[0] === saved.ctype; }) ? saved.ctype : '';
      cm.meta = d.select(metaOpts, saved.cmeta, {'aria-label': 'Meta kind'});
      cm.meta.value = saved.cmeta;
      cm.type = d.select(typeOpts, curType, {'aria-label': 'Type'});
      cm.type.value = curType;
      cm.search = h('input', {type: 'search', size: 15, value: cSearch, placeholder: 'filter entities…', 'aria-label': 'Filter entities'});
      cm.pinned = h('input', {type: 'checkbox', checked: cPinned, 'aria-label': 'Only pinned'});
      cm.incomplete = h('input', {type: 'checkbox', checked: !!saved.cinc, 'aria-label': 'Only incomplete'});
      cm.sort = d.select([['name', 'by name'], ['missing', 'most missing']], saved.csort || 'missing', {'aria-label': 'Sort rows'});
      cm.sort.value = saved.csort || 'missing';
      [cm.meta, cm.type, cm.pinned, cm.incomplete, cm.sort].forEach(function (c) {
        c.addEventListener('change', function () {
          saved.cmeta = cm.meta.value; saved.ctype = cm.type.value; saved.cinc = cm.incomplete.checked; saved.csort = cm.sort.value;
          cPinned = cm.pinned.checked;
          cShowAll = false;
          save(); limit = PAGE;
          if (c === cm.meta) completenessFilters();
          renderBody();
        });
      });
      var runCompSearch = d.debounce(function () { cSearch = cm.search.value; cShowAll = false; limit = PAGE; renderBody(); }, 150);
      cm.search.addEventListener('input', runCompSearch);
      cm.search.addEventListener('change', function () { cSearch = cm.search.value; cShowAll = false; limit = PAGE; renderBody(); });
      d.replace(filtersEl, cm.meta, ' ', cm.type, ' ', cm.search, ' ', d.field('only pinned', cm.pinned), ' ',
        d.field('only incomplete', cm.incomplete), ' ', cm.sort,
        h('span', {'class': 'mut xlegend'}, ' n filled · ↺ via alternative · ⚠ disputed · ✕ missing · – not required · ✎ queued · L-click ✕ fill · Shift/M-click ✕ add to bulk'));
    }

    function completenessRows() {
      var metaVal = cm.meta ? cm.meta.value : '';
      var typeVal = cm.type ? cm.type.value : '';
      var searchVal = cSearch.trim();
      var pinnedOnly = !!cPinned;
      var incOnly = !!(cm.incomplete && cm.incomplete.checked);
      var sortVal = (cm.sort && cm.sort.value) || 'missing';
      var candidates = [];
      m.entities.forEach(function (e) {
        if (e.is_stub) return;
        if (metaVal && e.meta_kind !== metaVal) return;
        if (typeVal && !(e.type && m.typeAncestors(e.type).indexOf(typeVal) >= 0)) return;
        if (searchVal && !matchesSearch(m, e, searchVal)) return;
        if (pinnedOnly && !ctx.selection.has(e.qid)) return;
        candidates.push(e);
      });
      var hasFilter = !!(typeVal || searchVal || pinnedOnly);
      if (!incOnly && !cShowAll && !hasFilter && candidates.length > LARGE_MATRIX_THRESHOLD) {
        candidates.sort(function (a, b) {
          var la = m.label(a.qid).toLowerCase(), lb = m.label(b.qid).toLowerCase();
          return la < lb ? -1 : la > lb ? 1 : (a.qid < b.qid ? -1 : 1);
        });
        var sliced = candidates.slice(0, LARGE_MATRIX_CAP);
        var fastRows = sliced.map(function (e) { return {qid: e.qid, comp: F.slots.completeness(m, e.qid)}; });
        if (sortVal === 'missing') fastRows.sort(function (a, b) { return (b.comp.missing - a.comp.missing) || (a.qid < b.qid ? -1 : 1); });
        return {rows: fastRows, hasFilter: hasFilter, guard: {guarded: true, shown: fastRows.length, total: candidates.length}};
      }
      var list = candidates.map(function (e) { return {qid: e.qid, comp: F.slots.completeness(m, e.qid)}; });
      if (incOnly) list = list.filter(function (r) { return r.comp.missing > 0; });
      if (sortVal === 'missing') list.sort(function (a, b) { return (b.comp.missing - a.comp.missing) || (a.qid < b.qid ? -1 : 1); });
      else list.sort(function (a, b) {
        var la = m.label(a.qid).toLowerCase(), lb = m.label(b.qid).toLowerCase();
        return la < lb ? -1 : la > lb ? 1 : (a.qid < b.qid ? -1 : 1);
      });
      var guarded = applyLargeMatrixGuard(list, {
        showAll: cShowAll,
        typeFilter: typeVal,
        searchFilter: searchVal,
        pinnedFilter: pinnedOnly
      });
      return {rows: guarded.items, hasFilter: hasFilter, guard: {guarded: guarded.guarded, shown: guarded.shown, total: guarded.total}};
    }

    function isPicked(qid, facet) {
      return picks.some(function (p) { return p.qid === qid && p.facet === facet; });
    }

    function pickFor(qid, facet) {
      var s = statusMap(m, qid)[facet];
      if (!s || s.satisfied || !s.reported) return null;
      return {qid: qid, facet: facet, predicate: s.alternatives[0], alternatives: s.alternatives};
    }

    function togglePick(qid, facet, only) {
      var p = pickFor(qid, facet);
      if (!p) return;
      var had = isPicked(qid, facet);
      if (only) picks = had && picks.length === 1 ? [] : [p];
      else if (had) picks = picks.filter(function (x) { return !(x.qid === qid && x.facet === facet); });
      else picks.push(p);
      renderBody();
      renderFiller(true);
    }

    function toggleColumn(facet, qids) {
      var missing = qids.map(function (q) { return pickFor(q, facet); }).filter(Boolean);
      var allIn = missing.length && missing.every(function (p) { return isPicked(p.qid, p.facet); });
      if (allIn) picks = picks.filter(function (x) { return x.facet !== facet; });
      else missing.forEach(function (p) { if (!isPicked(p.qid, p.facet)) picks.push(p); });
      renderBody();
      renderFiller(false);
    }

    function cellFor(qid, col, s, pending) {
      if (!s) return h('td', {'class': 'xc na', title: 'not expected for this entity'}, '·');
      var picked = isPicked(qid, col.facet);
      if (s.satisfied) {
        var disputed = s.facts.some(function (f) { return f.status === 'disputed'; });
        var alt = s.via && s.via !== s.facet;
        if (s.verifiedNone) {
          var absFact = s.facts[0];
          var absTip = absFact && Cart.attrs ? Cart.attrs.absentTitle(absFact) : 'Verified absent';
          return h('td', {'class': 'xc ok verified-none' + (disputed ? ' disputed' : ''), title: s.facet + ': ' + absTip},
            absFact ? P(absFact, 'fact', {label: '∅✓', title: absTip}) : '∅✓');
        }
        if (s.taxonomyRoot) {
          return h('td', {'class': 'xc ok alt', title: s.facet + ': taxonomy root (referenced by subtypes)'}, '⊤');
        }
        var n = s.via === 'relation-entity' ? s.relations.length : s.facts.filter(function (f) { return f.predicate === s.via; }).length;
        var label = (disputed ? '⚠' : alt ? '↺' : '') + n;
        var title = s.facet + (alt ? ' via ' + s.via : '') + ': ' + n + ' value(s)' + (disputed ? ', disputed' : '');
        var pres = s.facts.length ? P(s.facts[0], 'fact', {label: label, title: title})
          : (s.relations[0] ? P(s.relations[0].qid, 'entity', {label: label, title: title}) : label);
        return h('td', {'class': 'xc ok' + (disputed ? ' disputed' : '') + (alt ? ' alt' : ''), title: title}, pres);
      }
      if (!s.reported) return h('td', {'class': 'xc na', title: s.facet + ' is not required here'}, '–');
      if (pending) return h('td', {'class': 'xc pending', title: s.facet + ': value queued in Begin Edits'}, '✎');
      return h('td', {'class': 'xc miss' + (picked ? ' picked' : ''), title: 'missing ' + s.alternatives.join(' | ')},
        P({qid: qid, predicate: s.alternatives[0], cluster: m.id, facet: col.facet}, 'missing-facet', {label: '✕'}));
    }

    function renderCompleteness() {
      var res = completenessRows();
      var rows = res.rows;
      var guard = res.guard;
      var qids = rows.map(function (r) { return r.qid; });
      var cols = facetColumns(m, qids);
      picks = picks.filter(function (p) { return !!pickFor(p.qid, p.facet); });
      var pendingKeys = {};
      Cart.cmd.pendingFacts(m.id).forEach(function (f) { pendingKeys[f.subject + '\u0000' + f.predicate] = 1; });
      var missingByCol = cols.map(function () { return 0; });
      var statuses = rows.map(function (r) { return statusMap(m, r.qid); });
      tsvRows = [['entity', 'qid'].concat(cols.map(function (c) { return c.facet; }))];
      statuses.forEach(function (map, i) {
        var line = [m.label(rows[i].qid), rows[i].qid];
        cols.forEach(function (c, j) {
          var s = map[c.facet];
          if (s && !s.satisfied && s.reported) missingByCol[j]++;
          line.push(!s ? 'n/a' : s.satisfied ? (s.verifiedNone ? 'none (verified)' : s.taxonomyRoot ? 'taxonomy-root' : (s.via !== s.facet ? 'via ' + s.via : String(s.facts.length))) : (s.reported ? 'missing' : 'optional'));
        });
        tsvRows.push(line);
      });
      if (!rows.length) return h('p', {'class': 'mut'}, 'No entities match.');
      var banner = null;
      if (guard.guarded) {
        banner = h('div', {'class': 'xguard', role: 'status', 'aria-live': 'polite'},
          h('span', null, 'Showing ' + guard.shown + ' of ' + guard.total + ' entities — filter by Type or click '),
          d.button('Show all ' + guard.total, function () {
            cShowAll = true;
            limit = Math.max(PAGE, guard.total);
            renderBody();
          }, {'class': 'act xguard-btn'}));
      } else if (cShowAll && !res.hasFilter && rows.length > LARGE_MATRIX_THRESHOLD) {
        banner = h('div', {'class': 'xguard', role: 'status', 'aria-live': 'polite'},
          h('span', null, 'Showing all ' + rows.length + ' entities '),
          d.button('Limit to ' + LARGE_MATRIX_CAP, function () {
            cShowAll = false;
            limit = PAGE;
            renderBody();
          }, {'class': 'act xguard-btn'}));
      }
      var shown = rows.slice(0, limit);
      var table = h('table', {'class': 'grid xmatrix'},
        h('thead', null, h('tr', null, h('th', {'class': 'xrh'}, 'entity (' + (guard.guarded ? shown.length + ' of ' + guard.total : rows.length) + ')'), cols.map(function (c) {
          return h('th', {'class': 'xch ' + c.source, title: c.alternatives.join(' | ') + ' (' + c.source + ')'},
            h('button', {type: 'button', 'class': 'xcol', title: 'Select every missing ' + c.facet + ' cell for bulk tell',
              onclick: function () { toggleColumn(c.facet, qids); }}, h('span', null, c.facet)));
        }))),
        h('tbody', null, shown.map(function (r, i) {
          var map = statuses[i];
          return h('tr', {'class': (ctx.selection.has(r.qid) ? 'sel ' : '') + (r.qid === focusQid ? 'focused' : ''), 'data-qid': r.qid},
            h('th', {'class': 'xrh'}, h('span', {'class': 'xglyph comp-' + r.comp.cls, title: r.comp.label}, r.comp.glyph), ' ', P(r.qid, 'entity')),
            cols.map(function (c) {
              var s = map[c.facet];
              var pend = s && !s.satisfied && s.alternatives.some(function (p) { return pendingKeys[r.qid + '\u0000' + p]; });
              return cellFor(r.qid, c, s, pend);
            }));
        })),
        h('tfoot', null, h('tr', null, h('th', {'class': 'xrh'}, 'missing'), missingByCol.map(function (n) {
          return h('td', {'class': 'xc total' + (n ? ' some' : '')}, String(n));
        }))));
      return [banner, table, rows.length > shown.length ? h('button', {type: 'button', 'class': 'more', onclick: function () { limit += PAGE; renderBody(); }},
        '**MORE** (' + (rows.length - shown.length) + ')') : null];
    }

    function renderFiller(focusFirst) {
      F.widgets.releaseWithin(fillerEl);
      if (mode !== 'completeness' || !picks.length) {
        d.replace(fillerEl, mode === 'completeness' ? h('p', {'class': 'mut'}, 'Click a ✕ cell to fill it; Shift-click cells or click a column header to bulk tell several at once.') : null);
        return;
      }
      if (!F.slots.canTell(m)) {
        d.replace(fillerEl, h('p', {'class': 'mut'}, 'Synthesis clusters cannot take tell; fill facets through derivations in the Alignment view.'));
        return;
      }
      var mdl = function () { return m; };
      var samePred = picks.every(function (p) { return p.facet === picks[0].facet; });
      var shared = samePred && picks.length > 1 ? h('input', {type: 'checkbox', 'aria-label': 'Same value for every row'}) : null;
      var lines = picks.map(function (p) {
        var predSel = p.alternatives.length > 1 ? d.select(p.alternatives, p.predicate, {'aria-label': 'Alternative for ' + p.facet}) : null;
        var holder = h('span', null);
        var line = {pick: p, editor: null, pred: function () { return predSel ? predSel.value : p.predicate; }};
        function build() {
          var info = F.slots.predicateInfo(m, line.pred());
          line.editor = F.widgets.valueEditor({model: mdl, kind: info.valueKind, choices: info.choices,
            allowedValues: info.allowedValues, datatype: info.literalDatatype, rangeTypes: info.rangeTypes, defaultValue: info.defaultValue,
            kinds: info.valueKind === 'entity' ? ['entity'] : ['literal', 'json'], label: line.pred() + ' of ' + m.label(p.qid),
            prompt: 'Use as ' + line.pred() + ' of ' + m.label(p.qid), size: 20,
            text: line.pred() === 'root' ? 'true' : (info.defaultValue !== undefined ? String(info.defaultValue) : '')});
          line.editor.onEnter(submit);
          d.replace(holder, line.editor);
        }
        if (predSel) predSel.addEventListener('change', build);
        build();
        line.el = h('tr', null, h('td', null, P(p.qid, 'entity')), h('td', null, predSel || P(p.predicate, 'predicate')), h('td', null, holder),
          h('td', null, h('button', {type: 'button', 'class': 'cf-x', 'aria-label': 'Remove from bulk', onclick: function () {
            picks = picks.filter(function (x) { return x !== p; }); renderBody(); renderFiller(false);
          }}, '×')));
        return line;
      });
      var subjects = picks.map(function (p) { return p.qid; });
      var catalog = m.layer === 'source-catalog';
      var autoKeys = catalog ? F.slots.anchorKeysFor(m, subjects) : [];
      var anchors = catalog ? F.widgets.anchorPicker({model: mdl, selected: autoKeys}) : null;
      var err = h('div', {'class': 'err-inline', role: 'alert'});
      function submit() {
        var facts = [];
        try {
          lines.forEach(function (ln, i) {
            var src = shared && shared.checked ? lines[0] : ln;
            var obj;
            try { obj = src.editor.object(); } catch (e) { src.editor.focus(); throw new Error((i + 1) + ': ' + e.message); }
            facts.push({subject: ln.pick.qid, predicate: ln.pred(), object: obj});
          });
        } catch (e) { d.replace(err, e.message); return; }
        var opts = {view: 'matrix', label: facts.length > 1 ? 'Bulk Tell ' + facts.length + ' facet(s)' : 'tell ' + facts[0].predicate};
        if (catalog) {
          if (!anchors.keys().length) { d.replace(err, 'Catalog facts must cite at least one source anchor.'); return; }
          opts.source_anchor_keys = anchors.keys();
        }
        d.replace(err, '');
        Cart.cmd.tell(m.id, facts, opts).then(function () { picks = []; renderFiller(false); renderBody(); }, function (e) { d.replace(err, e.message); });
      }
      d.replace(fillerEl, h('div', {'class': 'xfill card'},
        h('div', {'class': 'xfill-h'}, h('strong', null, picks.length > 1 ? 'Bulk Tell: ' + picks.length + ' cells' : 'Fill slot'), ' ',
          shared ? d.field('same value for all rows (uses the first)', shared) : null, ' ',
          d.button(picks.length > 1 ? 'Bulk Tell' : 'Tell', submit, {'class': 'act primary'}), ' ',
          d.button('Clear', function () { picks = []; renderBody(); renderFiller(false); }),
          Cart.cmd.queue.isOpen() ? h('span', {'class': 'mut'}, ' queued until End Edits') : null),
        h('table', {'class': 'grid xfill-t'}, h('tbody', null, lines.map(function (ln) { return ln.el; }))),
        anchors ? h('div', null, h('span', {'class': 'mut'}, 'Source anchors cited by this tell' + (autoKeys.length ? ' (pre-selected from the entities)' : ' (required)') + ':'), anchors) : null,
        err));
      if (focusFirst && lines[0]) lines[0].editor.focus();
    }

    var am = {meta: null, type: null, pred: null, search: null, pinned: null, limit: null, rel: null};
    function adjacencyFilters() {
      var preds = {};
      m.facts.forEach(function (f) { if (S.isLive(f) && S.objectQid(f)) preds[f.predicate] = 1; });
      var metaOpts = metaOptions();
      var curMeta = saved.ameta && metaOpts.some(function (o) { return o[0] === saved.ameta; }) ? saved.ameta : '';
      var typeOpts = typeOptions(curMeta);
      var curType = saved.atype && typeOpts.some(function (o) { return o[0] === saved.atype; }) ? saved.atype : '';
      am.meta = d.select(metaOpts, curMeta, {'aria-label': 'Meta kind'});
      am.meta.value = curMeta;
      am.type = d.select(typeOpts, curType, {'aria-label': 'Type'});
      am.type.value = curType;
      am.pred = d.select([['', 'all predicates']].concat(Object.keys(preds).sort().map(function (p) { return [p, p]; })), saved.apred || '', {'aria-label': 'Predicate'});
      am.pred.value = saved.apred || '';
      am.search = h('input', {type: 'search', size: 14, value: aSearch, placeholder: 'filter entities…', 'aria-label': 'Filter entities'});
      am.pinned = h('input', {type: 'checkbox', checked: aPinned, 'aria-label': 'Only pinned'});
      am.limit = d.select([['30', '30'], ['40', '40'], ['60', '60'], ['120', '120']], saved.alimit || '60', {'aria-label': 'Entity limit'});
      am.limit.value = saved.alimit || '60';
      am.rel = h('input', {type: 'checkbox', checked: saved.arel !== false, 'aria-label': 'Project semantic relations'});
      [am.meta, am.type, am.pred, am.pinned, am.limit, am.rel].forEach(function (c) {
        c.addEventListener('change', function () {
          saved.ameta = am.meta.value; saved.atype = am.type.value; saved.apred = am.pred.value; saved.alimit = am.limit.value; saved.arel = am.rel.checked;
          aPinned = am.pinned.checked;
          aShowAll = false;
          save(); adjSel = null;
          if (c === am.meta) adjacencyFilters();
          renderBody();
        });
      });
      var runAdjSearch = d.debounce(function () { aSearch = am.search.value; aShowAll = false; adjSel = null; renderBody(); }, 150);
      am.search.addEventListener('input', runAdjSearch);
      am.search.addEventListener('change', function () { aSearch = am.search.value; aShowAll = false; adjSel = null; renderBody(); });
      d.replace(filtersEl, am.meta, ' ', am.type, ' ', am.pred, ' ', am.search, ' ', d.field('only pinned', am.pinned), ' ',
        d.field('max', am.limit), ' ', d.field('semantic relations (verb glyphs)', am.rel),
        h('span', {'class': 'mut xlegend'}, ' rows are subjects, columns objects; ordered by supertype depth · ',
          GLYPH_LEGEND.map(function (g, i) { return [i ? ' ' : '', h('span', {'class': 'xg'}, g[0]), ' ' + g[1]]; })));
    }

    function adjOpts() {
      return {
        meta: am.meta ? am.meta.value : (saved.ameta || ''),
        type: am.type ? am.type.value : (saved.atype || ''),
        pred: am.pred ? am.pred.value : (saved.apred || ''),
        search: aSearch.trim(),
        pinned: !!aPinned,
        limit: am.limit ? am.limit.value : (saved.alimit || '60'),
        rel: am.rel ? am.rel.checked : saved.arel !== false
      };
    }

    function adjacencyData() {
      var o = adjOpts();
      var inSet = {};
      var matchedCount = 0;
      m.entities.forEach(function (e) {
        if (e.is_stub) return;
        if (o.meta && e.meta_kind !== o.meta) return;
        if (o.type && !(e.type && m.typeAncestors(e.type).indexOf(o.type) >= 0)) return;
        if (o.search && !matchesSearch(m, e, o.search)) return;
        if (o.pinned && !ctx.selection.has(e.qid)) return;
        if (o.rel && e.meta_kind === 'relation' && !o.meta) return;
        inSet[e.qid] = 1;
        matchedCount++;
      });
      var links = {};
      var degree = {};
      var preds = [];
      function link(a, b, label, obj) {
        if (!inSet[a] || !inSet[b]) return;
        if (o.pred && label !== o.pred) return;
        var k = a + '\u0000' + b;
        (links[k] = links[k] || []).push(obj);
        degree[a] = (degree[a] || 0) + 1; degree[b] = (degree[b] || 0) + 1;
        if (obj.type === 'fact' && !PRED_GLYPHS[label] && preds.indexOf(label) < 0) preds.push(label);
      }
      m.facts.forEach(function (f) {
        var q = S.objectQid(f);
        if (q && S.isLive(f)) link(f.subject, q, f.predicate, {type: 'fact', fact: f, label: f.predicate});
      });
      if (o.rel && Cart.relprose) {
        Cart.relprose.edges(m).forEach(function (x) {
          var slug = (m.entity(x.relation) || {}).slug || x.relation;
          link(x.from, x.to, slug, {type: 'relation', qid: x.relation, label: slug, glyph: x.glyph, verb: x.verb, kind: x.kind,
            cardinality: x.cardinality, mutability: x.mutability, inverse: x.inverse, sentence: x.sentence});
        });
      } else if (o.rel) {
        m.relations().forEach(function (r) {
          if (typeof r.domain === 'string' && typeof r.range === 'string') {
            var slug = (m.entity(r.qid) || {}).slug || r.qid;
            link(r.domain, r.range, slug, {type: 'relation', qid: r.qid, label: slug, glyph: '→', verb: slug, kind: 'relates',
              cardinality: r.cardinality, inverse: false, sentence: m.label(r.domain) + ' → ' + slug + ' → ' + m.label(r.range)});
          }
        });
      }
      var memo = {};
      var hasFilter = !!(o.type || o.search || o.pinned);
      var max = parseInt(o.limit, 10) || 60;
      var ents = Object.keys(inSet).filter(function (q) { return degree[q]; });
      var totalLinked = ents.length;
      var largeGuard = !aShowAll && !hasFilter && (matchedCount > LARGE_MATRIX_THRESHOLD || totalLinked > LARGE_MATRIX_THRESHOLD);
      var cap = aShowAll ? totalLinked : (largeGuard ? Math.min(max, ADJ_GUARD_CAP) : max);
      ents.sort(function (a, b) { return (degree[b] || 0) - (degree[a] || 0); });
      var truncated = ents.length > cap;
      ents = ents.slice(0, cap).sort(function (a, b) {
        return (layerDepth(m, a, memo) - layerDepth(m, b, memo)) || (m.label(a).toLowerCase() < m.label(b).toLowerCase() ? -1 : 1);
      });
      preds.sort();
      return {ents: ents, links: links, preds: preds, truncated: truncated, guarded: largeGuard && truncated,
        total: totalLinked, matchedTotal: matchedCount};
    }

    function renderAdjacency() {
      var data = adjacencyData();
      tsvRows = [['subject \\ object'].concat(data.ents.map(function (q) { return m.label(q); }))];
      data.ents.forEach(function (a) {
        tsvRows.push([m.label(a)].concat(data.ents.map(function (b) {
          return (data.links[a + '\u0000' + b] || []).map(linkText).join(', ');
        })));
      });
      if (!data.ents.length) return h('p', {'class': 'mut'}, 'No entity-to-entity links among these entities.');
      var banner = null;
      if (data.guarded) {
        banner = h('div', {'class': 'xguard', role: 'status', 'aria-live': 'polite'},
          h('span', null, 'Showing ' + data.ents.length + ' of ' + data.total + ' linked entities (' + data.ents.length + ' columns) — filter by Type or click '),
          d.button('Show all ' + data.total, function () { aShowAll = true; renderBody(); }, {'class': 'act xguard-btn'}));
      } else if (data.truncated) {
        banner = h('div', {'class': 'xguard', role: 'status', 'aria-live': 'polite'},
          h('span', null, 'Showing ' + data.ents.length + ' of ' + data.total + ' linked entities — click '),
          d.button('Show all ' + data.total, function () { aShowAll = true; renderBody(); }, {'class': 'act xguard-btn'}));
      } else if (aShowAll && data.total > ADJ_GUARD_CAP) {
        banner = h('div', {'class': 'xguard', role: 'status', 'aria-live': 'polite'},
          h('span', null, 'Showing all ' + data.total + ' linked entities '),
          d.button('Cap to ' + ADJ_GUARD_CAP, function () { aShowAll = false; renderBody(); }, {'class': 'act xguard-btn'}));
      }
      var legend = h('div', {'class': 'xpal'}, data.preds.map(function (p) {
        return h('span', {'class': 'xkey'}, h('span', {'class': 'xsw pc' + hashIndex(data.preds, p)}, p.charAt(0).toUpperCase()), ' ', P(p, 'predicate'));
      }));
      var table = h('table', {'class': 'grid xadj'},
        h('thead', null, h('tr', null, h('th', {'class': 'xrh'}, data.truncated ? data.ents.length + ' of ' + data.total + ' (most linked)' : data.ents.length + ' entities'),
          data.ents.map(function (q) { return h('th', {'class': 'xvert'}, h('span', null, P(q, 'entity'))); }))),
        h('tbody', null, data.ents.map(function (a) {
          return h('tr', {'class': ctx.selection.has(a) ? 'sel' : null}, h('th', {'class': 'xrh'}, P(a, 'entity')), data.ents.map(function (b) {
            var ls = data.links[a + '\u0000' + b] || [];
            var picked = adjSel && adjSel.a === a && adjSel.b === b;
            var marks = [], sentences = [], seen = {};
            ls.forEach(function (x) {
              var g = x.type === 'relation' ? x.glyph : (PRED_GLYPHS[x.label] || [null])[0];
              var key = g ? 'g' + g : 'p' + x.label;
              sentences.push(x.type === 'relation' ? x.sentence : m.label(a) + ' ' + linkText(x) + ' → ' + m.label(b));
              if (seen[key]) return;
              seen[key] = 1;
              marks.push(g ? h('span', {'class': 'xg' + (x.type === 'relation' ? ' k-' + x.kind : '')}, g)
                : h('span', {'class': 'xsw pc' + hashIndex(data.preds, x.label)}, x.label.charAt(0).toUpperCase()));
            });
            return h('td', {'class': 'xa' + (ls.length ? ' on' : '') + (picked ? ' picked' : '') + (a === b ? ' diag' : '')},
              h('button', {type: 'button', 'class': 'xab', title: sentences.length ? sentences.join('\n') : m.label(a) + ' → ' + m.label(b) + ' (no link; click to assert)',
                'aria-label': sentences.length ? sentences.join('; ') : m.label(a) + ' to ' + m.label(b),
                onclick: function () { adjSel = {a: a, b: b, links: ls}; renderBody(); renderSide(); }},
                marks.slice(0, 3),
                marks.length > 3 ? h('span', {'class': 'mut'}, '+' + (marks.length - 3)) : null));
          }));
        })));
      return [banner, legend, h('div', {'class': 'xscroll'}, table)];
    }

    function renderSide() {
      F.widgets.releaseWithin(sideEl);
      if (mode !== 'adjacency' || !adjSel) { d.clear(sideEl); return; }
      var a = adjSel.a, b = adjSel.b;
      var linksEl = adjSel.links.length ? h('ul', {'class': 'plain'}, adjSel.links.map(function (x) {
        return h('li', null, x.type === 'fact' ? [P(x.fact.predicate, 'predicate'), ' ', P(x.fact, 'fact', {label: '•'})]
          : [h('span', {'class': 'xg'}, x.glyph), ' ', x.sentence, ' · ', P(x.qid, 'entity', {label: 'relation'})]);
      })) : h('p', {'class': 'mut'}, 'No link yet.');
      var form = null;
      if (F.slots.canTell(m)) {
        var pred = F.widgets.predicateSelect({model: function () { return m; }, valueKind: 'entity', label: 'Relation predicate'});
        var catalog = m.layer === 'source-catalog';
        var keys = catalog ? F.slots.anchorKeysFor(m, [a]) : [];
        var anchors = catalog && !keys.length ? F.widgets.anchorPicker({model: function () { return m; }}) : null;
        form = h('div', {'class': 'xassert'}, h('div', {'class': 'mut'}, 'Assert ', P(a, 'entity'), ' —predicate→ ', P(b, 'entity')),
          pred, ' ', d.button('Tell', function () {
            var p = pred.value();
            if (!p) return;
            var opts = {view: 'matrix', label: 'tell ' + p};
            if (anchors) {
              if (!anchors.keys().length) { Cart.toast('Assert relation', 'Pick a source anchor first.', 'warn'); return; }
              opts.source_anchor_keys = anchors.keys();
            }
            Cart.cmd.tell(m.id, [{subject: a, predicate: p, object: {entity: b}}], opts).then(function () {}, function () {});
          }, {'class': 'act primary'}), anchors);
      }
      d.replace(sideEl, h('div', {'class': 'card'}, h('h3', null, P(a, 'entity'), ' → ', P(b, 'entity'), ' ',
        d.button('×', function () { adjSel = null; renderBody(); renderSide(); }, {'aria-label': 'Close'})), linksEl, form));
    }

    var cmpPicker = null;
    var cmpOnlyDiff = null;
    function compareFilters() {
      cmpPicker = F.widgets.entityPicker({model: function () { return m; }, label: 'Entity to pin', prompt: 'Pin to compare', noStubs: false});
      cmpOnlyDiff = h('input', {type: 'checkbox', checked: !!saved.cdiff, 'aria-label': 'Only differences', onchange: function () {
        saved.cdiff = cmpOnlyDiff.checked; save(); renderBody(); }});
      function pin() { var q = cmpPicker.value(); if (q && m.entity(q)) { ctx.select(q, true); cmpPicker.set(''); } else Cart.toast('Pin', 'Unknown entity ' + q, 'warn'); }
      cmpPicker.input.addEventListener('keydown', function (ev) { if (ev.key === 'Enter' && !ev.defaultPrevented) { ev.preventDefault(); pin(); } });
      d.replace(filtersEl, cmpPicker, ' ', d.button('Pin', pin), ' ', d.field('only differences', cmpOnlyDiff), ' ',
        d.button('Unpin all', function () { pinned().forEach(function (q) { ctx.select(q, false); }); }),
        h('span', {'class': 'mut xlegend'}, ' pinned entities are the shared selection (Cards, Graph, Matrix agree)'));
    }

    function pinned() { return Array.from(ctx.selection).filter(function (q) { return !!m.entity(q); }).slice(0, MAX_COMPARE); }

    function valuesFor(q, preds) {
      var vals = [];
      var src = m.entities.has(q) ? m : (m.imports.get(String(q).split('#')[0]) || m);
      preds.forEach(function (p) {
        src.factsAbout(q, p).forEach(function (f) { vals.push({fact: f, key: p + '=' + F.slots.objectKey(f.object)}); });
        if (src === m) Cart.cmd.pendingFacts(m.id, q).forEach(function (f) { if (f.predicate === p) vals.push({fact: f, key: p + '=' + F.slots.objectKey(f.object), pending: true}); });
      });
      return vals;
    }

    function renderCompare() {
      var qs = pinned();
      tsvRows = [];
      if (!qs.length) return h('p', {'class': 'mut'}, 'Pin entities (middle-click on Cards, the selection menu, or the picker above) to compare them side by side.');
      var rowsSpec = [];
      var seen = {};
      qs.forEach(function (q) {
        if (m.entities.has(q)) m.facetStatus(q).forEach(function (s) {
          if (s.source === 'schema' && s.duplicatesPillar) return;
          if (seen[s.facet]) return;
          seen[s.facet] = 1;
          s.alternatives.forEach(function (p) { seen[p] = 1; });
          rowsSpec.push({label: s.facet, preds: s.alternatives, facet: true});
        });
      });
      qs.forEach(function (q) {
        var src = m.entities.has(q) ? m : (m.imports.get(String(q).split('#')[0]) || m);
        src.factsAbout(q).forEach(function (f) { if (!seen[f.predicate]) { seen[f.predicate] = 1; rowsSpec.push({label: f.predicate, preds: [f.predicate]}); } });
      });
      rowsSpec = rowsSpec.filter(function (r) { return r.label !== 'anchored-in'; });
      tsvRows.push(['predicate'].concat(qs.map(function (q) { return m.label(q); })));
      var meta = h('tr', {'class': 'xmeta'}, h('th', null, 'meta / type'), qs.map(function (q) {
        var e = m.entity(q);
        return h('td', null, e ? [h('span', {'class': 'meta meta-' + (e.is_stub ? 'stub' : e.meta_kind)}, e.is_stub ? 'stub' : e.meta_kind), e.type ? [' ', P(e.type, 'type')] : null] : '?');
      }));
      var body = [];
      rowsSpec.forEach(function (r) {
        var cells = qs.map(function (q) { return valuesFor(q, r.preds); });
        var keys = cells.map(function (vs) { return vs.map(function (v) { return v.key; }).sort().join('|'); });
        var nonEmpty = keys.filter(Boolean).length;
        var cls = nonEmpty === 0 ? 'none' : nonEmpty < qs.length ? 'partial' : keys.every(function (k) { return k === keys[0]; }) ? 'shared' : 'differs';
        tsvRows.push([r.label].concat(cells.map(function (vs) { return vs.map(function (v) { return F.slots.valueText(v.fact.object); }).join(' | '); })));
        if (cmpOnlyDiff.checked && (cls === 'shared' || cls === 'none')) return;
        body.push(h('tr', {'class': 'xr-' + cls}, h('th', null, r.facet ? h('span', {'class': 'xfacet'}, r.label) : P(r.label, 'predicate'),
          h('span', {'class': 'xbadge'}, cls === 'shared' ? ' =' : cls === 'differs' ? ' ≠' : cls === 'partial' ? ' ½' : '')),
          cells.map(function (vs) {
            return h('td', null, vs.length ? vs.map(function (v, i) {
              var q = S.objectQid(v.fact);
              var valEl = S.isAbsentFact(v.fact)
                ? P(v.fact, 'fact', {label: 'none (verified)', 'class': 'attr-absent', title: Cart.attrs ? Cart.attrs.absentTitle(v.fact) : 'Verified absent'})
                : (q ? P(q, 'entity') : P(v.fact.object.literal, 'literal', {label: d.literalText(v.fact.object.literal)}));
              return h('span', {'class': 'xv' + (v.pending ? ' pending' : '')}, i ? '; ' : '', valEl);
            }) : h('span', {'class': 'mut'}, '—'));
          })));
      });
      return h('div', {'class': 'xscroll'}, h('table', {'class': 'grid xcmp'},
        h('thead', null, h('tr', null, h('th', null, 'predicate / facet'), qs.map(function (q) {
          return h('th', null, P(q, 'entity'), ' ', h('button', {type: 'button', 'class': 'cf-x', 'aria-label': 'Unpin ' + m.label(q), onclick: function () { ctx.select(q, false); }}, '×'));
        }))),
        h('tbody', null, meta, body.length ? body : h('tr', null, h('td', {colspan: String(qs.length + 1), 'class': 'mut'}, 'No differing rows.')))));
    }

    function renderBody() {
      var content;
      try {
        if (mode === 'adjacency') content = renderAdjacency();
        else if (mode === 'compare') content = renderCompare();
        else content = renderCompleteness();
      } catch (e) { content = d.fail(e); setTimeout(function () { throw e; }); }
      d.replace(bodyEl, content);
    }

    function render() {
      renderModes();
      if (mode === 'adjacency') adjacencyFilters();
      else if (mode === 'compare') compareFilters();
      else completenessFilters();
      el.querySelector('.matrix').setAttribute('data-mode', mode);
      renderBody();
      renderFiller(false);
      renderSide();
    }

    function focus(obj, type) {
      var qid = Cart.presentation.isa(type, 'entity') ? obj : type === 'missing-facet' ? obj.qid : type === 'fact' ? obj.subject : null;
      if (!qid) return;
      focusQid = qid;
      if (mode !== 'completeness') return;
      renderBody();
      var tr = bodyEl.querySelector('tr.focused');
      if (tr) tr.scrollIntoView({block: 'nearest'});
    }

    d.replace(el, h('div', {'class': 'matrix'}, h('div', {'class': 'bar'}, modeBar), h('div', {'class': 'bar'}, filtersEl), fillerEl,
      h('div', {'class': 'xmain'}, bodyEl, sideEl)));
    render();
    ctx.onSelection(function () { if (mode === 'compare' || mode === 'completeness' || mode === 'adjacency') renderBody(); });
    live.instance = {
      mode: function () { return mode; },
      fill: function (o) { if (o.facet || o.predicate) togglePick(o.qid, o.facet || facetOf(o), true); },
      add: function (o) { togglePick(o.qid, o.facet || facetOf(o), false); },
      compare: function () { mode = 'compare'; saved.mode = mode; save(); render(); }
    };
    function facetOf(o) {
      var map = statusMap(m, o.qid);
      var hit = Object.keys(map).filter(function (k) { return map[k].alternatives.indexOf(o.predicate) >= 0; })[0];
      return hit || o.predicate;
    }
    if (ctx.focus) focus(ctx.focus.obj, ctx.focus.type);
    return {
      focus: focus,
      refresh: function (nm) { m = nm; cShowAll = false; aShowAll = false; limit = PAGE; render(); },
      unmount: function () { F.widgets.releaseWithin(el); live.instance = null; }
    };
  }
});

Cart.matrixView = {
  LARGE_MATRIX_THRESHOLD: LARGE_MATRIX_THRESHOLD,
  LARGE_MATRIX_CAP: LARGE_MATRIX_CAP,
  ADJ_GUARD_CAP: ADJ_GUARD_CAP,
  typeCounts: typeCounts,
  applyLargeMatrixGuard: applyLargeMatrixGuard
};

Cart.translator({name: 'Fill in matrix', from: 'missing-facet', gesture: 'left', view: 'matrix', priority: 4,
  test: function (o, ctx) { return ctx.view === 'matrix' && !!live.instance && live.instance.mode() === 'completeness'; },
  doc: function (o) { return 'Fill ' + o.predicate + ' in the slot filler'; },
  run: function (o) { live.instance.fill(o); }});
Cart.translator({name: 'Add to Bulk Tell', from: 'missing-facet', gesture: 'middle', view: 'matrix', priority: 4,
  test: function (o, ctx) { return ctx.view === 'matrix' && !!live.instance && live.instance.mode() === 'completeness'; },
  doc: 'Add or remove this cell in the Bulk Tell selection',
  run: function (o) { live.instance.add(o); }});
Cart.translator({name: 'Compare in Matrix', from: 'entity', view: 'matrix',
  test: function (q, ctx) { return !!ctx.model && !!ctx.model.entity(q); },
  run: function (q, ctx) {
    ctx.select(q, true);
    var saved = Cart.dom.storeJson('cart.matrix') || {};
    saved.mode = 'compare';
    Cart.dom.storeJson('cart.matrix', saved);
    if (ctx.view === 'matrix' && live.instance) live.instance.compare();
    else ctx.navigate('matrix', q, 'entity');
  }});
