'use strict';
var d = Cart.dom, h = d.h, P = Cart.present, S = Cart.store;

function fmtPct(pct) {
  if (pct === null || pct === undefined) return '—';
  return (pct === Math.floor(pct) ? String(pct) : pct.toFixed(1)) + '%';
}

function pctClass(pct) {
  if (pct === null || pct === undefined) return 'mut';
  if (pct >= 100) return 'sc-ok';
  if (pct <= 0) return 'sc-bad';
  return 'sc-warn';
}

function anchorManifest(a) {
  var key = a && a.anchor_key ? String(a.anchor_key) : '';
  var idx = key.indexOf(':');
  if (idx > 0) return key.slice(0, idx);
  if (a && a.source_path && String(a.source_path).trim()) return String(a.source_path).trim();
  return '(other)';
}

function manifestCoverage(m) {
  if (!m || !m.anchors || !m.anchors.size) return [];
  var byManifest = new Map();
  m.anchors.forEach(function (a) {
    var name = anchorManifest(a);
    var row = byManifest.get(name);
    if (!row) {
      row = {manifest: name, total: 0, cataloged: 0, outOfScope: 0, uncataloged: 0, pct: 100};
      byManifest.set(name, row);
    }
    row.total++;
    if (a.coverage_status === 'cataloged') row.cataloged++;
    else if (a.coverage_status === 'out-of-scope') row.outOfScope++;
    else row.uncataloged++;
  });
  var rows = [];
  byManifest.forEach(function (row) {
    row.pct = row.total ? Math.round(((row.cataloged + row.outOfScope) / row.total) * 100) : 100;
    rows.push(row);
  });
  rows.sort(function (a, b) {
    if (b.uncataloged !== a.uncataloged) return b.uncataloged - a.uncataloged;
    if (b.total !== a.total) return b.total - a.total;
    return a.manifest < b.manifest ? -1 : a.manifest > b.manifest ? 1 : 0;
  });
  return rows;
}

function symbolCoverage(m) {
  if (!m || !m.anchors || !m.anchors.size) return null;
  var cataloged = 0, outOfScope = 0, uncataloged = [];
  m.anchors.forEach(function (a) {
    if (a.coverage_status === 'cataloged') cataloged++;
    else if (a.coverage_status === 'out-of-scope') outOfScope++;
    else uncataloged.push(a);
  });
  uncataloged.sort(function (a, b) {
    var ka = String(a.anchor_key || ''), kb = String(b.anchor_key || '');
    return ka < kb ? -1 : ka > kb ? 1 : 0;
  });
  var total = cataloged + outOfScope + uncataloged.length;
  var covered = cataloged + outOfScope;
  return {
    total: total,
    cataloged: cataloged,
    outOfScope: outOfScope,
    uncatalogedCount: uncataloged.length,
    covered: covered,
    pct: total > 0 ? Math.round((covered / total) * 1000) / 10 : 100,
    catalogedPct: total > 0 ? Math.round((cataloged / total) * 1000) / 10 : 0,
    outOfScopePct: total > 0 ? Math.round((outOfScope / total) * 1000) / 10 : 0,
    uncataloged: uncataloged
  };
}

function schemaFacetCompleteness(m) {
  if (!m || !m.schema || !m.schema.size) return null;
  var parentTypes = new Set();
  m.schema.forEach(function (card) {
    if (card && card.parent_type) parentTypes.add(card.parent_type);
  });
  var entitiesByType = new Map();
  m.entities.forEach(function (e) {
    if (e.is_stub || !e.type) return;
    var list = entitiesByType.get(e.type);
    if (!list) entitiesByType.set(e.type, list = []);
    list.push(e);
  });
  var rows = [];
  var totalChecks = 0, totalAsserted = 0, totalVerifiedNone = 0, totalTaxonomyRoots = 0, totalUnchecked = 0;
  Array.from(m.schema.keys()).sort().forEach(function (type) {
    var preds = m.expectedPredicates(type);
    if (!preds.length) return;
    var ents = entitiesByType.get(type) || [];
    if (!ents.length && parentTypes.has(type)) return;
    preds.forEach(function (pred) {
      var asserted = 0, verifiedNone = 0, taxonomyRoots = 0, unchecked = 0;
      ents.forEach(function (e) {
        var facts = m.factsAbout(e.qid, pred);
        var hasPos = facts.some(function (f) { return !S.isAbsentFact(f); });
        var hasAbs = facts.some(S.isAbsentFact);
        if (hasPos) asserted++;
        else if (hasAbs) verifiedNone++;
        else if (m.isTaxonomyRoot(e.qid, pred)) taxonomyRoots++;
        else unchecked++;
      });
      var n = ents.length;
      var complete = asserted + verifiedNone + taxonomyRoots;
      totalChecks += n;
      totalAsserted += asserted;
      totalVerifiedNone += verifiedNone;
      totalTaxonomyRoots += taxonomyRoots;
      totalUnchecked += unchecked;
      rows.push({
        type: type,
        predicate: pred,
        entities: n,
        asserted: asserted,
        verifiedNone: verifiedNone,
        taxonomyRoots: taxonomyRoots,
        unchecked: unchecked,
        complete: complete,
        pct: n > 0 ? Math.round((complete / n) * 1000) / 10 : null
      });
    });
  });
  if (!rows.length) return null;
  var totalComplete = totalAsserted + totalVerifiedNone + totalTaxonomyRoots;
  return {
    rows: rows,
    totalChecks: totalChecks,
    totalAsserted: totalAsserted,
    totalVerifiedNone: totalVerifiedNone,
    totalTaxonomyRoots: totalTaxonomyRoots,
    totalUnchecked: totalUnchecked,
    totalComplete: totalComplete,
    overallPct: totalChecks > 0 ? Math.round((totalComplete / totalChecks) * 1000) / 10 : null
  };
}

function contradictionFindings(findings) {
  var absence = [], singleValued = [];
  (findings || []).forEach(function (f) {
    if (!f) return;
    if (f.kind === 'absence-contradiction') absence.push(f);
    else if (f.kind === 'single-valued-contradiction') singleValued.push(f);
  });
  var all = absence.concat(singleValued);
  return {total: all.length, absence: absence, singleValued: singleValued, all: all};
}

function computeScorecard(m, findings) {
  return {
    symbols: symbolCoverage(m),
    manifests: manifestCoverage(m),
    facets: schemaFacetCompleteness(m),
    contradictions: contradictionFindings(findings)
  };
}

function renderContradictions(contra) {
  if (!contra || !contra.total) return null;
  return h('div', {'class': 'sc-sec sc-contra', role: 'region', 'aria-label': 'Blocking contradictions'},
    h('div', {'class': 'sc-sh'},
      h('strong', null, 'Contradictions'), ' ',
      d.pill(contra.total + ' blocking', 'blocking'),
      contra.absence.length ? [' ', d.pill('absence-contradiction: ' + contra.absence.length, 'blocking')] : null,
      contra.singleValued.length ? [' ', d.pill('single-valued-contradiction: ' + contra.singleValued.length, 'blocking')] : null),
    d.more(contra.all, 30, function (f) {
      var pred = f.detail && f.detail.predicate ? f.detail.predicate : null;
      var subjects = (f.subjects || []).map(function (q, i) { return [i ? ', ' : '', P(q, 'entity')]; });
      var note = f.kind === 'absence-contradiction'
        ? 'verified absent conflicts with live positive assertion(s)'
        : 'conflicting distinct values on single-valued predicate';
      return h('li', {'class': 'sc-citem'},
        d.pill(f.kind, 'blocking'), ' ',
        subjects,
        pred ? [' · ', P(pred, 'predicate')] : null,
        ' ', h('span', {'class': 'mut'}, '— ' + note), ' ',
        P(f, 'finding', {label: 'inspect', 'class': 'sc-inspect'}),
        f.detail ? d.raw('detail', f.detail) : null);
    }, h('ul', {'class': 'plain sc-clist'})));
}

function renderSymbolCoverage(sym, manifests) {
  if (!sym) return null;
  manifests = manifests || [];
  var catW = sym.total > 0 ? ((sym.cataloged / sym.total) * 100).toFixed(2) + '%' : '0%';
  var oosW = sym.total > 0 ? ((sym.outOfScope / sym.total) * 100).toFixed(2) + '%' : '0%';
  var manifestLabel = manifests.length + ' manifest' + (manifests.length === 1 ? '' : 's');
  var activeManifest = null;
  var manifestBtns = [];
  var uncatNode = null;
  var uncatSummary = null;
  var drawUncat = null;

  function setManifestFilter(manifest) {
    activeManifest = manifest || null;
    manifestBtns.forEach(function (entry) {
      var on = activeManifest === entry.manifest;
      entry.btn.classList.toggle('is-active', on);
      entry.btn.setAttribute('aria-pressed', on ? 'true' : 'false');
      entry.tr.classList.toggle('sc-mactive', on);
    });
    if (activeManifest && uncatNode) {
      uncatNode.open = true;
      uncatNode.setAttribute('open', '');
    }
    if (drawUncat) drawUncat();
  }

  if (sym.uncatalogedCount > 0) {
    var kinds = {};
    sym.uncataloged.forEach(function (a) { if (a.kind) kinds[a.kind] = 1; });
    var kindKeys = Object.keys(kinds).sort();
    var qIn = h('input', {type: 'search', size: '24', placeholder: 'filter anchor_key, kind, locator, title…', 'aria-label': 'Filter uncataloged anchors'});
    var kindSel = kindKeys.length > 1
      ? d.select([['', 'all kinds']].concat(kindKeys.map(function (k) { return [k, k]; })), '', {'aria-label': 'Anchor kind'})
      : null;
    var chipHost = h('span', {'class': 'sc-mchip-host'});
    var countEl = h('span', {'class': 'mut sc-ucount'});
    var listHost = h('div', {'class': 'sc-ulist'});
    uncatSummary = h('summary', null, 'Uncataloged anchors (' + sym.uncatalogedCount + ')');
    drawUncat = function () {
      var needle = qIn.value.trim().toLowerCase();
      var k = kindSel ? kindSel.value : '';
      var matched = sym.uncataloged.filter(function (a) {
        if (activeManifest && anchorManifest(a) !== activeManifest) return false;
        if (k && a.kind !== k) return false;
        if (!needle) return true;
        var hay = [a.anchor_key, a.kind, a.locator, a.title].filter(Boolean).join(' ').toLowerCase();
        return hay.indexOf(needle) >= 0;
      });
      if (activeManifest) {
        d.replace(chipHost,
          h('span', {'class': 'sc-mchip', 'data-manifest': activeManifest},
            'manifest: ',
            h('code', null, activeManifest),
            ' ',
            h('button', {
              type: 'button',
              'class': 'sc-mchip-clear',
              'aria-label': 'Clear manifest filter',
              title: 'Clear manifest filter',
              onclick: function () { setManifestFilter(null); }
            }, '×')));
      } else {
        d.clear(chipHost);
      }
      d.replace(uncatSummary, activeManifest
        ? 'Uncataloged anchors (' + sym.uncatalogedCount + ' — manifest: ' + activeManifest + ')'
        : 'Uncataloged anchors (' + sym.uncatalogedCount + ')');
      d.replace(countEl, matched.length + ' of ' + sym.uncatalogedCount + ' uncataloged');
      d.replace(listHost, matched.length
        ? d.more(matched, 50, function (a) {
          return h('li', {'class': 'sc-uitem'},
            P(a, 'anchor', {label: a.anchor_key}),
            a.kind ? [' ', h('span', {'class': 'pill'}, a.kind)] : null,
            a.locator && a.locator !== a.anchor_key ? [' ', h('code', {'class': 'sc-loc'}, a.locator)] : null,
            a.title && a.title !== a.anchor_key ? [' ', h('span', {'class': 'mut'}, '— ' + a.title)] : null);
        }, h('ul', {'class': 'plain'}))
        : h('p', {'class': 'mut'}, 'No uncataloged anchors match this filter.'));
    };
    qIn.addEventListener('input', d.debounce(drawUncat, 120));
    if (kindSel) kindSel.addEventListener('change', drawUncat);
    drawUncat();
    uncatNode = h('details', {'class': 'sc-uncat'},
      uncatSummary,
      h('div', {'class': 'bar sc-ubar'}, qIn, kindSel, chipHost, countEl),
      listHost);
  }

  var manifestNode = null;
  if (manifests.length > 0) {
    var hasIncompleteManifest = manifests.some(function (r) { return r.uncataloged > 0; });
    var collapseDefault = manifests.length > 8 && !hasIncompleteManifest;
    var mTable = h('div', {'class': 'sc-mwrap'},
      h('table', {'class': 'grid sc-table sc-mtable', 'aria-label': 'By Manifest'},
        h('thead', null, h('tr', null,
          h('th', null, 'Manifest'),
          h('th', {'class': 'sc-num'}, 'Total'),
          h('th', {'class': 'sc-num'}, 'Cataloged'),
          h('th', {'class': 'sc-num'}, 'Out of Scope'),
          h('th', {'class': 'sc-num'}, 'Uncataloged'),
          h('th', {'class': 'sc-num'}, '% Coverage'))),
        h('tbody', null, manifests.map(function (r) {
          var pCls = pctClass(r.pct);
          var btn = null;
          var nameCell = null;
          if (r.uncataloged > 0) {
            btn = h('button', {
              type: 'button',
              'class': 'sc-mbtn',
              'data-manifest': r.manifest,
              'aria-pressed': 'false',
              title: 'Filter uncataloged anchors to ' + r.manifest,
              onclick: function () { setManifestFilter(activeManifest === r.manifest ? null : r.manifest); }
            }, r.manifest);
            nameCell = btn;
          } else {
            nameCell = h('span', {'class': 'sc-mname'}, r.manifest);
          }
          var tr = h('tr', {'data-manifest': r.manifest},
            h('td', {'class': 'sc-manifest'}, nameCell),
            h('td', {'class': 'sc-num'}, String(r.total)),
            h('td', {'class': 'sc-num'}, String(r.cataloged)),
            h('td', {'class': 'sc-num' + (r.outOfScope ? '' : ' mut')}, String(r.outOfScope)),
            h('td', {'class': 'sc-num' + (r.uncataloged ? ' sc-warn' : ' mut')}, String(r.uncataloged)),
            h('td', {'class': 'sc-num sc-pct-cell ' + pCls},
              h('span', null, fmtPct(r.pct)),
              h('span', {'class': 'sc-mini', 'aria-hidden': 'true'},
                h('span', {'class': 'sc-mini-fill ' + pCls, style: {width: r.pct + '%'}}))));
          if (btn) manifestBtns.push({manifest: r.manifest, btn: btn, tr: tr});
          return tr;
        }))));
    var mSummary = collapseDefault
      ? h('summary', null, 'Manifest breakdown (' + manifestLabel + ') ', d.pill('100%', 'ok'))
      : h('summary', null, 'By Manifest (' + manifestLabel + ')');
    manifestNode = h('details', {'class': 'sc-manifests', open: !collapseDefault}, mSummary, mTable);
  }

  return h('div', {'class': 'sc-sec sc-symbols'},
    h('div', {'class': 'sc-sh'},
      h('strong', null, 'Symbol Enumeration Coverage'),
      h('span', {'class': 'sc-pct'},
        manifests.length ? [d.pill(manifestLabel, 'sc-mcount'), ' '] : null,
        h('span', {'class': 'mut'}, sym.covered + ' / ' + sym.total + ' '),
        d.pill(fmtPct(sym.pct), sym.pct >= 100 ? 'ok' : 'advisory'))),
    h('div', {'class': 'sc-bar', role: 'progressbar', 'aria-label': 'Symbol enumeration coverage',
      'aria-valuemin': '0', 'aria-valuemax': '100', 'aria-valuenow': String(sym.pct)},
    sym.cataloged ? h('div', {'class': 'sc-seg sc-seg-cat', style: {width: catW}, title: 'Cataloged: ' + sym.cataloged}) : null,
    sym.outOfScope ? h('div', {'class': 'sc-seg sc-seg-oos', style: {width: oosW}, title: 'Out of scope: ' + sym.outOfScope}) : null),
    h('div', {'class': 'sc-stats'},
      h('span', {'class': 'sc-stat'}, h('span', {'class': 'mut'}, 'Total '), h('strong', null, String(sym.total))),
      h('span', {'class': 'sc-stat'}, h('span', {'class': 'sc-sw sc-sw-cat', 'aria-hidden': 'true'}),
        h('span', {'class': 'mut'}, 'Cataloged '), h('strong', null, String(sym.cataloged))),
      h('span', {'class': 'sc-stat'}, h('span', {'class': 'sc-sw sc-sw-oos', 'aria-hidden': 'true'}),
        h('span', {'class': 'mut'}, 'Out of scope '), h('strong', null, String(sym.outOfScope))),
      h('span', {'class': 'sc-stat' + (sym.uncatalogedCount ? ' sc-warn' : '')},
        h('span', {'class': 'sc-sw sc-sw-unc', 'aria-hidden': 'true'}),
        h('span', {'class': 'mut'}, 'Uncataloged '), h('strong', null, String(sym.uncatalogedCount)))),
    manifestNode,
    uncatNode);
}

function renderSchemaFacets(facets) {
  if (!facets || !facets.rows.length) return null;
  var hasComplete = facets.rows.some(function (r) { return r.unchecked === 0; });
  var hasIncomplete = facets.rows.some(function (r) { return r.unchecked > 0; });
  var onlyInc = hasComplete && hasIncomplete
    ? h('input', {type: 'checkbox', 'aria-label': 'Show only incomplete facet rows'})
    : null;
  var host = h('div', {'class': 'sc-fwrap'});

  function rootNote(n) {
    if (!n) return null;
    return h('span', {'class': 'mut sc-root', title: n + ' taxonomy root' + (n === 1 ? '' : 's') + ' satisfied via incoming supertype/is-a'},
      ' (+' + n + ' root' + (n === 1 ? '' : 's') + ')');
  }

  function drawTable() {
    var rows = onlyInc && onlyInc.checked ? facets.rows.filter(function (r) { return r.unchecked > 0; }) : facets.rows;
    var prevType = null;
    d.replace(host, h('table', {'class': 'grid sc-table'},
      h('thead', null, h('tr', null,
        h('th', null, 'Type'),
        h('th', null, 'Predicate'),
        h('th', {'class': 'sc-num'}, 'Entities'),
        h('th', {'class': 'sc-num'}, 'Asserted'),
        h('th', {'class': 'sc-num'}, 'Verified None'),
        h('th', {'class': 'sc-num'}, 'Unchecked'),
        h('th', {'class': 'sc-num'}, '% Complete'))),
      h('tbody', null, rows.map(function (r) {
        var newGroup = prevType !== null && prevType !== r.type;
        prevType = r.type;
        var pCls = pctClass(r.pct);
        return h('tr', {'class': newGroup ? 'sc-group-start' : null},
          h('td', {'class': 'sc-type'}, P(r.type, 'type')),
          h('td', {'class': 'sc-pred'}, P(r.predicate, 'predicate')),
          h('td', {'class': 'sc-num'}, String(r.entities)),
          h('td', {'class': 'sc-num'}, String(r.asserted), rootNote(r.taxonomyRoots)),
          h('td', {'class': 'sc-num' + (r.verifiedNone ? ' sc-vnone' : ' mut')}, String(r.verifiedNone)),
          h('td', {'class': 'sc-num' + (r.unchecked ? ' sc-warn' : ' mut')}, String(r.unchecked)),
          h('td', {'class': 'sc-num sc-pct-cell ' + pCls},
            h('span', null, fmtPct(r.pct)),
            r.pct !== null ? h('span', {'class': 'sc-mini', 'aria-hidden': 'true'},
              h('span', {'class': 'sc-mini-fill ' + pCls, style: {width: r.pct + '%'}})) : null));
      })),
      h('tfoot', null, h('tr', null,
        h('th', {colspan: '2'}, 'Total (' + facets.rows.length + ' facet checks)'),
        h('td', {'class': 'sc-num'}, String(facets.totalChecks)),
        h('td', {'class': 'sc-num'}, String(facets.totalAsserted), rootNote(facets.totalTaxonomyRoots)),
        h('td', {'class': 'sc-num'}, String(facets.totalVerifiedNone)),
        h('td', {'class': 'sc-num' + (facets.totalUnchecked ? ' sc-warn' : '')}, String(facets.totalUnchecked)),
        h('td', {'class': 'sc-num ' + pctClass(facets.overallPct)}, fmtPct(facets.overallPct))))));
  }
  if (onlyInc) onlyInc.addEventListener('change', drawTable);
  drawTable();

  return h('div', {'class': 'sc-sec sc-facets'},
    h('div', {'class': 'sc-sh'},
      h('strong', null, 'Schema Facet Completeness'),
      h('span', {'class': 'sc-fctl'},
        onlyInc ? [d.field('only incomplete', onlyInc), ' '] : null,
        facets.totalChecks > 0 ? h('span', {'class': 'mut'}, facets.totalComplete + ' / ' + facets.totalChecks + ' ') : null,
        facets.overallPct !== null ? d.pill(fmtPct(facets.overallPct), facets.overallPct >= 100 ? 'ok' : 'advisory') : null)),
    host);
}

function renderScorecard(m, findings) {
  var sc = computeScorecard(m, findings);
  if (!sc.symbols && !sc.facets && !sc.contradictions.total) return null;
  return h('section', {'class': 'card scorecard', 'aria-label': 'Completeness Scorecard'},
    h('div', {'class': 'sc-head'},
      h('h3', null, 'Completeness Scorecard'),
      h('div', {'class': 'sc-badges'},
        sc.symbols ? d.pill('Symbols ' + fmtPct(sc.symbols.pct), sc.symbols.pct >= 100 ? 'ok' : 'advisory') : null,
        sc.facets && sc.facets.overallPct !== null
          ? d.pill('Facets ' + fmtPct(sc.facets.overallPct), sc.facets.overallPct >= 100 ? 'ok' : 'advisory')
          : null,
        sc.contradictions.total > 0
          ? d.pill(sc.contradictions.total + ' contradiction' + (sc.contradictions.total === 1 ? '' : 's'), 'blocking')
          : d.pill('0 contradictions', 'ok'))),
    renderContradictions(sc.contradictions),
    renderSymbolCoverage(sc.symbols, sc.manifests),
    renderSchemaFacets(sc.facets));
}

Cart.gaps = {
  anchorManifest: anchorManifest,
  manifestCoverage: manifestCoverage,
  symbolCoverage: symbolCoverage,
  schemaFacetCompleteness: schemaFacetCompleteness,
  contradictionFindings: contradictionFindings,
  computeScorecard: computeScorecard,
  renderScorecard: renderScorecard
};
Cart.gapsView = Cart.gaps;

Cart.registerView({
  id: 'gaps', label: 'Gaps & Gate', order: 30, needs: ['jsonl'],
  mount: function (el, ctx) {
    var unmounted = false, inspectSeq = 0, searchSeq = 0;
    var out = h('div', null);
    var q = h('input', {placeholder: 'entity name', size: '24', 'aria-label': 'Entity name'});
    var type = h('input', {placeholder: 'type slug (list_all)', size: '20', 'aria-label': 'Type slug'});
    var onlyIncomplete = h('input', {type: 'checkbox', 'aria-label': 'Only incomplete'});
    var search = h('div', null);
    var c = ctx.info;
    var mode = ctx.mode;
    var m = ctx.model;

    function inspect() {
      if (!c) { d.replace(out, h('p', {'class': 'mut'}, 'No cluster selected.')); return; }
      var s = ++inspectSeq;
      d.replace(out, d.loading());
      var tool = ctx.api.tool;
      var findingsJob = (m && m.findingsPromise)
        ? m.findingsPromise.then(function (fs) {
          if (m.findingsError) throw m.findingsError;
          return ['findings', fs || m.findings || []];
        })
        : (ctx.store && typeof ctx.store.findings === 'function' && ctx.store.peek && ctx.store.peek(c.id))
          ? ctx.store.findings(c.id).then(function (fs) {
            var cur = ctx.store.peek(c.id);
            if (cur && cur.findingsError) throw cur.findingsError;
            return ['findings', fs || []];
          })
          : tool('get_gaps', mode, {cluster: c.id}).then(function (r) { return ['findings', (r && r.findings) || []]; });
      var jobs = [findingsJob];
      if (!m && ctx.store && ctx.store.cluster) {
        jobs.push(ctx.store.cluster(c.id).then(function (mod) { m = mod; return ['model', mod]; }, function () { return ['model', null]; }));
      }
      if (c.layer_kind === 'source-catalog') {
        jobs.push(tool('check_catalog_gate', 'catalog', {cluster: c.id}).then(function (r) { return ['gate', r]; }, function (e) { return ['gateError', e]; }));
        jobs.push(tool('get_frontier', 'catalog', {cluster: c.id}).then(function (r) { return ['frontier', r]; }));
      } else if (mode !== 'design') {
        jobs.push(tool('get_frontier', mode, {cluster: c.id}).then(function (r) { return ['frontier', r]; }));
      }
      Promise.all(jobs).then(function (rs) {
        if (unmounted || s !== inspectSeq) return;
        var r = {};
        rs.forEach(function (p) { r[p[0]] = p[1]; });
        var findings = r.findings || [];
        var counts = {};
        findings.forEach(function (f) { if (f && f.kind) counts[f.kind] = (counts[f.kind] || 0) + 1; });
        r.gaps = {findings: findings, counts: counts};
        var scorecard = renderScorecard(m, findings);
        d.replace(out,
          scorecard,
          h('div', {'class': 'card'}, d.pill(c.layer_kind), ' ', d.pill(c.gate_status, c.gate_status), ' v' + c.version,
            r.gate ? h('div', null, 'Catalog gate: ', d.pill(r.gate.gate_status, r.gate.gate_status), ' ',
              Object.keys(r.gate.counters || {}).map(function (k) { return k + '=' + r.gate.counters[k]; }).join('  ')) : null,
            r.gateError ? h('div', {'class': 'mut'}, 'Catalog gate: ', r.gateError.message) : null,
            h('div', {'class': 'mut'}, Object.keys(counts).sort().map(function (k) { return k + ' ' + counts[k]; }).join(' · '))),
          findings.length ? Cart.render.findings(findings) : h('p', {'class': 'mut'}, 'No findings.'),
          r.frontier ? h('div', {'class': 'card'}, h('h3', null, 'Frontier stubs (' + r.frontier.total + ')'),
            d.more(r.frontier.stubs || [], 100, function (s) {
              return h('li', null, P(s.qid, 'entity'), s.inferred_meta_kind ? ' · ' + s.inferred_meta_kind : '',
                h('span', {'class': 'mut'}, ' referenced by ' + (s.referenced_by || []).length + ' fact(s)'));
            }, h('ul', {'class': 'plain'}))) : null,
          d.raw('Raw JSON', r));
      }).catch(function (e) { if (!unmounted && s === inspectSeq) d.replace(out, d.fail(e)); });
    }

    function runSearch() {
      if (!c) return;
      var s = ++searchSeq;
      var t = type.value.trim();
      var job = t
        ? ctx.api.tool('list_all', mode, {cluster: c.id, type: t, only_incomplete: onlyIncomplete.checked})
        : ctx.api.tool('resolve_entity', mode, {cluster: c.id, name: q.value.trim() || ' '});
      d.replace(search, d.loading('Searching…'));
      job.then(function (r) {
        if (unmounted || s !== searchSeq) return;
        var rows = [];
        if (r.exact) rows.push(h('li', null, h('strong', null, 'exact: '), P(r.exact, 'entity')));
        (r.candidates || []).forEach(function (cand) {
          rows.push(h('li', null, P(cand.qid, 'entity'), h('span', {'class': 'mut'}, ' ' + cand.match_kind + ' ' + Number(cand.score).toFixed(2) +
            (cand.matched_text ? ' "' + cand.matched_text + '"' : ''))));
        });
        (r.entities || []).forEach(function (e) {
          rows.push(h('li', null, P(e.qid, 'entity'), (e.missing_facets || []).length ? h('span', {'class': 'mut'}, ' missing: ' + e.missing_facets.join(', ')) : null));
        });
        d.replace(search, rows.length ? h('ul', {'class': 'plain'}, rows) : h('p', {'class': 'mut'}, 'No matches.'),
          r.degraded ? h('p', {'class': 'mut'}, 'Resolver degraded (' + r.resolver + ').') : null, d.raw('Raw JSON', r));
      }).catch(function (e) { if (!unmounted && s === searchSeq) d.replace(search, d.fail(e)); });
    }

    [q, type].forEach(function (i) { i.addEventListener('keydown', function (e) { if (e.key === 'Enter') runSearch(); }); });
    d.replace(el,
      h('div', {'class': 'bar'}, h('strong', null, c ? P(c.id, 'cluster') : 'no cluster'), d.button('Refresh', inspect)),
      out,
      h('h3', null, 'Entity search / browse'),
      h('div', {'class': 'bar'}, q, type, d.field('only incomplete', onlyIncomplete), d.button('Search', runSearch)),
      search);
    inspect();
    return {refresh: function (nm, nctx) { m = nm || m; if (nctx) { c = nctx.info; mode = nctx.mode; } inspect(); }, unmount: function () { unmounted = true; }};
  }
});
