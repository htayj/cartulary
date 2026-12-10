'use strict';
var d = Cart.dom, h = d.h, P = Cart.present, QV = Cart.queryView;

var VIEW = 'query';
var PAGE_SIZE = QV.PAGE_SIZE;
var GRAPH_SUBSET_CAP = QV.GRAPH_SUBSET_CAP;
var dlSeq = 0;

function copyQueryExport(text, label, count, customMsg) {
  var msg = customMsg || (count + ' matching ' + (count === 1 ? 'entity' : 'entities') + ' copied to clipboard.');
  d.copyText(text, {
    title: 'Copied ' + label,
    body: msg,
    fallbackTitle: customMsg ? label : (label + ' export (' + count + ' rows)'),
    ariaLabel: label
  });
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
      var bv = QV.boolVal(v.value);
      if (bv !== null) {
        nodes.push(h('span', {'class': 'attr-bool ' + (bv ? 'is-true' : 'is-false')},
          h('span', {'class': 'attr-bmark', 'aria-hidden': 'true'}, bv ? '✓' : '×'),
          bv ? 'true' : 'false'));
      } else {
        nodes.push(h('span', {'class': 'q-scalar'}, QV.formatScalar(v.value)));
      }
    }
  });
  if (resolved.values.length > maxShow) {
    var rest = resolved.values.slice(maxShow).map(function (v) {
      return v.kind === 'entity' ? (v.label || v.slug) : QV.formatScalar(v.value);
    }).join(', ');
    nodes.push(' ', h('span', {'class': 'mut q-more-vals', title: rest}, '+' + (resolved.values.length - maxShow)));
  }
  return h('span', {'class': 'q-cell-vals'}, nodes);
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
  var bv = QV.boolVal(val);
  if (bv !== null) {
    return h('span', {'class': 'attr-bool ' + (bv ? 'is-true' : 'is-false')},
      h('span', {'class': 'attr-bmark', 'aria-hidden': 'true'}, bv ? '✓' : '×'),
      bv ? 'true' : 'false');
  }
  if (typeof val === 'object') return h('code', {'class': 'q-scalar'}, JSON.stringify(val));
  return h('span', {'class': 'q-scalar'}, QV.formatScalar(val));
}

Cart.registerView({
  id: VIEW, label: 'Query', group: 'explore', order: 25, needs: ['jsonl'],
  mount: function (el, ctx) {
    var m = ctx.model;
    var inv = QV.buildInverseMap(m);
    var st = QV.getSavedState(m.id);
    if (!st.clauses || !st.clauses.length) st.clauses = [{predicate: '', op: 'eq', value: ''}];
    if (!st.pattern) st.pattern = QV.freshPatternState();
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

    var hashApplied = applyDecoded(QV.decodeQueryHash(ctx.hashQuery));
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

    function isViewOn(id, defaultOn) {
      return ctx.isEnabled ? !!ctx.isEnabled(id) : defaultOn;
    }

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
        if (!ev.ctrlKey && !ev.metaKey && !ev.altKey && !d.isTextInput(ev.target)) {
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
      if (!ev.ctrlKey && !ev.metaKey && !ev.altKey && !d.isTextInput(ev.target)) {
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
      var list = QV.getHistory(m.id);
      d.clear(historyEl);
      if (!list.length) { historyEl.hidden = true; return; }
      historyEl.hidden = false;
      d.add(historyEl,
        h('span', {'class': 'mut q-hist-lbl-h'}, 'Queries:'),
        list.map(function (item) {
          var cls = 'q-hist-chip' + (item.id === activeHistId ? ' active' : '') + (item.mode === 'pattern' ? ' is-pattern' : '');
          return h('button', {
            type: 'button', 'class': cls, 'data-hist-id': String(item.id),
            title: (item.mode === 'pattern' ? 'Pattern: ' : 'Faceted: ') + item.label + ' (' + item.count + ' at ' + QV.formatHistTime(item.ts) + ')',
            onclick: function () { restoreHistory(item); }
          },
          item.mode === 'pattern' ? h('span', {'class': 'q-hist-tag'}, '?var') : null,
          h('span', {'class': 'q-hist-txt'}, item.label),
          h('span', {'class': 'q-hist-meta mut'}, ' (' + item.count + ' · ' + QV.formatHistTime(item.ts) + ')'));
        }),
        list.length > 1 ? h('button', {
          type: 'button', 'class': 'q-hist-clear mut', title: 'Clear query history for this cluster',
          onclick: function () { QV.clearHistory(m.id); activeHistId = null; renderHistory(); }
        }, 'Clear') : null);
    }

    function restoreHistory(item) {
      if (!item) return;
      activeHistId = item.id;
      if (item.mode === 'pattern' && item.patternState) {
        st.mode = 'pattern';
        st.pattern = Object.assign(QV.freshPatternState(), item.patternState);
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
      var tc = QV.typeCounts(m, {excludeStubs: st.excludeStubs});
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
      var suggs = QV.valueSuggestions(m, st.type, pred, inv, 200, {excludeStubs: st.excludeStubs});
      suggs.forEach(function (s) {
        d.add(dl, h('option', {value: s.value, label: s.label + ' · ' + s.count}));
      });
    }

    function renderClauses() {
      var preds = QV.availablePredicates(m, st.type, inv, {excludeStubs: st.excludeStubs});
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
        var opSel = d.select(QV.OPERATORS.map(function (o) { return [o.id, o.label]; }), QV.normalizeOp(clause.op), {
          'aria-label': 'Filter operator ' + (idx + 1), 'class': 'q-op-sel'
        });
        var dlId = 'q-dl-' + (++dlSeq);
        var dl = h('datalist', {id: dlId});
        populateDatalist(dl, clause.predicate);
        var unary = QV.isUnaryOp(clause.op);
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
          var isU = QV.isUnaryOp(clause.op);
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
          if (clause.value === valInput.value) return;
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
      var presets = QV.suggestPresets(m, inv);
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
      var compassBtn = isViewOn('compass', false) ? h('button', {
        type: 'button', 'class': 'q-compass-btn',
        title: 'Open ' + row.name + ' in Compass',
        'aria-label': 'Open ' + row.name + ' in Compass',
        onclick: function () { ctx.navigate('compass', row.qid, 'entity'); }
      }, '⌖') : null;
      var entityCell = h('td', {'class': 'q-ent-cell'},
        h('span', {'class': 'q-ent-wrap'},
          P(row.qid, 'entity'),
          row.entity.is_stub ? d.metaBadge('stub') : null,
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
      var jtmsOn = isViewOn('jtms', true);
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
          var explainBtn = primaryFid && jtmsOn ? d.button('Explain', function (ev) {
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
        req = QV.buildPatternRequest(m.id, st.pattern);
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
          var hist = QV.recordHistory(m.id, {
            mode: 'pattern',
            key: JSON.stringify(req),
            label: QV.patternSummaryLabel(st.pattern.input),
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
      var res = QV.evaluateQuery(m, {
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
      var qs = QV.encodeQueryHash(st);
      if (!(opts && opts.skipHash) && ctx.setHashQuery) {
        ctx.setHashQuery(qs);
      }
      if (!(opts && opts.skipHistory)) {
        var hist = QV.recordHistory(m.id, {
          mode: 'faceted',
          key: qs || '__all__',
          label: QV.facetedSummaryLabel(st),
          count: res.totalMatches,
          spec: QV.cloneFacetedSpec(st)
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
      if (st.search === searchInput.value) return;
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

    var graphBtn = isViewOn('graph', true) ? d.button('Show in Graph', function () {
      if (!lastResult || !lastResult.totalMatches) return;
      var subset = QV.buildGraphSubset(m.id, lastResult, GRAPH_SUBSET_CAP);
      if (Cart.state) Cart.state.graphSubset = subset;
      ctx.navigate('graph', null, null, {clearFocus: true});
    }, {'class': 'act q-graph-btn', disabled: true, title: 'Open matched entities in Graph'}) : null;

    var linkBtn = d.button('Copy link', function () {
      var url = QV.buildShareUrl(m.id, st);
      copyQueryExport(url, 'link', lastResult ? lastResult.totalMatches : 0, 'Shareable query URL copied to clipboard.');
    }, {title: 'Copy shareable deep link URL for this query'});

    var tsvBtn = d.button('Copy TSV', function () {
      if (!lastResult) return;
      copyQueryExport(QV.formatTsv(lastResult), 'TSV', lastResult.totalMatches);
    }, {title: 'Copy all matching rows as tab-separated values'});

    var jsonBtn = d.button('Copy JSON', function () {
      if (!lastResult) return;
      copyQueryExport(QV.formatJson(lastResult), 'JSON', lastResult.totalMatches);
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
        if (applyDecoded(QV.decodeQueryHash(qs))) {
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
        inv = QV.buildInverseMap(m);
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
