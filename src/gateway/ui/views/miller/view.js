'use strict';
var d = Cart.dom, h = d.h, P = Cart.present, S = Cart.store, F = Cart.forms;

var LAYERS = ['general', 'source-catalog', 'synthesis', 'app-design'];
var GATE_GLYPH = {ready: '✓', blocked: '✗', draft: '·', 'stale-under-reweight': '⟳'};
var ROW_LIMIT = 400;
var live = {instance: null, memory: {}};

function metaBadge(kind) { return h('span', {'class': 'meta meta-' + kind}, kind); }

function isTyping(el) {
  var t = el && el.tagName;
  return t === 'INPUT' || t === 'TEXTAREA' || t === 'SELECT';
}

function col2Items(m) {
  var items = [];
  var all = 0, stubs = 0, metas = {};
  m.entities.forEach(function (e) {
    all++;
    if (e.is_stub) { stubs++; return; }
    (metas[e.meta_kind] = metas[e.meta_kind] || []).push(e);
  });
  items.push({key: 'all', label: 'All entities', count: all, depth: 0});
  var tree = F.slots.typeTree(m);
  F.slots.META_KINDS.concat(Object.keys(metas).filter(function (k) { return F.slots.META_KINDS.indexOf(k) < 0; })).forEach(function (meta) {
    var ents = metas[meta];
    if (!ents) return;
    items.push({key: 'meta:' + meta, label: meta, count: ents.length, depth: 0, meta: meta});
    tree.forEach(function (t) {
      var n = ents.filter(function (e) { return e.type && m.typeAncestors(e.type).indexOf(t.type) >= 0; }).length;
      if (n) items.push({key: 'type:' + meta + ':' + t.type, label: t.type, count: n, depth: t.depth + 1, meta: meta, type: t.type});
    });
  });
  if (stubs) items.push({key: 'stubs', label: 'frontier stubs', count: stubs, depth: 0});
  return items;
}

function matchesCol2(m, e, key) {
  if (!key || key === 'all') return true;
  if (key === 'stubs') return !!e.is_stub;
  var parts = key.split(':');
  if (e.is_stub || e.meta_kind !== parts[1]) return false;
  if (parts[0] === 'meta') return true;
  return !!e.type && m.typeAncestors(e.type).indexOf(parts.slice(2).join(':')) >= 0;
}

Cart.registerView({
  id: 'miller', label: 'Miller', group: 'explore', order: 80, needs: ['jsonl'],
  mount: function (el, ctx) {
    var m = ctx.model;
    var mem = live.memory[m.id] || (live.memory[m.id] = {col2: 'all', entity: null, col: 2, sort: 'name', filter: ''});
    var widths = d.storeJson('cart.miller.widths') || [170, 210, 260];
    var clusters = Cart.state.clusters || [];
    var rows = [[], [], [], []];
    var active = [-1, -1, -1, -1];
    var limit = ROW_LIMIT;
    var bodies = [0, 1, 2, 3].map(function (i) {
      return h('div', {'class': 'mcol-body', tabindex: '0', role: 'listbox', 'data-col': String(i),
        'aria-label': ['Clusters', 'Meta-kinds and types', 'Entities', 'Facts and backlinks'][i],
        onfocus: function () { setCol(i, false); }});
    });
    var filter = h('input', {type: 'search', 'class': 'mfilter', size: 12, placeholder: '/ filter', value: mem.filter, 'aria-label': 'Filter entities'});
    var sortSel = d.select([['name', 'name'], ['facts', 'facts ↓'], ['gaps', 'gaps ↓']], mem.sort, {'aria-label': 'Sort entities'});
    var c3count = h('span', {'class': 'mut'});
    var cols = [
      h('section', {'class': 'mcol'}, h('div', {'class': 'mcol-h'}, 'Cluster'), bodies[0]),
      h('section', {'class': 'mcol'}, h('div', {'class': 'mcol-h'}, 'Meta-kind / Type'), bodies[1]),
      h('section', {'class': 'mcol'}, h('div', {'class': 'mcol-h'}, 'Entity ', c3count, h('div', {'class': 'mcol-tools'}, filter, ' ', sortSel)), bodies[2]),
      h('section', {'class': 'mcol mcol-detail'}, h('div', {'class': 'mcol-h'}, 'Facts & backlinks'), bodies[3])
    ];
    var grid = h('div', {'class': 'mgrid'});
    var quick = null;
    var shareFocus = d.debounce(function (qid) { if (live.instance) ctx.setFocus(qid, 'entity'); }, 300);

    function layout() {
      grid.style.gridTemplateColumns = widths[0] + 'px 5px ' + widths[1] + 'px 5px ' + widths[2] + 'px 5px minmax(280px,1fr)';
    }

    function handle(i) {
      var hd = h('div', {'class': 'mhandle', role: 'separator', 'aria-orientation': 'vertical', 'aria-label': 'Resize column ' + (i + 1), tabindex: '-1'});
      hd.addEventListener('pointerdown', function (ev) {
        ev.preventDefault();
        var startX = ev.clientX, start = widths[i];
        hd.setPointerCapture(ev.pointerId);
        hd.classList.add('dragging');
        function move(e2) { widths[i] = Math.max(110, Math.min(640, start + e2.clientX - startX)); layout(); }
        function up() {
          hd.removeEventListener('pointermove', move);
          hd.removeEventListener('pointerup', up);
          hd.classList.remove('dragging');
          d.storeJson('cart.miller.widths', widths);
        }
        hd.addEventListener('pointermove', move);
        hd.addEventListener('pointerup', up);
      });
      return hd;
    }

    function setCol(i, focusIt) {
      mem.col = i;
      cols.forEach(function (c, j) { c.classList.toggle('mcol-active', j === i); });
      if (focusIt !== false && document.activeElement !== bodies[i]) bodies[i].focus();
    }

    function mark(c, i, scroll) {
      active[c] = i;
      rows[c].forEach(function (r, j) { r.el.classList.toggle('active', j === i); r.el.setAttribute('aria-selected', String(j === i)); });
      if (scroll !== false && rows[c][i]) rows[c][i].el.scrollIntoView({block: 'nearest'});
    }

    function row(c, item, content, cls) {
      var r = {item: item, el: h('div', {'class': 'mrow ' + (cls || ''), role: 'option', 'aria-selected': 'false'}, content)};
      var index = rows[c].length;
      r.el.addEventListener('click', function (ev) {
        setCol(c);
        if (ev.target.closest && ev.target.closest('.pres, button, input, select')) { mark(c, index, false); return; }
        choose(c, index, true);
      });
      rows[c].push(r);
      return r.el;
    }

    function choose(c, i, fromClick) {
      var r = rows[c][i];
      if (!r) return;
      mark(c, i);
      if (c === 0) { if (fromClick) openCluster(r.item.id); }
      else if (c === 1) { mem.col2 = r.item.key; renderC3(); renderC4(); }
      else if (c === 2) { mem.entity = r.item.qid; renderC4(); shareFocus(r.item.qid); }
    }

    function openCluster(id) {
      if (id && id !== m.id) ctx.navigate('miller', id, 'cluster');
    }

    function renderC1() {
      rows[0] = [];
      var groups = {};
      clusters.forEach(function (c) { (groups[c.layer_kind] = groups[c.layer_kind] || []).push(c); });
      var out = [];
      LAYERS.concat(Object.keys(groups).filter(function (k) { return LAYERS.indexOf(k) < 0; })).forEach(function (layer) {
        if (!groups[layer]) return;
        out.push(h('div', {'class': 'mgroup'}, layer));
        groups[layer].forEach(function (c) {
          out.push(row(0, c, [h('span', {'class': 'mglyph', title: 'gate ' + c.gate_status}, GATE_GLYPH[c.gate_status] || '?'), ' ',
            P(c.id, 'cluster')], c.id === m.id ? 'current' : ''));
        });
      });
      d.replace(bodies[0], out.length ? out : h('p', {'class': 'mut'}, 'No clusters.'));
      var cur = rows[0].map(function (r) { return r.item.id; }).indexOf(m.id);
      mark(0, cur, false);
    }

    function renderC2() {
      rows[1] = [];
      var items = col2Items(m);
      if (!items.some(function (it) { return it.key === mem.col2; })) mem.col2 = 'all';
      d.replace(bodies[1], items.map(function (it) {
        var label = it.type ? P(it.type, 'type', {label: it.label}) : it.meta ? metaBadge(it.meta) : h('strong', null, it.label);
        var node = row(1, it, [label, ' ', h('span', {'class': 'mut'}, '(' + it.count + ')')], 'depth' + Math.min(it.depth, 6));
        node.style.paddingLeft = (4 + it.depth * 12) + 'px';
        return node;
      }));
      mark(1, items.map(function (it) { return it.key; }).indexOf(mem.col2), false);
    }

    function entityList() {
      var q = mem.filter.trim().toLowerCase();
      var list = m.sortedEntities().filter(function (e) {
        if (!matchesCol2(m, e, mem.col2)) return false;
        if (!q) return true;
        return [e.qid, e.canonical_name].concat(e.aliases || []).join(' ').toLowerCase().indexOf(q) >= 0;
      });
      var stats = new Map();
      list.forEach(function (e) { stats.set(e.qid, {c: F.slots.completeness(m, e.qid), n: m.factsAbout(e.qid).length}); });
      if (mem.sort === 'facts') list.sort(function (a, b) { return stats.get(b.qid).n - stats.get(a.qid).n; });
      else if (mem.sort === 'gaps') list.sort(function (a, b) { return stats.get(b.qid).c.missing - stats.get(a.qid).c.missing; });
      else list.sort(function (a, b) { return m.label(a.qid).toLowerCase() < m.label(b.qid).toLowerCase() ? -1 : 1; });
      return {list: list, stats: stats};
    }

    function renderC3() {
      rows[2] = [];
      var r = entityList();
      var pendingSubjects = {};
      Cart.cmd.pendingFacts(m.id).forEach(function (f) { pendingSubjects[f.subject] = 1; });
      d.replace(c3count, h('span', null, '(' + r.list.length + ')'));
      var shown = r.list.slice(0, limit);
      var out = shown.map(function (e) {
        var st = r.stats.get(e.qid);
        return row(2, e, [h('span', {'class': 'mglyph comp-' + st.c.cls, title: st.c.label}, st.c.glyph), ' ',
          P(e.qid, 'entity'), st.c.missing ? h('span', {'class': 'mut mmiss'}, ' −' + st.c.missing) : null,
          pendingSubjects[e.qid] ? h('span', {'class': 'mpend', title: 'queued edits'}, ' ✎') : null], pendingSubjects[e.qid] ? 'pending' : '');
      });
      if (r.list.length > shown.length) {
        out.push(h('button', {type: 'button', 'class': 'more', onclick: function () { limit += ROW_LIMIT; renderC3(); }},
          '**MORE** (' + (r.list.length - shown.length) + ')'));
      }
      d.replace(bodies[2], out.length ? out : h('p', {'class': 'mut'}, 'No entities.'));
      var idx = rows[2].map(function (x) { return x.item.qid; }).indexOf(mem.entity);
      mark(2, idx, false);
    }

    function quickTell(qid) {
      if (!F.slots.canTell(m)) {
        return h('p', {'class': 'mut mqt'}, 'Synthesis clusters change through derivations (Alignment view); tell is not available in synthesize mode.');
      }
      var info = null;
      var value = null;
      var holder = h('span', null);
      var needAnchors = m.layer === 'source-catalog' && !F.slots.anchorKeysFor(m, [qid]).length;
      var anchors = needAnchors ? F.widgets.anchorPicker({model: function () { return m; }}) : null;
      function buildValue() {
        info = F.slots.predicateInfo(m, pred.value());
        value = F.widgets.valueEditor({model: function () { return m; }, kind: info.valueKind,
          kinds: info.defined || info.pillar ? [info.valueKind].concat(info.valueKind === 'literal' ? ['json'] : []) : ['entity', 'literal', 'json'],
          choices: info.choices, allowedValues: info.allowedValues, datatype: info.literalDatatype,
          rangeTypes: info.rangeTypes, defaultValue: info.defaultValue,
          label: 'Value', prompt: 'Use as ' + pred.value() + ' of ' + m.label(qid), size: 22});
        value.onEnter(submit);
        d.replace(holder, value);
      }
      var pred = F.widgets.predicateSelect({model: function () { return m; }, qid: qid, onChange: function () { if (value) buildValue(); }});
      function submit() {
        var p = pred.value();
        if (!p) { pred.select.focus(); return; }
        var obj;
        try { obj = value.object(); } catch (e) { Cart.toast('Quick-Tell', e.message, 'warn'); value.focus(); return; }
        var opts = {view: 'miller', label: 'tell ' + p + ' on ' + m.label(qid)};
        if (anchors) {
          if (!anchors.keys().length) { Cart.toast('Quick-Tell', 'Pick at least one source anchor: catalog facts must cite one.', 'warn'); return; }
          opts.source_anchor_keys = anchors.keys();
        }
        Cart.cmd.tell(m.id, [{subject: qid, predicate: p, object: obj}], opts).then(function () { value.clear(); value.focus(); }, function () {});
      }
      buildValue();
      var bar = h('div', {'class': 'mqt'}, h('span', {'class': 'mut'}, 'Quick-Tell '), pred, ' ', holder, ' ',
        d.button('Tell', submit, {'class': 'act primary'}), anchors ? h('div', {'class': 'mqt-anchors'}, h('span', {'class': 'mut'}, 'Source anchors (required in catalog):'), anchors) : null);
      bar.setPredicate = function (p) { pred.set(p); buildValue(); value.focus(); };
      bar.focus = function () { value.focus(); };
      return bar;
    }

    function retract(f) { return Cart.cmd.retractFact(m.id, f).catch(function () {}); }

    function renderC4() {
      rows[3] = [];
      F.widgets.releaseWithin(bodies[3]);
      quick = null;
      var qid = mem.entity;
      var e = qid ? m.entity(qid) : null;
      if (!e) { d.replace(bodies[3], h('p', {'class': 'mut'}, qid ? qid + ' is not in this cluster.' : 'Select an entity.')); return; }
      var own = m.entities.has(qid);
      var comp = F.slots.completeness(m, qid);
      var entries = F.slots.effectiveFacts(m, m.id, qid).sort(function (a, b) {
        return a.fact.predicate < b.fact.predicate ? -1 : a.fact.predicate > b.fact.predicate ? 1 : 0;
      });
      var factRows = entries.map(function (x) {
        var f = x.fact;
        var q = S.objectQid(f);
        var canUntell = own && !x.pending && !x.retracting && !!f.id && S.isLive(f);
        return row(3, x, [
          h('span', {'class': 'mpred'}, P(f.predicate, 'predicate')),
          h('span', {'class': 'mval'}, S.isAbsentFact(f)
            ? P(f, 'fact', {label: 'none (verified)', 'class': 'attr-absent', title: Cart.attrs ? Cart.attrs.absentTitle(f) : 'Verified absent'})
            : (q ? ['→ ', P(q, 'entity')] : P(f.object.literal, 'literal', {label: d.literalText(f.object.literal)})),
            f.id ? [' ', P(f, 'fact', {label: '•', title: 'fact ' + d.shortId(f.id) + ' (' + f.status + ')', 'class': 'mut'})] : h('span', {'class': 'mut'}, ' (queued)'),
            f.status === 'disputed' ? h('span', {'class': 'disputed'}, ' ⚠') : null),
          canUntell ? h('button', {type: 'button', 'class': 'mx', title: 'Untell (x)', 'aria-label': 'Untell ' + f.predicate,
            onclick: function () { retract(f); }}, '✕') : h('span', {'class': 'mx-none'})
        ], (x.pending ? 'pending ' : '') + (x.retracting ? 'pending retracted ' : '') + (f.status === 'disputed' ? 'disputed' : ''));
      });
      var missing = own ? m.facetStatus(qid).filter(function (s) { return s.reported && !s.satisfied && !(s.source === 'schema' && s.duplicatesPillar); }) : [];
      var incoming = m.byObject.get(qid) || [];
      quick = own ? quickTell(qid) : null;
      d.replace(bodies[3],
        h('div', {'class': 'mhead'}, h('strong', null, P(qid, 'entity')), ' ', metaBadge(e.is_stub ? 'stub' : e.meta_kind),
          e.type ? [' ', P(e.type, 'type')] : null, ' ', h('span', {'class': 'mglyph comp-' + comp.cls, title: comp.label}, comp.glyph + ' ' + comp.label),
          h('div', {'class': 'mut mqid'}, qid),
          e.summary ? h('div', {'class': 'msum'}, e.summary) : null,
          h('div', {'class': 'mactions'},
            ctx.isEnabled('inspector') ? d.button('Inspect', function () { ctx.navigate('inspector', qid, 'entity'); }) : null, ' ',
            ctx.isEnabled('frame') && own ? d.button('Frame', function () { ctx.navigate('frame', qid, 'entity'); }) : null)),
        h('div', {'class': 'msec'}, 'Facts (' + entries.length + ')'),
        factRows.length ? h('div', {'class': 'mfacts'}, factRows) : h('p', {'class': 'mut'}, 'No live facts.'),
        missing.length ? [h('div', {'class': 'msec'}, 'Missing facets (' + missing.length + ')'),
          h('div', {'class': 'mmissing'}, missing.map(function (s) {
            return [P({qid: qid, predicate: s.alternatives[0], cluster: m.id}, 'missing-facet', {label: s.alternatives.join(' | ')}), ' '];
          }))] : null,
        h('div', {'class': 'msec'}, 'Backlinks (' + incoming.length + ')'),
        incoming.length ? h('div', {'class': 'mback'}, d.more(incoming.slice().sort(function (a, b) { return a.predicate < b.predicate ? -1 : 1; }), 40, function (f) {
          return h('div', null, P(f.subject, 'entity'), ' ', h('span', {'class': 'mut'}, '—'), P(f.predicate, 'predicate'), h('span', {'class': 'mut'}, '→ '),
            P(f, 'fact', {label: '•', 'class': 'mut'}));
        })) : h('p', {'class': 'mut'}, 'None.'),
        quick);
    }

    function renderAll() {
      renderC1(); renderC2(); renderC3(); renderC4();
      setCol(mem.col, false);
    }

    function focusEntity(qid) {
      var e = m.entity(qid);
      if (!e || !m.entities.has(qid)) return false;
      if (!matchesCol2(m, e, mem.col2)) { mem.col2 = 'all'; renderC2(); }
      mem.entity = qid;
      renderC3();
      if (active[2] < 0 && mem.filter) { mem.filter = ''; filter.value = ''; renderC3(); }
      mark(2, active[2]);
      renderC4();
      setCol(2);
      return true;
    }

    function focusType(type) {
      var idx = rows[1].map(function (r) { return r.item.type; }).indexOf(type);
      if (idx < 0) return;
      setCol(1);
      choose(1, idx);
    }

    function onKey(ev) {
      if (Cart.context.top()) return;
      var t = ev.target;
      if (isTyping(t)) {
        if (ev.key === 'Escape') { ev.preventDefault(); t.blur(); setCol(t === filter ? 2 : mem.col); }
        else if (t === filter && ev.key === 'ArrowDown') { ev.preventDefault(); setCol(2); if (active[2] < 0) choose(2, 0); }
        else if (t === filter && ev.key === 'Enter') { ev.preventDefault(); setCol(2); choose(2, active[2] < 0 ? 0 : active[2]); }
        return;
      }
      if (t.classList && t.classList.contains('pres')) return;
      if (ev.altKey || ev.ctrlKey || ev.metaKey) return;
      var c = mem.col;
      var n = rows[c].length;
      if (ev.key === '/') { ev.preventDefault(); ev.stopPropagation(); filter.focus(); filter.select(); return; }
      if (ev.key === 'ArrowDown' || ev.key === 'ArrowUp') {
        ev.preventDefault();
        if (!n) return;
        var i = active[c] < 0 ? 0 : Math.max(0, Math.min(n - 1, active[c] + (ev.key === 'ArrowDown' ? 1 : -1)));
        if (c === 0) mark(0, i); else choose(c, i);
        return;
      }
      if (ev.key === 'ArrowRight') {
        ev.preventDefault();
        if (c === 0 && rows[0][active[0]] && rows[0][active[0]].item.id !== m.id) { openCluster(rows[0][active[0]].item.id); return; }
        if (c < 3) { setCol(c + 1); if (active[c + 1] < 0 && rows[c + 1].length && c + 1 < 3) choose(c + 1, 0); }
        return;
      }
      if (ev.key === 'ArrowLeft') { ev.preventDefault(); if (c > 0) setCol(c - 1); return; }
      if (ev.key === 'Home' || ev.key === 'End') { ev.preventDefault(); if (n) choose(c, ev.key === 'Home' ? 0 : n - 1); return; }
      if (ev.key === 'Enter') {
        ev.preventDefault();
        if (c === 0) { if (rows[0][active[0]]) openCluster(rows[0][active[0]].item.id); return; }
        if (c === 1) { setCol(2); if (active[2] < 0 && rows[2].length) choose(2, 0); return; }
        if (c === 2) { setCol(3); if (rows[3].length) mark(3, Math.max(0, active[3])); else if (quick) quick.focus(); return; }
        var cur = rows[3][active[3]];
        if (cur && quick && quick.setPredicate) quick.setPredicate(cur.item.fact.predicate);
        else if (quick) quick.focus();
        return;
      }
      if (ev.key === 't') { ev.preventDefault(); if (quick && quick.focus) quick.focus(); return; }
      if (ev.key === 'i' && mem.entity) { ev.preventDefault(); ctx.navigate('inspector', mem.entity, 'entity'); return; }
      if (ev.key === 'x' && c === 3) {
        var x = rows[3][active[3]];
        if (x && x.item.fact.id && !x.item.pending && !x.item.retracting) { ev.preventDefault(); retract(x.item.fact); }
      }
    }

    filter.addEventListener('input', d.debounce(function () { mem.filter = filter.value; limit = ROW_LIMIT; renderC3(); }, 120));
    sortSel.addEventListener('change', function () { mem.sort = sortSel.value; renderC3(); });
    d.add(grid, cols[0], handle(0), cols[1], handle(1), cols[2], handle(2), cols[3]);
    layout();
    var root = h('div', {'class': 'miller'},
      h('div', {'class': 'bar mbar'}, h('span', {'class': 'mut'},
        '↑↓ move · ←→ column · Enter open/edit · / filter · t tell · x untell · i inspect'),
        h('span', {'class': 'mlegend'}, h('span', {'class': 'comp-complete'}, '● complete'), ' ', h('span', {'class': 'comp-partial'}, '◐ partial'), ' ',
          h('span', {'class': 'comp-empty'}, '○ empty/stub'))),
      grid);
    root.addEventListener('keydown', onKey);
    d.replace(el, root);
    renderAll();
    var unmounted = false;
    ctx.store.clusters().then(function (list) { if (unmounted) return; clusters = list; renderC1(); }, function () {});
    live.instance = {focusEntity: focusEntity, focusType: focusType, setPredicate: function (p) { if (quick && quick.setPredicate) quick.setPredicate(p); }};
    if (ctx.focus && ctx.focus.obj && Cart.presentation.isa(ctx.focus.type, 'entity')) focusEntity(ctx.focus.obj);

    return {
      focus: function (obj, type) {
        if (Cart.presentation.isa(type, 'entity')) focusEntity(obj);
        else if (type === 'fact' && obj.subject) focusEntity(obj.subject);
        else if (type === 'missing-facet') { focusEntity(obj.qid); live.instance.setPredicate(obj.predicate); }
        else if (type === 'type') focusType(obj);
      },
      refresh: function (nm) {
        m = nm;
        clusters = Cart.state.clusters || clusters;
        renderAll();
      },
      unmount: function () { unmounted = true; F.widgets.releaseWithin(el); live.instance = null; }
    };
  }
});

Cart.translator({name: 'Browse in Miller', from: 'entity', gesture: 'left', view: 'miller', priority: 6,
  test: function (q, ctx) { return ctx.view === 'miller' && !!live.instance && !!ctx.model && ctx.model.entities.has(q); },
  doc: function (q) { return 'Browse ' + Cart.presentation.describe(q, 'entity') + ' in the Miller columns'; },
  run: function (q) { live.instance.focusEntity(q); }});
Cart.translator({name: 'Browse in Miller', from: 'entity', view: 'miller',
  test: function (q, ctx) { return ctx.view !== 'miller' && !!ctx.model && ctx.model.entities.has(q); },
  run: function (q, ctx) { ctx.navigate('miller', q, 'entity'); }});
Cart.translator({name: 'Browse type', from: 'type', gesture: 'left', view: 'miller', priority: 6,
  test: function (t, ctx) { return ctx.view === 'miller' && !!live.instance; },
  doc: function (t) { return 'Show entities of type ' + t; },
  run: function (t) { live.instance.focusType(t); }});
Cart.translator({name: 'Quick-Tell facet here', from: 'missing-facet', gesture: 'left', view: 'miller', priority: 3,
  test: function (o, ctx) { return ctx.view === 'miller' && !!live.instance; },
  doc: function (o) { return 'Fill ' + o.predicate + ' in the Quick-Tell bar'; },
  run: function (o) { live.instance.focusEntity(o.qid); live.instance.setPredicate(o.predicate); }});
