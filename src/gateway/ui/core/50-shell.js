'use strict';
var d = Cart.dom, h = d.h, A = Cart.api, S = Cart.store, P = Cart.present;

var views = new Map();
var state = Cart.state = {clusters: [], clusterId: null, info: null, model: null, view: null, split: null,
  focusKey: null, hashQuery: '', graphSubset: null, selection: new Set()};
var panes = [];
var selectionListeners = [];
var els = {};
var lastWriteText = '';
var lastWriteKind = '';

function registerView(spec) {
  if (!spec || !spec.id || typeof spec.mount !== 'function') throw new Error('registerView needs id and mount');
  views.set(spec.id, Object.assign({label: spec.id, order: 100, layers: '*', needs: []}, spec));
  if (els.tabs) renderTabs();
}

function urlViews() {
  var m = /[?&]views=([^&#]*)/.exec(location.search);
  if (!m) return null;
  return decodeURIComponent(m[1]).split(',').map(function (s) { return s.trim(); }).filter(Boolean);
}

function disabledViews() {
  var v = d.storeJson('cart.views');
  return v && Array.isArray(v.off) ? v.off : [];
}

function isEnabled(id) {
  if (!views.has(id)) return false;
  var only = urlViews();
  if (only) return only.indexOf(id) >= 0;
  return disabledViews().indexOf(id) < 0;
}

function orderedViews() {
  var list = [];
  views.forEach(function (v) { list.push(v); });
  return list.sort(function (a, b) { return (a.order - b.order) || (a.id < b.id ? -1 : 1); });
}

function enabledViews() { return orderedViews().filter(function (v) { return isEnabled(v.id); }); }

function applies(view, info) {
  if (!view || view.layers === '*' || !info) return true;
  return view.layers.indexOf(info.layer_kind) >= 0;
}

function enc(s) { return encodeURIComponent(s); }
function dec(s) { try { return decodeURIComponent(s); } catch (e) { return s; } }

var LEGACY_HASH = {synthesis: 'synthesis-legacy'};

function parseHash(hashStr) {
  var raw = String(hashStr !== undefined ? hashStr : (typeof location !== 'undefined' ? location.hash : '')).replace(/^#/, '');
  var qIdx = raw.indexOf('?');
  var pathPart = qIdx >= 0 ? raw.slice(0, qIdx) : raw;
  var query = qIdx >= 0 ? raw.slice(qIdx + 1) : '';
  var parts = pathPart.split('/').filter(function (x, i) { return i === 0 || x !== ''; }).map(dec);
  if (parts[0] === 'split') {
    return {split: [LEGACY_HASH[parts[1]] || parts[1], LEGACY_HASH[parts[2]] || parts[2]], cluster: parts[3] || null, focus: parts[4] || null, query: query};
  }
  return {view: LEGACY_HASH[parts[0]] || parts[0] || null, cluster: parts[1] || null, focus: parts[2] || null, query: query};
}

function buildHash(r) {
  var segs = r.split ? ['split', r.split[0], r.split[1]] : [r.view];
  if (r.cluster) segs.push(r.cluster);
  if (r.cluster && r.focus) segs.push(r.focus);
  var base = '#' + segs.map(function (s, i) { return i === 0 ? s : enc(s); }).join('/');
  var q = r.query ? String(r.query).replace(/^\?/, '') : '';
  return q ? base + '?' + q : base;
}

function focusKey(obj, type) {
  if (obj === null || obj === undefined) return null;
  var lin = Cart.presentation.lineage(type || 'entity');
  if (lin.indexOf('entity') >= 0) return String(obj);
  switch (type) {
    case 'fact': return 'fact:' + obj.id;
    case 'anchor': return 'anchor:' + obj.anchor_key;
    case 'justification': return 'just:' + obj.id;
    case 'cq': return 'cq:' + obj.cq_code;
    case 'derivation': return 'deriv:' + obj.id;
    case 'alignment': return 'align:' + obj.id;
    case 'finding': return (obj.subjects || [])[0] || null;
    case 'missing-facet': return obj.qid;
    case 'predicate': return 'pred:' + obj;
    case 'type': return 'type:' + obj;
    default: return null;
  }
}

function resolveFocus(model, key) {
  if (!key || !model) return null;
  var i = key.indexOf(':');
  var tag = i > 0 ? key.slice(0, i) : '', rest = i > 0 ? key.slice(i + 1) : key;
  if (tag === 'fact') { var f = model.facts.get(rest); return f ? {obj: f, type: 'fact', key: key} : null; }
  if (tag === 'anchor') { var a = model.anchors.get(rest); return a ? {obj: a, type: 'anchor', key: key} : null; }
  if (tag === 'just') {
    var found = null;
    model.justsByFact.forEach(function (js) { js.forEach(function (j) { if (j.id === rest) found = j; }); });
    return found ? {obj: found, type: 'justification', key: key} : null;
  }
  if (tag === 'cq') { var c = model.cqs.get(rest); return c ? {obj: c, type: 'cq', key: key} : null; }
  if (tag === 'deriv') { var dv = model.derivations.filter(function (x) { return x.id === rest; })[0]; return dv ? {obj: dv, type: 'derivation', key: key} : null; }
  if (tag === 'align') { var al = model.alignments.filter(function (x) { return x.id === rest; })[0]; return al ? {obj: al, type: 'alignment', key: key} : null; }
  if (tag === 'pred') return {obj: rest, type: 'predicate', key: key};
  if (tag === 'type') return {obj: rest, type: 'type', key: key};
  var e = model.entity(key);
  return {obj: key, type: e && e.is_stub ? 'stub' : 'entity', key: key};
}

function route() { return {view: state.view, split: state.split, cluster: state.clusterId, focus: state.focusKey, query: state.hashQuery || ''}; }

function go(r, replace) {
  var hash = buildHash(r);
  if (hash === location.hash) { apply(parseHash()); return; }
  if (replace) history.replaceState(null, '', hash);
  else history.pushState(null, '', hash);
  apply(parseHash());
}

function navigate(viewId, obj, type, opts) {
  opts = opts || {};
  var r = route();
  if (type === 'cluster') { r.cluster = obj; r.focus = null; r.query = ''; obj = null; }
  if (opts.cluster) { r.cluster = opts.cluster; r.focus = null; r.query = ''; }
  if (viewId) {
    if (viewId !== state.view) r.query = '';
    if (state.split && opts.pane !== undefined) r.split = opts.pane === 0 ? [viewId, state.split[1]] : [state.split[0], viewId];
    else if (state.split && state.split.indexOf(viewId) >= 0) r.split = state.split;
    else { r.split = null; r.view = viewId; }
  }
  if (opts.clearFocus) r.focus = null;
  if (opts.query !== undefined) r.query = opts.query || '';
  if (obj !== null && obj !== undefined) r.focus = focusKey(obj, type);
  go(r, opts.replace);
}

function setHashQuery(qs, opts) {
  var next = qs ? String(qs).replace(/^\?/, '') : '';
  if (next === (state.hashQuery || '')) return;
  state.hashQuery = next;
  var hash = buildHash(route());
  if (typeof history !== 'undefined' && typeof location !== 'undefined' && hash !== location.hash) {
    if (opts && opts.push) history.pushState(null, '', hash);
    else history.replaceState(null, '', hash);
  }
}

function setFocus(fromPane, obj, type) {
  var key = focusKey(obj, type);
  if (key === state.focusKey) return;
  state.focusKey = key;
  history.pushState(null, '', buildHash(route()));
  panes.forEach(function (p) {
    if (p !== fromPane && p.mounted && p.mounted.focus) {
      var rf = resolveFocus(state.model, key);
      if (rf) p.mounted.focus(rf.obj, rf.type);
    }
  });
}

function select(qid, on) {
  if (on === undefined) on = !state.selection.has(qid);
  if (on) state.selection.add(qid); else state.selection.delete(qid);
  selectionListeners.slice().forEach(function (fn) { try { fn(state.selection, qid, on); } catch (e) { setTimeout(function () { throw e; }); } });
  renderEditbar();
}

function makeCtx(pane) {
  var ctx = {
    view: pane.viewId, el: pane.el, store: S, present: P, cmd: Cart.cmd, dom: d, api: A,
    cluster: state.clusterId, info: state.info, model: pane.model || state.model, mode: A.modeFor(state.info),
    focus: resolveFocus(pane.model || state.model, state.focusKey), hashQuery: state.hashQuery || '',
    selection: state.selection,
    navigate: function (viewId, obj, type, opts) { navigate(viewId, obj, type, opts); },
    setFocus: function (obj, type) { setFocus(pane, obj, type); },
    setHashQuery: setHashQuery,
    select: select,
    onSelection: function (fn) { selectionListeners.push(fn); pane.cleanups.push(function () {
      selectionListeners = selectionListeners.filter(function (x) { return x !== fn; }); }); },
    sourceRef: function () { return Cart.cmd.sourceRef(pane.viewId); },
    refresh: function () { S.invalidate(state.clusterId); },
    isEnabled: isEnabled
  };
  return ctx;
}

function ctxFor(viewId) {
  var pane = panes.filter(function (p) { return p.viewId === viewId; })[0] || panes[0];
  if (pane && pane.ctx) return pane.ctx;
  return makeCtx({viewId: viewId, el: null, cleanups: []});
}

function unmountPane(p) {
  p.cleanups.forEach(function (fn) { try { fn(); } catch (e) { setTimeout(function () { throw e; }); } });
  p.cleanups = [];
  if (p.mounted && p.mounted.unmount) { try { p.mounted.unmount(); } catch (e) { setTimeout(function () { throw e; }); } }
  p.mounted = null;
}

function unmountAll() {
  panes.forEach(unmountPane);
  panes = [];
}

function mountPane(pane) {
  var view = views.get(pane.viewId);
  d.clear(pane.el);
  pane.el.setAttribute('data-view', pane.viewId);
  if (!view) { d.add(pane.el, d.fail('Unknown view "' + pane.viewId + '". It may be excluded by CARTULARY_UI_VIEWS or the Views menu.')); return; }
  if (!applies(view, state.info)) {
    d.add(pane.el, h('p', {'class': 'mut'}, view.label + ' applies to ' + view.layers.join(', ') + ' clusters; ' +
      state.clusterId + ' is ' + (state.info ? state.info.layer_kind : 'unknown') + '.'));
    return;
  }
  var needsModel = (view.needs || []).indexOf('jsonl') >= 0 || (view.needs || []).indexOf('model') >= 0;
  if (needsModel && !state.clusterId) { d.add(pane.el, h('p', {'class': 'mut'}, 'Choose a cluster above.')); return; }
  if (needsModel && !state.model) { d.add(pane.el, d.loading()); return; }
  pane.model = state.model;
  pane.ctx = makeCtx(pane);
  try {
    pane.mounted = view.mount(pane.el, pane.ctx) || {};
  } catch (e) {
    d.replace(pane.el, d.fail(e));
    setTimeout(function () { throw e; });
  }
}

function layoutPanes(ids) {
  unmountAll();
  d.clear(els.main);
  els.main.classList.toggle('split', ids.length > 1);
  ids.forEach(function (id, i) {
    var el = h('section', {'class': 'pane', 'data-view': id, 'aria-label': (views.get(id) || {label: id}).label});
    if (ids.length > 1) {
      d.add(els.main, h('div', {'class': 'pane-wrap'},
        h('div', {'class': 'pane-title'}, d.select(enabledViews().map(function (v) { return [v.id, v.label]; }), id, {
          'aria-label': 'View in pane ' + (i + 1),
          onchange: function (ev) { navigate(ev.target.value, null, null, {pane: i}); }})),
        el));
    } else {
      d.add(els.main, el);
    }
    panes.push({viewId: id, el: el, cleanups: [], mounted: null, ctx: null, model: null});
  });
  panes.forEach(mountPane);
}

var loadSeq = 0;
function loadModel(clusterId) {
  var seq = ++loadSeq;
  state.model = null;
  if (!clusterId) return Promise.resolve(null);
  return S.cluster(clusterId).then(function (m) {
    if (seq !== loadSeq) return null;
    state.model = m;
    return m;
  }, function (e) {
    if (seq !== loadSeq) return null;
    Cart.toast('Could not load ' + clusterId, d.fail(e), 'bad');
    return null;
  });
}

var current = {key: null};
function apply(r) {
  var enabled = enabledViews();
  if (!enabled.length) { d.replace(els.main, h('p', {'class': 'err'}, 'No views enabled. Open the Views menu.')); return; }
  var ids = r.split ? r.split.filter(function (id) { return views.has(id); }) : [r.view];
  if (!ids.length || !views.has(ids[0]) || !isEnabled(ids[0])) ids = [enabled[0].id];
  var cluster = r.cluster || state.clusterId || d.store('cart.cluster') || (state.clusters[0] && state.clusters[0].id) || null;
  if (cluster && state.clusters.length && !state.clusters.some(function (c) { return c.id === cluster; })) cluster = state.clusters[0].id;
  var clusterChanged = cluster !== state.clusterId;
  var prevQuery = state.hashQuery || '';
  var nextQuery = r.query || '';
  if (clusterChanged && state.graphSubset && state.graphSubset.cluster && state.graphSubset.cluster !== cluster) {
    state.graphSubset = null;
  }
  state.view = ids[0];
  state.split = ids.length > 1 ? ids : null;
  state.clusterId = cluster;
  state.focusKey = r.focus || null;
  state.hashQuery = nextQuery;
  state.info = state.clusters.filter(function (c) { return c.id === cluster; })[0] || null;
  if (cluster) d.store('cart.cluster', cluster);
  var key = ids.join('|') + '@' + cluster;
  renderHeader(); renderTabs(); renderEditbar(); renderStatus();
  if (key === current.key && !clusterChanged && state.model) {
    panes.forEach(function (p) {
      if (p.ctx) p.ctx.hashQuery = nextQuery;
      if (nextQuery !== prevQuery && p.mounted && p.mounted.onQuery) p.mounted.onQuery(nextQuery);
      var rf = resolveFocus(state.model, state.focusKey);
      if (p.mounted && p.mounted.focus && rf) p.mounted.focus(rf.obj, rf.type);
    });
    return;
  }
  current.key = key;
  if (clusterChanged || !state.model || state.model.id !== cluster) {
    layoutPanes(ids);
    loadModel(cluster).then(function (m) { if (m && current.key === key) { renderHeader(); renderStatus(); layoutPanes(ids); } });
  } else {
    layoutPanes(ids);
  }
}

function refreshAll() {
  return S.clusters(true).then(function (list) {
    state.clusters = list;
    state.info = list.filter(function (c) { return c.id === state.clusterId; })[0] || state.info;
    renderHeader(); renderStatus();
    return loadModel(state.clusterId);
  }).then(function () {
    var ids = state.split || [state.view];
    renderHeader(); renderStatus();
    panes.forEach(function (p) {
      if (p.mounted && p.mounted.refresh && state.model) {
        p.model = state.model;
        p.ctx.model = state.model;
        p.ctx.info = state.info;
        try { p.mounted.refresh(state.model, p.ctx); } catch (e) { setTimeout(function () { throw e; }); }
      }
    });
    if (panes.some(function (p) { return !(p.mounted && p.mounted.refresh); })) {
      var keep = panes.filter(function (p) { return p.mounted && p.mounted.refresh; });
      if (!keep.length) layoutPanes(ids);
      else panes.forEach(function (p) { if (!(p.mounted && p.mounted.refresh)) { unmountPane(p); mountPane(p); } });
    }
  }).catch(function (e) { Cart.toast('Refresh failed', d.fail(e), 'bad'); });
}

var FINDINGS_VIEWS = {cards: 1, inspector: 1, wiki: 1, alignment: 1, jtms: 1};
var scheduled = null;
function onInvalidate(id, detail) {
  if (detail && detail.kind === 'findings') {
    if (id === state.clusterId && state.model === detail.model) {
      panes.forEach(function (p) {
        if (!FINDINGS_VIEWS[p.viewId]) return;
        if (p.mounted && p.mounted.refresh) {
          p.model = state.model;
          p.ctx.model = state.model;
          try { p.mounted.refresh(state.model, p.ctx); } catch (e) { setTimeout(function () { throw e; }); }
        } else {
          unmountPane(p);
          mountPane(p);
        }
      });
    }
    return;
  }
  if (id && id !== state.clusterId && !(state.model && state.model.imports.has(id))) {
    S.clusters(true).then(function (list) { state.clusters = list; renderHeader(); });
    return;
  }
  clearTimeout(scheduled);
  scheduled = setTimeout(refreshAll, 60);
}

function popover(anchor, content) {
  closePopover();
  var el = h('div', {'class': 'popover', role: 'dialog'}, content);
  document.body.appendChild(el);
  var r = anchor.getBoundingClientRect();
  el.style.left = Math.max(4, Math.min(r.left, window.innerWidth - el.offsetWidth - 8)) + 'px';
  el.style.top = (r.bottom + 2) + 'px';
  els.popover = el;
  var first = el.querySelector('input,select,button');
  if (first) first.focus();
  el.addEventListener('keydown', function (ev) { if (ev.key === 'Escape') { closePopover(); anchor.focus(); } });
  return el;
}
function closePopover() { if (els.popover && els.popover.parentNode) els.popover.parentNode.removeChild(els.popover); els.popover = null; }

function viewsMenu(anchor) {
  var only = urlViews();
  var off = disabledViews();
  var boxes = orderedViews().map(function (v) {
    var cb = h('input', {type: 'checkbox', checked: off.indexOf(v.id) < 0, disabled: !!only, onchange: function () {
      var now = disabledViews().filter(function (x) { return x !== v.id; });
      if (!cb.checked) now.push(v.id);
      d.storeJson('cart.views', {off: now});
      renderTabs();
      if (!isEnabled(state.view)) go({view: (enabledViews()[0] || {}).id, cluster: state.clusterId});
    }});
    return h('label', {'class': 'menu-row'}, cb, ' ', v.label, h('span', {'class': 'mut'}, ' ' + v.id));
  });
  popover(anchor, [h('div', {'class': 'menu-title'}, 'Views'),
    only ? h('p', {'class': 'mut'}, 'Overridden by ?views=' + only.join(',') + ' in the URL.') : null,
    boxes,
    h('div', {'class': 'menu-foot'}, d.button('Show all', function () { d.storeJson('cart.views', null); renderTabs(); closePopover(); }),
      ' ', d.button('Close', closePopover))]);
}

function splitMenu(anchor) {
  if (state.split) { closePopover(); go({view: state.split[0], cluster: state.clusterId, focus: state.focusKey}); return; }
  var others = enabledViews().filter(function (v) { return v.id !== state.view; });
  var sel = d.select(others.map(function (v) { return [v.id, v.label]; }), others[0] ? others[0].id : null, {'aria-label': 'Second view'});
  popover(anchor, [h('div', {'class': 'menu-title'}, 'Split with'), sel, ' ',
    d.button('Split', function () {
      closePopover();
      go({split: [state.view, sel.value], cluster: state.clusterId, focus: state.focusKey});
    })]);
}

function setTheme(t) {
  var theme = (t === 'genera' || t === 'genera-inverted') ? t : 'neutral';
  d.store('cart.theme', theme);
  document.documentElement.setAttribute('data-theme', theme);
  if (els.root) els.root.setAttribute('data-theme', theme);
  renderHeader();
}

function clusterPicker() {
  var groups = {};
  state.clusters.forEach(function (c) { (groups[c.layer_kind] = groups[c.layer_kind] || []).push(c); });
  var sel = h('select', {'aria-label': 'Cluster', id: 'cluster-picker', onchange: function () { navigate(null, sel.value, 'cluster'); }});
  if (!state.clusters.length) d.add(sel, h('option', {value: ''}, '(no clusters)'));
  ['general', 'source-catalog', 'synthesis', 'app-design'].concat(Object.keys(groups)).forEach(function (layer) {
    if (!groups[layer]) return;
    var og = h('optgroup', {label: layer});
    groups[layer].forEach(function (c) { d.add(og, h('option', {value: c.id, selected: c.id === state.clusterId}, c.id)); });
    delete groups[layer];
    d.add(sel, og);
  });
  return sel;
}

function renderHeader() {
  if (!els.controls) return;
  var i = state.info;
  d.replace(els.controls,
    h('div', {'class': 'ctl-group'}, clusterPicker(),
      i ? P(i.id, 'cluster', {label: 'layer ' + i.layer_kind, 'class': 'pill layer'}) : null,
      i ? d.pill('gate ' + i.gate_status, i.gate_status) : null,
      i ? d.pill('v' + i.version + (state.model && state.model.version !== i.version ? ' (model v' + state.model.version + ')' : ''), 'version') : null,
      d.button('Refresh', function () { S.invalidate(state.clusterId); }, {title: 'DeCache: drop cached exports and findings, then reload'})),
    h('div', {'class': 'ctl-group'},
      d.button('Jump (/)', function () { openQuickJump(); }, {'class': 'act qj-trigger', title: 'Quick-Jump to any entity (/ or Ctrl-K)'}),
      d.button('Cmd (:)', function () { openCommandPalette(); }, {'class': 'act cp-trigger', title: 'Command Palette (:)'}),
      d.button('Views ▾', function (ev) { viewsMenu(ev.currentTarget); }, {'aria-haspopup': 'dialog'}),
      d.button(state.split ? 'Unsplit' : 'Split ▾', function (ev) { splitMenu(ev.currentTarget); }, {'aria-haspopup': 'dialog'}),
      d.field('Theme', d.select([['neutral', 'Neutral'], ['genera', 'Genera'], ['genera-inverted', 'Genera (Inverted)']], d.store('cart.theme') || 'neutral', {
        onchange: function (ev) { setTheme(ev.target.value); }}))));
}

function renderTabs() {
  if (!els.tabs) return;
  var active = state.split || [state.view];
  d.replace(els.tabs, enabledViews().map(function (v) {
    return h('button', {type: 'button', role: 'tab', 'data-tab': v.id, 'aria-selected': String(active.indexOf(v.id) >= 0),
      'class': applies(v, state.info) ? '' : 'na',
      onclick: function (ev) {
        if (ev.shiftKey && state.view !== v.id) go({split: [state.view, v.id], cluster: state.clusterId, focus: state.focusKey});
        else go({view: v.id, cluster: state.clusterId, focus: state.focusKey});
      }}, v.label);
  }));
}

function renderEditbar() {
  if (!els.editbar) return;
  var q = Cart.cmd.queue;
  var agentInput = h('input', {size: 18, value: A.agent(), 'aria-label': 'Agent id', title: 'Sent as X-Cartulary-Agent',
    onchange: function () { agentInput.value = A.setAgent(agentInput.value); renderStatus(); }});
  var refInput = h('input', {size: 26, value: d.store('cart.sourceRef') || '', placeholder: 'human-review:/ui/' + (state.view || 'view'),
    'aria-label': 'source_ref', onchange: function () { d.store('cart.sourceRef', refInput.value.trim() || null); }});
  var compareSel = d.select([['none', 'None'], ['changed', 'Changed'], ['all', 'All']], q.comparePolicy ? q.comparePolicy() : 'changed', {
    'aria-label': 'Compare policy', 'class': 'eb-compare',
    title: 'End Edits conflict comparison: None, Changed fields (default), or All fields on touched entities',
    onchange: function () { if (q.setComparePolicy) q.setComparePolicy(compareSel.value); }
  });
  var diffSel = d.select([['query', 'Query'], ['abort', 'Abort'], ['ignore', 'Ignore']], q.differenceAction ? q.differenceAction() : 'query', {
    'aria-label': 'Difference action', 'class': 'eb-diff-action',
    title: 'Action when concurrent differences are found at End Edits: Query (3-way merge), Abort, or Ignore',
    onchange: function () { if (q.setDifferenceAction) q.setDifferenceAction(diffSel.value); }
  });
  var queueCtl = q.isOpen()
    ? [h('strong', {'class': 'queue-open'}, 'Editing: ' + q.size() + ' queued'), ' ',
      d.field('Compare', compareSel), ' ',
      d.field('On diff', diffSel), ' ',
      d.button('End Edits', function () { q.end().catch(function () {}); }, {'class': 'act primary'}), ' ',
      d.button('Abort Edits', function () { q.abort(); })]
    : [d.button('Begin Edits', function () { q.begin(); }, {title: 'Queue writes and send them together with a version-conflict check'})];
  d.replace(els.editbar,
    d.field('Agent', agentInput), ' ', d.field('source_ref', refInput), ' ',
    h('span', {'class': 'queue'}, queueCtl), ' ',
    state.selection.size ? h('span', {'class': 'sel'}, 'selection: ' + state.selection.size + ' ',
      d.button('clear', function () { Array.from(state.selection).forEach(function (q2) { select(q2, false); }); })) : null,
    els.acceptBar);
}

function renderAccept(top) {
  if (!els.acceptBar) return;
  d.clear(els.acceptBar);
  els.acceptBar.hidden = !top;
  if (top) d.add(els.acceptBar, 'Accepting ' + top.accepting.join('|') + ' — ' + (top.prompt || '') + ' ',
    d.button('Cancel', function () { Cart.context.pop(); }));
}

function renderStatus() {
  if (!els.status) return;
  var i = state.info;
  d.replace(els.status,
    h('span', null, A.agent()), ' · ',
    h('span', null, 'queue ' + Cart.cmd.queue.size() + (Cart.cmd.queue.isOpen() ? ' (open)' : '')), ' · ',
    h('span', null, i ? i.id + ' v' + i.version + ' ' + i.gate_status : 'no cluster'), ' · ',
    h('span', {'class': 'last ' + lastWriteKind}, lastWriteText || 'no writes yet'));
}

function noteWrite(text, kind) { lastWriteText = text; lastWriteKind = kind || ''; renderStatus(); }

function invokeDefault(obj, type, gesture) {
  var p = {obj: obj, type: type, opts: {}};
  var ctx = ctxFor(state.view);
  var t = Cart.presentation.applicable(p, gesture || 'left', ctx)[0];
  if (t) return t.run(obj, ctx, p);
  return null;
}

function download(url) {
  var a = h('a', {href: url, download: ''});
  document.body.appendChild(a);
  a.click();
  document.body.removeChild(a);
}

function coreTranslators() {
  var T = Cart.translator;
  T({name: 'Open cluster', from: 'cluster', gesture: 'left', priority: 1, doc: function (id) { return 'Open ' + id; },
    run: function (id) { navigate(state.view, id, 'cluster'); }});
  T({name: 'Export JSONL', from: 'cluster', run: function (id) { download(A.exportUrl(id, 'jsonl')); }});
  T({name: 'Export TriG', from: 'cluster', run: function (id) { download(A.exportUrl(id, 'trig')); }});
  T({name: 'Export Statice', from: 'cluster', run: function (id) { download(A.exportUrl(id, 'statice')); }});
  T({name: 'Export Joshua', from: 'cluster', run: function (id) { download(A.exportUrl(id, 'joshua')); }});
  T({name: 'Add to selection', from: 'entity', test: function (q) { return !state.selection.has(q); }, run: function (q) { select(q, true); }});
  T({name: 'Remove from selection', from: 'entity', test: function (q) { return state.selection.has(q); }, run: function (q) { select(q, false); }});
  T({name: 'Copy qid', from: 'entity', run: function (q) { return navigator.clipboard ? navigator.clipboard.writeText(q) : null; }});
  T({name: 'Quick-Assert…', from: 'entity', priority: -1,
    test: function (q) { return !!(state.model && state.model.entities.has(q) && state.model.mode !== 'synthesize'); },
    run: function (q, ctx) { return Cart.cmd.quickAssert(state.clusterId, q, null, {view: ctx.view}); }});
  T({name: 'Quick-Assert facet', from: 'missing-facet', gesture: 'left', priority: 1,
    doc: function (o) { return 'Assert ' + o.predicate + ' for ' + (state.model ? state.model.label(o.qid) : o.qid); },
    run: function (o, ctx) { return Cart.cmd.quickAssert(o.cluster || state.clusterId, o.qid, o.predicate, {view: ctx.view}); }});
  T({name: 'Retract…', from: 'fact', priority: -1, doc: 'untell with a reason',
    test: function (f) { return !!(f && f.id && S.isLive(f) && !Cart.cmd.pendingRetractions(state.clusterId).has(f.id)); },
    run: function (f) { return Cart.cmd.retractFact(f.cluster || state.clusterId, f); }});
  T({name: 'Open first subject', from: 'finding', gesture: 'left', priority: -5,
    test: function (f) { return (f.subjects || []).length > 0; },
    doc: function (f) { return 'Open ' + f.subjects[0]; },
    run: function (f) { return invokeDefault(f.subjects[0], 'entity', 'left'); }});
  T({name: 'Open view', from: 'view', gesture: 'left', run: function (id) { navigate(id); }});
  T({name: 'Split with this view', from: 'view', gesture: 'middle', run: function (id) {
    go({split: [state.view, id], cluster: state.clusterId, focus: state.focusKey}); }});
  ['fact', 'justification', 'anchor', 'alignment', 'derivation', 'finding', 'cq', 'profile', 'missing-facet'].forEach(function (t) {
    T({name: 'Show raw JSON', from: t, priority: -10, run: function (o) { Cart.toast(t, h('pre', null, d.pretty(o)), '', true); }});
  });
}

var ENTITY_FOCUS_VIEWS = {inspector: 1, cards: 1, compass: 1, wiki: 1, frame: 1};

function isTextInput(el) {
  if (!el) return false;
  var tag = String(el.tagName || '').toUpperCase();
  return tag === 'INPUT' || tag === 'TEXTAREA' || tag === 'SELECT' || !!el.isContentEditable;
}

function fuzzySubseqScore(needle, hay) {
  if (!needle || !hay || needle.length > hay.length) return 0;
  var ni = 0, bonus = 0, run = 0, first = -1, last = -1;
  for (var i = 0; i < hay.length && ni < needle.length; i++) {
    if (hay.charAt(i) === needle.charAt(ni)) {
      if (first < 0) first = i;
      last = i;
      run++;
      bonus += run > 1 ? 6 : 0;
      if (i === 0 || /[\s\-_/#:]/.test(hay.charAt(i - 1))) bonus += 10;
      ni++;
    } else {
      run = 0;
    }
  }
  if (ni < needle.length) return 0;
  var span = last - first + 1;
  return 200 + bonus + Math.max(0, 40 - (span - needle.length) * 2);
}

function scoreField(q, text, exactBase, prefixBase, boundaryBase, substrBase) {
  if (!text) return 0;
  if (text === q) return exactBase;
  if (text.indexOf(q) === 0) return prefixBase;
  var idx = text.indexOf(q);
  if (idx > 0) {
    var prev = text.charAt(idx - 1);
    if (/[\s\-_/#:]/.test(prev)) return boundaryBase;
    return substrBase;
  }
  return 0;
}

function filterQuickJump(model, query, limit) {
  limit = limit || 25;
  if (!model || !model.entities) return [];
  var q = String(query || '').trim().toLowerCase();
  var tokens = q ? q.split(/\s+/).filter(Boolean) : [];
  var hits = [];
  model.entities.forEach(function (e) {
    var name = e.canonical_name || e.slug || e.qid;
    var nameLow = name.toLowerCase();
    var slug = e.slug || '';
    var slugLow = slug.toLowerCase();
    var type = e.type || e.meta_kind || '';
    var typeLow = type.toLowerCase();
    var aliases = e.aliases || [];
    var score = 0;
    if (!q) {
      score = e.is_stub ? 1 : 10;
    } else {
      score = Math.max(
        scoreField(q, nameLow, 1000, 820, 680, 560),
        scoreField(q, slugLow, 980, 800, 660, 540),
        scoreField(q, typeLow, 420, 380, 320, 280)
      );
      for (var ai = 0; ai < aliases.length; ai++) {
        var al = String(aliases[ai]).toLowerCase();
        var as = scoreField(q, al, 950, 760, 620, 500);
        if (as > score) score = as;
      }
      if (!score && tokens.length > 1) {
        var hay = [nameLow, slugLow, typeLow].concat(aliases.map(function (a) { return String(a).toLowerCase(); })).join(' ');
        var allMatch = tokens.every(function (tok) { return hay.indexOf(tok) >= 0; });
        if (allMatch) {
          var nameMatches = tokens.filter(function (tok) { return nameLow.indexOf(tok) >= 0 || slugLow.indexOf(tok) >= 0; }).length;
          score = 440 + nameMatches * 25;
        }
      }
      if (!score) {
        var compactQ = q.replace(/\s+/g, '');
        var fn = fuzzySubseqScore(compactQ, nameLow);
        var fs = fuzzySubseqScore(compactQ, slugLow);
        score = Math.max(fn, fs);
        if (!score) {
          for (var aj = 0; aj < aliases.length; aj++) {
            var fa = fuzzySubseqScore(compactQ, String(aliases[aj]).toLowerCase());
            if (fa > score) score = fa - 10;
          }
        }
      }
      if (!score) return;
      if (e.is_stub) score -= 15;
      score -= Math.min(20, Math.floor(nameLow.length / 8));
    }
    var sum = e.summary ? String(e.summary).trim() : '';
    var snippet = sum
      ? (sum.length > 96 ? sum.slice(0, 95) + '…' : sum)
      : (aliases.length ? 'aka ' + aliases.slice(0, 3).join(', ') : e.qid);
    hits.push({
      entity: e,
      qid: e.qid,
      name: name,
      nameLower: nameLow,
      slug: slug,
      type: type,
      isStub: !!e.is_stub,
      snippet: snippet,
      score: score
    });
  });
  hits.sort(function (a, b) {
    if (b.score !== a.score) return b.score - a.score;
    if (a.nameLower !== b.nameLower) return a.nameLower < b.nameLower ? -1 : 1;
    return a.qid < b.qid ? -1 : a.qid > b.qid ? 1 : 0;
  });
  return hits.slice(0, limit);
}

function jumpTargetView(shiftKey) {
  if (shiftKey && isEnabled('compass')) return 'compass';
  if (state.view && ENTITY_FOCUS_VIEWS[state.view]) return state.view;
  if (state.split && state.split.some(function (v) { return ENTITY_FOCUS_VIEWS[v]; })) return null;
  return isEnabled('inspector') ? 'inspector' : (state.view || 'inspector');
}

function closeQuickJump(restoreFocus) {
  if (!els.quickJump) return;
  var prev = els.quickJump.prevFocus;
  if (els.quickJump.parentNode) els.quickJump.parentNode.removeChild(els.quickJump);
  els.quickJump = null;
  if (restoreFocus && prev && document.contains && document.contains(prev) && prev.focus) prev.focus();
}

function openQuickJump() {
  closePopover();
  closeCommandPalette(false);
  if (els.quickJump) {
    var existingInput = els.quickJump.querySelector('input');
    if (existingInput) { existingInput.focus(); existingInput.select(); }
    return;
  }
  var prevFocus = document.activeElement;
  var activeIdx = 0;
  var currentHits = [];
  var input = h('input', {
    type: 'search', 'class': 'qj-input',
    placeholder: 'Jump to entity by name, slug, alias, or type…',
    'aria-label': 'Quick-Jump entity search',
    autocomplete: 'off', spellcheck: 'false'
  });
  var listEl = h('div', {'class': 'qj-list', role: 'listbox', 'aria-label': 'Matching entities'});

  function jumpTo(hit, shiftKey) {
    if (!hit) return;
    closeQuickJump(false);
    var target = jumpTargetView(shiftKey);
    navigate(target, hit.qid, 'entity');
  }

  function syncActive() {
    var items = listEl.querySelectorAll('.qj-item');
    for (var i = 0; i < items.length; i++) {
      var on = i === activeIdx;
      items[i].classList.toggle('active', on);
      items[i].setAttribute('aria-selected', String(on));
      if (on && items[i].scrollIntoView) items[i].scrollIntoView({block: 'nearest'});
    }
  }

  function renderHits() {
    if (!state.model) {
      currentHits = [];
      d.replace(listEl, h('div', {'class': 'qj-empty mut'}, 'No cluster loaded yet.'));
      return;
    }
    currentHits = filterQuickJump(state.model, input.value, 25);
    activeIdx = 0;
    if (!currentHits.length) {
      d.replace(listEl, h('div', {'class': 'qj-empty mut'}, 'No entities match "' + input.value.trim() + '".'));
      return;
    }
    d.replace(listEl, currentHits.map(function (hit, i) {
      var row = h('button', {
        type: 'button', role: 'option',
        'class': 'qj-item' + (i === activeIdx ? ' active' : ''),
        'aria-selected': String(i === activeIdx),
        onmouseenter: function () { activeIdx = i; syncActive(); },
        onclick: function (ev) { jumpTo(hit, ev.shiftKey); }
      },
      h('div', {'class': 'qj-row'},
        h('span', {'class': 'qj-name'}, hit.name),
        hit.type ? h('span', {'class': 'qj-type'}, hit.type) : null,
        hit.isStub ? h('span', {'class': 'meta meta-stub'}, 'stub') : null,
        hit.slug && hit.slug.toLowerCase() !== hit.nameLower ? h('span', {'class': 'qj-slug mut'}, hit.slug) : null),
      hit.snippet ? h('div', {'class': 'qj-snip mut'}, hit.snippet) : null);
      return row;
    }));
  }

  input.addEventListener('input', renderHits);
  input.addEventListener('keydown', function (ev) {
    if (ev.key === 'Escape') { ev.preventDefault(); ev.stopPropagation(); closeQuickJump(true); return; }
    if (ev.key === 'ArrowDown') {
      ev.preventDefault();
      if (currentHits.length) { activeIdx = (activeIdx + 1) % currentHits.length; syncActive(); }
      return;
    }
    if (ev.key === 'ArrowUp') {
      ev.preventDefault();
      if (currentHits.length) { activeIdx = (activeIdx - 1 + currentHits.length) % currentHits.length; syncActive(); }
      return;
    }
    if (ev.key === 'Enter') {
      ev.preventDefault();
      if (currentHits[activeIdx]) jumpTo(currentHits[activeIdx], ev.shiftKey);
    }
  });

  var box = h('div', {'class': 'qj-box', role: 'dialog', 'aria-modal': 'true', 'aria-label': 'Quick-Jump to entity'},
    h('div', {'class': 'qj-head'}, input),
    listEl,
    h('div', {'class': 'qj-foot mut'},
      '↑↓ move · Enter jump (' + (jumpTargetView(false) || 'current') + ') · Shift+Enter Compass · Esc close'));
  var backdrop = h('div', {'class': 'qj-backdrop', onmousedown: function (ev) {
    if (ev.target === backdrop) closeQuickJump(true);
  }}, box);
  backdrop.prevFocus = prevFocus;
  els.quickJump = backdrop;
  document.body.appendChild(backdrop);
  renderHits();
  input.focus();
}

function toggleQuickJump() {
  if (els.quickJump) closeQuickJump(true);
  else openQuickJump();
}

var THEME_CYCLE = ['neutral', 'genera', 'genera-inverted'];

function nextTheme() {
  var cur = d.store('cart.theme') || 'neutral';
  var i = THEME_CYCLE.indexOf(cur);
  return THEME_CYCLE[(i + 1) % THEME_CYCLE.length];
}

function buildCommands() {
  var q = Cart.cmd && Cart.cmd.queue;
  var editing = !!(q && q.isOpen());
  var cid = state.clusterId;
  var cmds = [
    {
      id: 'begin-edits', name: 'Begin Edits', category: 'Edit',
      keywords: 'queue batch transaction start edit mode',
      hint: editing ? 'already editing (' + q.size() + ' queued)' : 'queue writes until End Edits',
      run: function () { if (q) q.begin(); }
    },
    {
      id: 'end-edits', name: 'End Edits', category: 'Edit',
      keywords: 'commit flush save merge 3-way',
      hint: editing ? 'commit ' + q.size() + ' queued write(s)' : 'not in edit mode',
      run: function () { if (q) return q.end().catch(function () {}); }
    },
    {
      id: 'abort-edits', name: 'Abort Edits', category: 'Edit',
      keywords: 'cancel discard rollback drop queue',
      hint: editing ? 'discard ' + q.size() + ' queued write(s)' : 'not in edit mode',
      run: function () { if (q) q.abort(); }
    },
    {
      id: 'refresh', name: 'Refresh', category: 'Cluster',
      keywords: 'decache reload invalidate sync',
      hint: cid ? 'reload ' + cid : 'reload cluster',
      run: function () { S.invalidate(state.clusterId); }
    },
    {
      id: 'export-jsonl', name: 'Export JSONL', category: 'Export',
      keywords: 'download snapshot jsonl',
      hint: cid ? cid + ' (.jsonl)' : 'no cluster selected',
      run: function () { if (state.clusterId) download(A.exportUrl(state.clusterId, 'jsonl')); }
    },
    {
      id: 'export-trig', name: 'Export TriG', category: 'Export',
      keywords: 'download rdf trig quads',
      hint: cid ? cid + ' (.trig)' : 'no cluster selected',
      run: function () { if (state.clusterId) download(A.exportUrl(state.clusterId, 'trig')); }
    },
    {
      id: 'export-statice', name: 'Export Statice', category: 'Export',
      keywords: 'download lisp statice schema',
      hint: cid ? cid + ' (Statice Lisp)' : 'no cluster selected',
      run: function () { if (state.clusterId) download(A.exportUrl(state.clusterId, 'statice')); }
    },
    {
      id: 'export-joshua', name: 'Export Joshua', category: 'Export',
      keywords: 'download lisp joshua rules jtms',
      hint: cid ? cid + ' (Joshua Lisp)' : 'no cluster selected',
      run: function () { if (state.clusterId) download(A.exportUrl(state.clusterId, 'joshua')); }
    },
    {
      id: 'toggle-theme', name: 'Toggle Theme', category: 'UI',
      keywords: 'neutral genera inverted dark light appearance',
      hint: (d.store('cart.theme') || 'neutral') + ' → ' + nextTheme(),
      run: function () { setTheme(nextTheme()); }
    }
  ];
  enabledViews().forEach(function (v) {
    cmds.push({
      id: 'view:' + v.id,
      name: 'Switch View: ' + v.label,
      category: 'View',
      keywords: 'view open tab ' + v.id + ' ' + v.label,
      hint: v.id,
      run: function () { navigate(v.id); }
    });
  });
  return cmds;
}

function filterCommands(commands, query) {
  var q = String(query || '').trim().toLowerCase();
  if (!q) return commands.slice();
  var tokens = q.split(/\s+/).filter(Boolean);
  var scored = [];
  commands.forEach(function (cmd, idx) {
    var nameLow = String(cmd.name || '').toLowerCase();
    var catLow = String(cmd.category || '').toLowerCase();
    var kwLow = String(cmd.keywords || '').toLowerCase();
    var score = Math.max(
      scoreField(q, nameLow, 1000, 820, 680, 560),
      scoreField(q, catLow, 420, 380, 320, 280),
      scoreField(q, kwLow, 360, 320, 280, 220)
    );
    if (!score && tokens.length > 1) {
      var hay = nameLow + ' ' + catLow + ' ' + kwLow;
      if (tokens.every(function (t) { return hay.indexOf(t) >= 0; })) score = 440;
    }
    if (!score) {
      var compact = q.replace(/\s+/g, '');
      score = Math.max(fuzzySubseqScore(compact, nameLow), fuzzySubseqScore(compact, kwLow) - 30);
    }
    if (score > 0) scored.push({cmd: cmd, score: score, idx: idx});
  });
  scored.sort(function (a, b) { return (b.score - a.score) || (a.idx - b.idx); });
  return scored.map(function (s) { return s.cmd; });
}

function closeCommandPalette(restoreFocus) {
  if (!els.cmdPalette) return;
  var prev = els.cmdPalette.prevFocus;
  if (els.cmdPalette.parentNode) els.cmdPalette.parentNode.removeChild(els.cmdPalette);
  els.cmdPalette = null;
  if (restoreFocus && prev && document.contains && document.contains(prev) && prev.focus) prev.focus();
}

function openCommandPalette() {
  closePopover();
  closeQuickJump(false);
  if (els.cmdPalette) {
    var existing = els.cmdPalette.querySelector('input');
    if (existing) { existing.focus(); existing.select(); }
    return els.cmdPalette;
  }
  var prevFocus = document.activeElement;
  var allCmds = buildCommands();
  var currentHits = allCmds.slice();
  var activeIdx = 0;

  var input = h('input', {
    type: 'search', 'class': 'qj-input cp-input',
    placeholder: 'Type a command (Begin Edits, Switch View, Export Statice, Toggle Theme)…',
    'aria-label': 'Command palette filter',
    autocomplete: 'off', spellcheck: 'false'
  });
  var listEl = h('div', {'class': 'qj-list cp-list', role: 'listbox', 'aria-label': 'Commands'});

  function runCmd(cmd) {
    if (!cmd) return;
    closeCommandPalette(false);
    try { cmd.run(); } catch (e) { if (Cart.toast) Cart.toast('Command failed: ' + cmd.name, d.fail(e), 'bad'); }
  }

  function syncActive() {
    var items = listEl.querySelectorAll('.cp-item');
    for (var i = 0; i < items.length; i++) {
      var on = i === activeIdx;
      items[i].classList.toggle('active', on);
      items[i].setAttribute('aria-selected', String(on));
      if (on && items[i].scrollIntoView) items[i].scrollIntoView({block: 'nearest'});
    }
  }

  function renderHits() {
    currentHits = filterCommands(allCmds, input.value);
    activeIdx = 0;
    if (!currentHits.length) {
      d.replace(listEl, h('div', {'class': 'qj-empty mut'}, 'No commands match "' + input.value.trim() + '".'));
      return;
    }
    d.replace(listEl, currentHits.map(function (cmd, i) {
      return h('button', {
        type: 'button', role: 'option',
        'class': 'qj-item cp-item' + (i === activeIdx ? ' active' : ''),
        'data-cmd-id': cmd.id,
        'aria-selected': String(i === activeIdx),
        onmouseenter: function () { activeIdx = i; syncActive(); },
        onclick: function () { runCmd(cmd); }
      },
      h('div', {'class': 'qj-row'},
        h('span', {'class': 'qj-name'}, cmd.name),
        h('span', {'class': 'qj-type'}, cmd.category),
        cmd.hint ? h('span', {'class': 'qj-slug mut'}, cmd.hint) : null));
    }));
  }

  input.addEventListener('input', renderHits);
  input.addEventListener('keydown', function (ev) {
    if (ev.key === 'Escape') { ev.preventDefault(); ev.stopPropagation(); closeCommandPalette(true); return; }
    if (ev.key === 'ArrowDown' || (ev.ctrlKey && String(ev.key || '').toLowerCase() === 'n')) {
      ev.preventDefault();
      ev.stopPropagation();
      if (currentHits.length) { activeIdx = (activeIdx + 1) % currentHits.length; syncActive(); }
      return;
    }
    if (ev.key === 'ArrowUp' || (ev.ctrlKey && String(ev.key || '').toLowerCase() === 'p')) {
      ev.preventDefault();
      ev.stopPropagation();
      if (currentHits.length) { activeIdx = (activeIdx - 1 + currentHits.length) % currentHits.length; syncActive(); }
      return;
    }
    if (ev.key === 'Enter') {
      ev.preventDefault();
      if (currentHits[activeIdx]) runCmd(currentHits[activeIdx]);
    }
  });

  var box = h('div', {'class': 'qj-box cp-box', role: 'dialog', 'aria-modal': 'true', 'aria-label': 'Command Palette'},
    h('div', {'class': 'qj-head cp-head'}, h('span', {'class': 'cp-prompt'}, ':'), input),
    listEl,
    h('div', {'class': 'qj-foot mut'}, '↑↓ / C-n C-p move · Enter invoke · Esc close'));
  var backdrop = h('div', {'class': 'qj-backdrop cp-backdrop', onmousedown: function (ev) {
    if (ev.target === backdrop) closeCommandPalette(true);
  }}, box);
  backdrop.prevFocus = prevFocus;
  els.cmdPalette = backdrop;
  document.body.appendChild(backdrop);
  renderHits();
  input.focus();
  return backdrop;
}

function toggleCommandPalette() {
  if (els.cmdPalette) closeCommandPalette(true);
  else openCommandPalette();
}

function start() {
  els.root = document.getElementById('cart') || document.body.appendChild(h('div', {id: 'cart'}));
  setTheme(d.store('cart.theme') || 'neutral');
  var header = els.root.querySelector('header.top') || els.root.appendChild(h('header', {'class': 'top'}));
  els.controls = h('div', {'class': 'controls'});
  d.add(header, els.controls);
  els.tabs = h('nav', {'class': 'tabs', role: 'tablist', id: 'nav'});
  els.acceptBar = h('span', {'class': 'accept-bar', hidden: true});
  els.editbar = h('div', {'class': 'editbar'});
  els.main = h('main', {id: 'view', 'class': 'main'});
  els.pdoc = h('div', {id: 'pdoc', 'class': 'pdoc', 'aria-live': 'polite'});
  els.status = h('footer', {id: 'status', 'class': 'status'});
  d.add(els.root, [els.tabs, els.editbar, els.main, els.pdoc, els.status]);
  Cart.presentation.install(els.pdoc, 'L: primary   M/Shift: alternate/describe   R/./ContextMenu: menu   / or Ctrl-K: Quick-Jump   : Commands   Esc: cancel');
  coreTranslators();
  Cart.cmd.queue.subscribe(function () {
    renderEditbar(); renderStatus();
    panes.forEach(function (p) {
      if (p.mounted && p.mounted.refresh && state.model) {
        try { p.mounted.refresh(state.model, p.ctx); } catch (e) { setTimeout(function () { throw e; }); }
      }
    });
  });
  S.subscribe(onInvalidate);
  document.addEventListener('mousedown', function (ev) { if (els.popover && !els.popover.contains(ev.target)) closePopover(); });
  document.addEventListener('keydown', function (ev) {
    if ((ev.ctrlKey || ev.metaKey) && !ev.altKey && String(ev.key || '').toLowerCase() === 'k') {
      ev.preventDefault();
      toggleQuickJump();
      return;
    }
    if (ev.key === '/' && !ev.ctrlKey && !ev.metaKey && !ev.altKey && !els.quickJump && !els.cmdPalette && !isTextInput(ev.target)) {
      if (document.querySelector && document.querySelector('.dialog')) return;
      ev.preventDefault();
      openQuickJump();
      return;
    }
    if (ev.key === ':' && !ev.ctrlKey && !ev.metaKey && !ev.altKey && !els.cmdPalette && !els.quickJump && !isTextInput(ev.target)) {
      if (document.querySelector && document.querySelector('.dialog')) return;
      ev.preventDefault();
      openCommandPalette();
    }
  });
  window.addEventListener('popstate', function () { apply(parseHash()); });
  d.replace(els.main, d.loading());
  S.clusters().then(function (list) {
    state.clusters = list;
  }, function (e) {
    Cart.toast('Could not list clusters', d.fail(e), 'bad');
  }).then(function () { apply(parseHash()); });
}

function groupFindings(findings) {
  var groups = {};
  findings.forEach(function (f) {
    var sev = f.severity || 'advisory';
    groups[sev] = groups[sev] || {};
    (groups[sev][f.kind] = groups[sev][f.kind] || []).push(f);
  });
  var order = ['blocking', 'advisory'].concat(Object.keys(groups).filter(function (s) { return s !== 'blocking' && s !== 'advisory'; }));
  return h('div', {'class': 'findings'}, order.map(function (sev) {
    if (!groups[sev]) return null;
    var total = Object.keys(groups[sev]).reduce(function (n, k) { return n + groups[sev][k].length; }, 0);
    return h('div', null, h('h3', null, d.pill(sev, sev), ' ', total + ' findings'),
      Object.keys(groups[sev]).sort().map(function (kind) {
        return h('div', {'class': 'card'}, h('h3', null, kind + ' (' + groups[sev][kind].length + ')'),
          d.more(groups[sev][kind], 50, function (f) {
            var subjects = (f.subjects || []).map(function (q, i) { return [i ? ', ' : '', P(q, 'entity')]; });
            return h('li', null, P(f, 'finding', {label: subjects.length ? '◆' : '(cluster)', title: 'finding ' + f.kind}), ' ', subjects,
              f.detail ? d.raw('detail', f.detail) : null);
          }, h('ul', {'class': 'plain'})));
      }));
  }));
}

Cart.registerView = registerView;
Cart.render = {findings: groupFindings};
Cart.shell = {
  start: start, isEnabled: isEnabled, views: function () { return orderedViews(); }, navigate: navigate,
  parseHash: parseHash, buildHash: buildHash, setHashQuery: setHashQuery,
  filterQuickJump: filterQuickJump, jumpTargetView: jumpTargetView, openQuickJump: openQuickJump, closeQuickJump: closeQuickJump,
  buildCommands: buildCommands, filterCommands: filterCommands, openCommandPalette: openCommandPalette, closeCommandPalette: closeCommandPalette, toggleCommandPalette: toggleCommandPalette,
  ctxFor: ctxFor, resolveFocus: resolveFocus, focusKey: focusKey, select: select, renderStatus: renderStatus,
  renderAccept: renderAccept, noteWrite: noteWrite, setTheme: setTheme, invoke: invokeDefault, download: download,
  refresh: function () { S.invalidate(state.clusterId); }
};
