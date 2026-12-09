'use strict';
var d = Cart.dom, h = d.h, S = Cart.store;
var F = Cart.forms = Cart.forms || {};

var accepts = [];

function startAccept(owner, accepting, prompt, onPick) {
  stopAccept(owner);
  var entry = {owner: owner, ctx: null};
  entry.ctx = Cart.context.push({accepting: accepting, prompt: prompt, resolve: function (obj, type) {
    accepts = accepts.filter(function (x) { return x !== entry; });
    if (owner.classList) owner.classList.remove('cf-accepting');
    onPick(obj, type);
  }, cancel: function () {
    accepts = accepts.filter(function (x) { return x !== entry; });
    if (owner.classList) owner.classList.remove('cf-accepting');
  }});
  accepts.push(entry);
  if (owner.classList) owner.classList.add('cf-accepting');
  return entry.ctx;
}

function stopAccept(owner) {
  accepts.filter(function (x) { return x.owner === owner; }).forEach(function (x) {
    accepts = accepts.filter(function (y) { return y !== x; });
    if (x.owner.classList) x.owner.classList.remove('cf-accepting');
    Cart.context.pop(x.ctx);
  });
}

function releaseWithin(root) {
  accepts.slice().forEach(function (x) {
    if (!x.owner.isConnected || (root && root.contains(x.owner))) stopAccept(x.owner);
  });
}

function modelOf(opts) { return typeof opts.model === 'function' ? opts.model() : opts.model; }

function entityCandidates(m, q, opts) {
  var out = [];
  if (!m) return out;
  var lower = String(q || '').trim().toLowerCase();
  function consider(e) {
    if (out.length >= (opts.limit || 12)) return;
    if (opts.filter && !opts.filter(e)) return;
    if (opts.noStubs && e.is_stub) return;
    var hay = [e.qid, e.slug, e.canonical_name].concat(e.aliases || []).join(' ').toLowerCase();
    if (!lower || hay.indexOf(lower) >= 0) out.push(e);
  }
  m.sortedEntities().forEach(consider);
  if (opts.includeImports) m.imports.forEach(function (imp) { imp.sortedEntities().forEach(consider); });
  if (opts.extraModels) opts.extraModels().forEach(function (x) { if (!m.imports.has(x.id)) x.sortedEntities().forEach(consider); });
  return out;
}

function entityPicker(opts) {
  opts = opts || {};
  var input = h('input', {'class': 'cf-input', size: opts.size || 24, value: opts.value || '', autocomplete: 'off',
    placeholder: opts.placeholder || 'qid, slug or name', 'aria-label': opts.label || 'Entity'});
  var drop = h('div', {'class': 'cf-drop', role: 'listbox'});
  drop.hidden = true;
  var items = [];
  var active = -1;
  var wrap = h('span', {'class': 'cf-picker'});
  function change() { if (opts.onChange) opts.onChange(wrap.value()); }
  function choose(q) {
    input.value = q;
    hide();
    change();
  }
  function hide() { drop.hidden = true; active = -1; }
  function render() {
    var m = modelOf(opts);
    items = entityCandidates(m, input.value, opts);
    d.clear(drop);
    if (!items.length || document.activeElement !== input) { hide(); return; }
    items.forEach(function (e, i) {
      d.add(drop, h('button', {type: 'button', role: 'option', tabindex: '-1', 'class': 'cf-opt' + (i === active ? ' active' : ''),
        onmousedown: function (ev) { ev.preventDefault(); },
        onclick: function () { choose(e.qid); }},
        h('span', null, e.canonical_name || e.slug), ' ', h('span', {'class': 'mut'}, e.qid + (e.is_stub ? ' (stub)' : ''))));
    });
    drop.hidden = false;
  }
  input.addEventListener('input', function () { active = -1; render(); });
  input.addEventListener('focus', render);
  input.addEventListener('blur', function () { setTimeout(hide, 120); });
  input.addEventListener('change', change);
  input.addEventListener('keydown', function (ev) {
    if (ev.key === 'ArrowDown' && items.length) { ev.preventDefault(); active = Math.min(items.length - 1, active + 1); render(); }
    else if (ev.key === 'ArrowUp' && items.length) { ev.preventDefault(); active = Math.max(0, active - 1); render(); }
    else if (ev.key === 'Enter' && !drop.hidden && active >= 0 && items[active]) { ev.preventDefault(); ev.stopPropagation(); choose(items[active].qid); }
    else if (ev.key === 'Escape' && !drop.hidden) { ev.stopPropagation(); hide(); }
  });
  var acceptBtn = d.button('Accept', function () {
    startAccept(wrap, opts.accepting || 'entity', opts.prompt || 'Use as ' + (opts.label || 'value'), function (obj) {
      choose(typeof obj === 'string' ? obj : (obj && (obj.qid || obj.id)) || String(obj));
      input.focus();
    });
  }, {'class': 'act cf-accept', title: 'Click any entity presentation on screen (either split pane) to fill this field'});
  d.add(wrap, input, ' ', opts.noAccept ? null : acceptBtn, drop);
  wrap.input = input;
  wrap.raw = function () { return input.value.trim(); };
  wrap.value = function () { return F.slots.resolveRef(modelOf(opts), input.value); };
  wrap.set = function (q) { input.value = q || ''; };
  wrap.focus = function () { input.focus(); };
  wrap.accept = function () { acceptBtn.click(); };
  return wrap;
}

function anchorPicker(opts) {
  opts = opts || {};
  var chosen = (opts.selected || []).slice();
  var filter = h('input', {type: 'search', 'class': 'cf-input', size: 22, placeholder: 'filter anchors', 'aria-label': 'Filter anchors'});
  var list = h('div', {'class': 'cf-anchors', role: 'group', 'aria-label': opts.label || 'Source anchors'});
  var count = h('span', {'class': 'mut'});
  var order = {uncataloged: 0, cataloged: 1, 'out-of-scope': 2};
  function all() {
    var m = modelOf(opts), out = [];
    if (m) m.anchors.forEach(function (a) { out.push(a); });
    return out.sort(function (a, b) {
      return ((order[a.coverage_status] || 0) - (order[b.coverage_status] || 0)) || (a.anchor_key < b.anchor_key ? -1 : 1);
    });
  }
  function render() {
    var q = filter.value.trim().toLowerCase();
    var anchors = all().filter(function (a) {
      return chosen.indexOf(a.anchor_key) >= 0 || !q || (a.anchor_key + ' ' + (a.title || '') + ' ' + (a.locator || '')).toLowerCase().indexOf(q) >= 0;
    });
    d.replace(count, chosen.length + ' selected');
    d.clear(list);
    if (!anchors.length) { d.add(list, h('p', {'class': 'mut'}, 'No anchors match.')); return; }
    d.more(anchors, 60, function (a) {
      var cb = h('input', {type: 'checkbox', checked: chosen.indexOf(a.anchor_key) >= 0, onchange: function () {
        chosen = chosen.filter(function (k) { return k !== a.anchor_key; });
        if (cb.checked) chosen.push(a.anchor_key);
        d.replace(count, chosen.length + ' selected');
        if (opts.onChange) opts.onChange(chosen.slice());
      }});
      return h('label', {'class': 'cf-anchor ' + (a.coverage_status || '')}, cb, ' ', h('code', null, a.anchor_key), ' ',
        d.pill(a.coverage_status || '?', a.coverage_status === 'uncataloged' ? 'advisory' : a.coverage_status === 'cataloged' ? 'ok' : ''),
        a.title ? h('span', {'class': 'mut'}, ' ' + a.title) : null);
    }, list);
  }
  filter.addEventListener('input', d.debounce(render, 120));
  var wrap = h('div', {'class': 'cf-anchor-picker'}, h('div', {'class': 'cf-row'}, filter, ' ', count), list);
  wrap.keys = function () { return chosen.slice(); };
  wrap.set = function (keys) { chosen = (keys || []).slice(); render(); };
  render();
  return wrap;
}

function predicateOptions(m, opts) {
  var groups = [];
  var seen = {};
  function group(label, slugs) {
    var list = [];
    slugs.forEach(function (p) {
      if (!p || seen[p]) return;
      if (opts.valueKind && F.slots.predicateInfo(m, p).valueKind !== opts.valueKind) return;
      seen[p] = 1;
      list.push(p);
    });
    if (list.length) groups.push({label: label, slugs: list});
  }
  if (m && opts.qid && m.entities.has(opts.qid)) {
    var st = m.facetStatus(opts.qid);
    group('missing facets', [].concat.apply([], st.filter(function (s) { return !s.satisfied; }).map(function (s) { return s.alternatives; })));
    group('facets', [].concat.apply([], st.filter(function (s) { return s.satisfied; }).map(function (s) { return s.alternatives; })));
  }
  if (m) {
    group('defined predicates', Array.from(m.preds.keys()).sort());
    group('in use', Array.from(m.byPredicate.keys()).sort());
  }
  if (opts.pillar !== false) group('pillar predicates', Object.keys(F.slots.PILLAR_PREDICATES));
  return groups;
}

function predicateSelect(opts) {
  opts = opts || {};
  var NEW = '\u0000new';
  var sel = h('select', {'class': 'cf-pred', 'aria-label': opts.label || 'Predicate'});
  var custom = h('input', {'class': 'cf-input', size: 16, placeholder: 'new predicate slug', 'aria-label': 'New predicate slug'});
  custom.hidden = true;
  var wrap = h('span', {'class': 'cf-pred-wrap'}, sel, ' ', custom);
  function build(value) {
    d.clear(sel);
    var m = modelOf(opts);
    var found = false;
    predicateOptions(m, opts).forEach(function (g) {
      d.add(sel, h('optgroup', {label: g.label}, g.slugs.map(function (p) {
        if (p === value) found = true;
        return h('option', {value: p, selected: p === value}, p);
      })));
    });
    if (opts.allowNew !== false) d.add(sel, h('option', {value: NEW, selected: !!value && !found}, 'other…'));
    if (value && !found && opts.allowNew !== false) custom.value = value;
    sync();
  }
  function sync() {
    custom.hidden = sel.value !== NEW;
    if (opts.onChange) opts.onChange(wrap.value());
  }
  sel.addEventListener('change', function () { sync(); if (!custom.hidden) custom.focus(); });
  custom.addEventListener('input', function () { if (opts.onChange) opts.onChange(wrap.value()); });
  wrap.value = function () { return sel.value === NEW ? custom.value.trim() : sel.value; };
  wrap.set = function (p) { build(p); };
  wrap.rebuild = function () { build(wrap.value()); };
  wrap.select = sel;
  build(opts.value || null);
  return wrap;
}

function formatDefaultHint(v) {
  if (v === undefined || v === null) return '';
  return typeof v === 'object' ? JSON.stringify(v) : String(v);
}

function valueEditor(opts) {
  opts = opts || {};
  var kinds = opts.kinds || ['entity', 'literal', 'json'];
  var kind = opts.kind || (opts.value ? F.slots.kindOf(opts.value) : kinds[0]);
  if (kinds.indexOf(kind) < 0) kind = kinds[0];
  var initial = opts.value ? F.slots.valueText(opts.value) : (opts.text || '');
  var dt = opts.datatype || null;
  var allowed = Array.isArray(opts.allowedValues) && opts.allowedValues.length ? opts.allowedValues : null;
  var rangeTypes = Array.isArray(opts.rangeTypes) && opts.rangeTypes.length ? opts.rangeTypes : null;
  var defaultHint = opts.defaultValue !== undefined && opts.defaultValue !== null ? 'default: ' + formatDefaultHint(opts.defaultValue) : null;
  var kindSel = d.select(kinds, kind, {'class': 'cf-kind', 'aria-label': 'Value kind'});
  var holder = h('span', {'class': 'cf-holder'});
  var control = null;
  var wrap = h('span', {'class': 'cf-value'}, kinds.length > 1 && !opts.lockKind ? [kindSel, ' '] : null, holder);
  function changed() { if (opts.onChange) opts.onChange(wrap); }
  function build(text) {
    if (control && control.input) stopAccept(control);
    d.clear(holder);
    if (kind === 'entity') {
      var rangeFilter = null;
      if (rangeTypes) {
        rangeFilter = function (e) {
          if (opts.filter && !opts.filter(e)) return false;
          if (!e || !e.type) return true;
          var m = modelOf(opts);
          var anc = m && m.typeAncestors ? m.typeAncestors(e.type) : [e.type];
          return anc.some(function (t) { return rangeTypes.indexOf(t) >= 0; });
        };
      }
      var ePh = opts.placeholder || (rangeTypes ? 'entity (' + rangeTypes.join(' | ') + ')' : (defaultHint || undefined));
      control = entityPicker({model: opts.model, value: text, label: opts.label, prompt: opts.prompt, size: opts.size,
        placeholder: ePh, filter: rangeFilter || opts.filter,
        includeImports: opts.includeImports, extraModels: opts.extraModels, onChange: changed, noAccept: opts.noAccept});
    } else if (kind === 'json' || dt === 'json') {
      control = h('textarea', {'class': 'cf-input cf-json', rows: 2, cols: opts.size || 30, value: text, 'aria-label': opts.label || 'JSON value',
        placeholder: opts.placeholder || defaultHint || '{"key": 1} or [1, 2]'});
      control.addEventListener('input', changed);
    } else if (allowed) {
      var selOpts = [['', defaultHint ? '— (' + defaultHint + ') —' : '— choose —']].concat(allowed.map(function (v) { return [v, v]; }));
      if (text && allowed.indexOf(text) < 0) selOpts.push([text, text + ' (custom)']);
      control = d.select(selOpts, text || '', {'class': 'cf-input cf-enum', 'aria-label': opts.label || 'Allowed value'});
      control.value = text || '';
      control.addEventListener('change', changed);
    } else if (dt === 'boolean') {
      var bVal = text === 'true' || text === 'false' ? text : '';
      var bOpts = [['', defaultHint ? '— (' + defaultHint + ') —' : '—'], ['true', 'true'], ['false', 'false']];
      control = d.select(bOpts, bVal, {'class': 'cf-input cf-bool', 'data-datatype': 'boolean', 'aria-label': opts.label || 'Boolean value'});
      control.value = bVal;
      control.addEventListener('change', changed);
    } else if (dt === 'integer' || dt === 'decimal') {
      var numPh = opts.placeholder || defaultHint || (dt === 'integer' ? 'integer (e.g. 42)' : 'decimal (e.g. 3.14)');
      control = h('input', {'class': 'cf-input cf-num', type: 'text', inputmode: dt === 'integer' ? 'numeric' : 'decimal',
        'data-datatype': dt, size: opts.size || 16, value: text, 'aria-label': opts.label || dt + ' value', placeholder: numPh});
      control.addEventListener('input', changed);
      d.add(holder, control, ' ', h('span', {'class': 'cf-type-hint mut'}, dt));
      return;
    } else if (dt === 'date') {
      control = h('input', {'class': 'cf-input cf-date', type: 'text', 'data-datatype': 'date',
        size: opts.size || 16, value: text, 'aria-label': opts.label || 'Date value', placeholder: opts.placeholder || defaultHint || 'YYYY-MM-DD'});
      control.addEventListener('input', changed);
      d.add(holder, control, ' ', h('span', {'class': 'cf-type-hint mut'}, 'date'));
      return;
    } else if (opts.choices && opts.choices.length) {
      control = h('input', {'class': 'cf-input', size: opts.size || 24, value: text, 'aria-label': opts.label || 'Value',
        placeholder: opts.placeholder || defaultHint || null, list: null});
      var dl = h('select', {'class': 'cf-choices', 'aria-label': 'Choices', onchange: function () { control.value = dl.value; changed(); }},
        h('option', {value: ''}, '▾'), opts.choices.map(function (c) { return h('option', {value: c}, c); }));
      control.addEventListener('input', changed);
      d.add(holder, control, ' ', dl);
      return;
    } else {
      control = h('input', {'class': 'cf-input', size: opts.size || 24, value: text, 'aria-label': opts.label || 'Value',
        placeholder: opts.placeholder || defaultHint || 'literal (true/false/numbers auto-typed)'});
      control.addEventListener('input', changed);
    }
    d.add(holder, control);
  }
  kindSel.addEventListener('change', function () { kind = kindSel.value; build(wrap.text()); changed(); });
  wrap.kind = function () { return kind; };
  wrap.text = function () { return control ? (control.raw ? control.raw() : control.value) : ''; };
  wrap.object = function () { return F.slots.parseValue(modelOf(opts), kind, wrap.text(), kind === 'literal' ? dt : undefined); };
  wrap.tryObject = function () { try { return wrap.object(); } catch (e) { return null; } };
  wrap.clear = function () { build(''); };
  wrap.focus = function () { if (control) control.focus(); };
  wrap.setValue = function (obj) { kind = F.slots.kindOf(obj); kindSel.value = kind; build(F.slots.valueText(obj)); };
  wrap.setKind = function (k) { if (kinds.indexOf(k) >= 0) { kind = k; kindSel.value = k; build(wrap.text()); } };
  wrap.accept = function () { if (control && control.accept) control.accept(); };
  wrap.onEnter = function (fn) {
    wrap.addEventListener('keydown', function (ev) {
      if (ev.key === 'Enter' && ev.target.tagName === 'INPUT' && !ev.defaultPrevented) { ev.preventDefault(); fn(); }
    });
  };
  build(initial);
  return wrap;
}

function multiEntity(opts) {
  opts = opts || {};
  var values = (opts.values || []).slice();
  var list = h('span', {'class': 'cf-multi-list'});
  var picker = entityPicker({model: opts.model, label: opts.label, prompt: opts.prompt || 'Add to ' + (opts.label || 'list'),
    includeImports: opts.includeImports, extraModels: opts.extraModels, size: opts.size || 18, onChange: null});
  function render() {
    d.replace(list, values.length ? values.map(function (q) {
      return h('span', {'class': 'cf-chip'}, Cart.present(q, 'entity'), ' ',
        h('button', {type: 'button', 'class': 'cf-x', 'aria-label': 'Remove ' + q, onclick: function () {
          values = values.filter(function (x) { return x !== q; }); render(); if (opts.onChange) opts.onChange(values.slice());
        }}, '×'));
    }) : h('span', {'class': 'mut'}, opts.empty || 'none'));
  }
  function addCurrent() {
    var q = picker.value();
    if (!q) return;
    if (values.indexOf(q) < 0) values.push(q);
    picker.set('');
    render();
    if (opts.onChange) opts.onChange(values.slice());
  }
  picker.input.addEventListener('change', addCurrent);
  picker.input.addEventListener('keydown', function (ev) { if (ev.key === 'Enter' && !ev.defaultPrevented) { ev.preventDefault(); addCurrent(); } });
  var wrap = h('span', {'class': 'cf-multi'}, list, ' ', picker, ' ', d.button('+', addCurrent, {'aria-label': 'Add'}));
  wrap.values = function () { return values.slice(); };
  wrap.set = function (vs) { values = (vs || []).slice(); render(); };
  render();
  return wrap;
}

function tsvCell(v) {
  if (v === null || v === undefined) return '';
  return String(v).replace(/[\t\r\n]+/g, ' ');
}

function toTsv(rows) { return rows.map(function (r) { return r.map(tsvCell).join('\t'); }).join('\n') + '\n'; }

function copyText(text, label) {
  function fallback() {
    var ta = h('textarea', {rows: 8, cols: 60, readonly: true, value: text, 'aria-label': 'TSV'});
    Cart.toast(label || 'Copy', [h('p', {'class': 'mut'}, 'Clipboard unavailable; select and copy:'), ta], 'warn', true);
    setTimeout(function () { ta.focus(); ta.select(); }, 0);
  }
  if (navigator.clipboard && navigator.clipboard.writeText) {
    return navigator.clipboard.writeText(text).then(function () {
      Cart.toast(label || 'Copied', text.split('\n').length - 1 + ' row(s) copied as TSV', 'ok');
    }, fallback);
  }
  fallback();
  return Promise.resolve();
}

function copyTsv(rows, label) { return copyText(toTsv(rows), label); }

function diffList(diffResult) {
  var rows = [];
  diffResult.untells.forEach(function (f) {
    rows.push(h('li', {'class': 'cf-minus'}, '− ', Cart.present(f.predicate, 'predicate'), ' ',
      S.isAbsentFact(f) ? h('span', {'class': 'attr-absent'}, 'none (verified)')
        : (S.objectQid(f) ? Cart.present(S.objectQid(f), 'entity') : d.literalText(f.object.literal)), ' ',
      Cart.present(f, 'fact', {label: d.shortId(f.id), 'class': 'mut'})));
  });
  diffResult.tells.forEach(function (t) {
    rows.push(h('li', {'class': 'cf-plus'}, '+ ', Cart.present(t.predicate, 'predicate'), ' ',
      S.isAbsent(t.object) ? h('span', {'class': 'attr-absent'}, 'none (verified)')
        : (typeof t.object.entity === 'string' ? Cart.present(t.object.entity, 'entity') : d.literalText(t.object.literal))));
  });
  diffResult.stuck.forEach(function (x) {
    rows.push(h('li', {'class': 'cf-stuck mut'}, '! ', x.fact.predicate, ' ', F.slots.valueText(x.fact.object),
      ' is queued in Begin Edits; Abort Edits to drop it'));
  });
  return rows.length ? h('ul', {'class': 'cf-diff'}, rows) : h('p', {'class': 'mut cf-diff-empty'}, 'No changes.');
}

F.widgets = {
  entityPicker: entityPicker, anchorPicker: anchorPicker, predicateSelect: predicateSelect, valueEditor: valueEditor,
  multiEntity: multiEntity, entityCandidates: entityCandidates, diffList: diffList,
  startAccept: startAccept, stopAccept: stopAccept, releaseWithin: releaseWithin
};
F.tsv = {toTsv: toTsv, copy: copyTsv, copyText: copyText};
