'use strict';
var d = Cart.dom, h = d.h, P = Cart.present, S = Cart.store, F = Cart.forms;

var SUBS = [['entity', 'Entity Frame'], ['new', 'New Entity'], ['types', 'Types / Schema Cards']];
var live = {instance: null, qid: {}, sub: null, type: null};

function metaBadge(kind) { return h('span', {'class': 'meta meta-' + kind}, kind); }

function phrase(p) {
  var t = Cart.prose && Cart.prose.PHRASES[p];
  return t ? t.replace(/:$/, '') : p.replace(/-/g, ' ');
}

function chipLabel(obj) {
  if (S.isAbsent(obj)) return h('span', {'class': 'attr-absent', title: 'Verified absent'}, 'none (verified)');
  return typeof obj.entity === 'string' ? P(obj.entity, 'entity') : h('span', {'class': 'flit'}, d.literalText(obj.literal));
}

function slotEditor(o) {
  var slot = o.slot;
  var mdl = o.model;
  var state = {chosen: o.chosen || slot.chosen, values: {}};
  slot.alternatives.forEach(function (p) { state.values[p] = (o.values[p] || []).slice(); });
  var el = h('div', {'class': 'fslot' + (slot.required ? ' required' : '') + (slot.source ? ' src-' + slot.source : ''), 'data-facet': slot.facet});
  var firstEditor = null;
  function info(p) { return slot.info[p] || F.slots.predicateInfo(mdl(), p); }
  function emit(preds) { o.onChange(state, preds); }
  function set(values) { state.values[state.chosen] = values; emit([state.chosen]); }
  function choose(p) {
    if (p === state.chosen) return;
    slot.alternatives.forEach(function (a) { if (a !== p) state.values[a] = []; });
    state.chosen = p;
    if (p === 'root' && !state.values.root.length) state.values.root = [{literal: true}];
    emit(slot.alternatives.slice());
    render();
    if (firstEditor) firstEditor.focus();
  }
  function kindsFor(i) {
    if (i.valueKind === 'entity') return ['entity'];
    if (i.literalDatatype === 'json') return ['json'];
    if (i.allowedValues || i.literalDatatype === 'boolean' || i.literalDatatype === 'integer' || i.literalDatatype === 'decimal' || i.literalDatatype === 'date') return ['literal'];
    return ['literal', 'json'];
  }
  function isSlotReadOnly(p, i) {
    if (o.readOnly) return true;
    return !o.isNew && !!i.readOnly && !!(slot.values && slot.values[p] && slot.values[p].length > 0);
  }
  function label() {
    var i = info(state.chosen);
    var ro = isSlotReadOnly(state.chosen, i);
    var alts = slot.alternatives.length > 1 ? h('span', {'class': 'falts', role: 'radiogroup', 'aria-label': slot.facet + ' alternatives'},
      slot.alternatives.map(function (p, idx) {
        return [idx ? h('span', {'class': 'mut'}, ' | ') : null, h('button', {type: 'button', role: 'radio', 'aria-checked': String(p === state.chosen),
          'class': 'falt' + (p === state.chosen ? ' chosen' : ''), disabled: ro, onclick: function () { choose(p); }}, p)];
      })) : P(slot.alternatives[0], 'predicate', {label: phrase(slot.alternatives[0])});
    var hintParts = [i.cardinality, i.valueKind + (i.literalDatatype ? ' (' + i.literalDatatype + ')' : '')];
    if (i.rangeTypes && i.rangeTypes.length) hintParts.push('→ ' + i.rangeTypes.join('|'));
    if (i.unique) hintParts.push('unique');
    if (i.readOnly) hintParts.push('read-only');
    if (i.defaultValue !== undefined) hintParts.push('default: ' + (typeof i.defaultValue === 'object' ? JSON.stringify(i.defaultValue) : String(i.defaultValue)));
    if (!i.defined) hintParts.push(i.pillar ? 'pillar' : 'undefined predicate');
    return h('div', {'class': 'flabel'}, alts, slot.required ? h('span', {'class': 'freq', title: 'required (' + slot.source + ')'}, ' *') : null,
      h('div', {'class': 'fhint mut'}, hintParts.join(' · ')));
  }
  function readOnlyValues(values, showBadge) {
    var body = values.length ? values.map(function (v, k) { return [k ? ', ' : '', chipLabel(v)]; }) : h('span', {'class': 'mut'}, '—');
    return showBadge ? [body, ' ', h('span', {'class': 'freadonly-badge mut', title: 'Read-only predicate: cannot be modified once populated'}, '🔒 read-only')] : body;
  }
  function singleCell(p, i, values) {
    if (values[0] && S.isAbsent(values[0])) {
      return [h('span', {'class': 'attr-absent', title: 'Verified absent'}, 'none (verified)'), ' ',
        h('button', {type: 'button', 'class': 'cf-x', title: 'Clear verified absence', 'aria-label': 'Clear ' + p,
          onclick: function () { set([]); render(); }}, '×')];
    }
    var ed = F.widgets.valueEditor({model: mdl, kind: values[0] ? F.slots.kindOf(values[0]) : (i.literalDatatype === 'json' ? 'json' : i.valueKind),
      kinds: kindsFor(i), value: values[0] || null,
      choices: i.choices, allowedValues: i.allowedValues, datatype: i.literalDatatype, rangeTypes: i.rangeTypes, defaultValue: i.defaultValue,
      label: p, prompt: 'Use as ' + p + (o.subjectLabel ? ' of ' + o.subjectLabel : ''), size: 30,
      placeholder: p === 'root' ? 'true, or a short justification' : null,
      onChange: function (w) {
        var t = w.text();
        if (!String(t).trim()) { ed.classList.remove('invalid'); set([]); return; }
        var obj = w.tryObject();
        ed.classList.toggle('invalid', !obj);
        if (obj) set([obj]);
      }});
    firstEditor = ed;
    return [ed, values[0] ? ' ' : null, values[0] ? h('button', {type: 'button', 'class': 'cf-x', title: 'Clear value', 'aria-label': 'Clear ' + p,
      onclick: function () { set([]); render(); }}, '×') : null];
  }
  function multiCell(p, i, values) {
    var chips = values.map(function (v, k) {
      return h('span', {'class': 'cf-chip'}, chipLabel(v), ' ', h('button', {type: 'button', 'class': 'cf-x', 'aria-label': 'Remove value',
        onclick: function () { var vs = values.slice(); vs.splice(k, 1); set(vs); render(); }}, '×'));
    });
    var add = F.widgets.valueEditor({model: mdl, kind: i.literalDatatype === 'json' ? 'json' : i.valueKind, kinds: kindsFor(i),
      choices: i.choices, allowedValues: i.allowedValues, datatype: i.literalDatatype, rangeTypes: i.rangeTypes, defaultValue: i.defaultValue,
      label: 'Add ' + p, size: 22, noAccept: i.valueKind === 'entity'});
    firstEditor = add;
    function addNow() {
      var obj;
      try { obj = add.object(); } catch (e) { add.classList.add('invalid'); add.focus(); return; }
      if (values.some(function (v) { return F.slots.sameObject(v, obj); })) { add.clear(); return; }
      set(values.concat([obj]));
      render();
      if (firstEditor) firstEditor.focus();
    }
    add.onEnter(addNow);
    var acceptAdd = i.valueKind === 'entity' ? d.button('Accept', function () {
      F.widgets.startAccept(acceptAdd, 'entity', 'Add to ' + p + (o.subjectLabel ? ' of ' + o.subjectLabel : ''), function (q) {
        if (!values.some(function (v) { return v.entity === q; })) set(values.concat([{entity: q}]));
        render();
      });
    }, {'class': 'act cf-accept', title: 'Click any entity presentation on screen to add it'}) : null;
    return [h('span', {'class': 'fchips'}, chips.length ? chips : h('span', {'class': 'mut'}, 'none')), ' ',
      h('span', {'class': 'fadd'}, add, ' ', d.button('+ add', addNow), acceptAdd ? [' ', acceptAdd] : null)];
  }
  function render() {
    F.widgets.releaseWithin(el);
    firstEditor = null;
    var p = state.chosen;
    var i = info(p);
    var values = state.values[p] || [];
    var slotLocked = !o.readOnly && isSlotReadOnly(p, i);
    el.classList.toggle('is-readonly', slotLocked);
    var cell;
    if (o.readOnly || slotLocked) cell = readOnlyValues(values, slotLocked);
    else cell = i.cardinality === 'single' ? singleCell(p, i, values) : multiCell(p, i, values);
    var rel = slot.relations && slot.relations.length ? h('div', {'class': 'fhint mut'}, 'also satisfied by relation ',
      slot.relations.map(function (r, k) { return [k ? ', ' : '', P(r.qid, 'entity')]; })) : null;
    d.replace(el, label(), h('div', {'class': 'fvals'}, cell, rel, i.description ? h('div', {'class': 'fhint mut'}, i.description) : null));
  }
  render();
  el.focusEditor = function () { if (firstEditor) firstEditor.focus(); };
  el.state = state;
  return el;
}

function slotGroups(slots) {
  var groups = [['pillar', 'Pillar facets'], ['schema', 'Schema-card expected predicates'], ['other', 'Other predicates']];
  return groups.map(function (g) { return {key: g[0], title: g[1], slots: slots.filter(function (s) { return s.source === g[0]; })}; })
    .filter(function (g) { return g.slots.length; });
}

function catalogFacetValue(obj) {
  if (S.isAbsent(obj)) throw new Error('Verified absence cannot be passed inside catalog_entity facets; use tell instead.');
  if (typeof obj.entity === 'string') return obj.entity;
  var v = obj.literal;
  if (v === null || typeof v === 'object') throw new Error('catalog_entity facets take strings, numbers or booleans, not JSON objects.');
  return v;
}

Cart.registerView({
  id: 'frame', label: 'Frame', group: 'edit', order: 84, needs: ['jsonl'],
  mount: function (el, ctx) {
    var m = ctx.model;
    var mdl = function () { return m; };
    var sub = live.sub || d.store('cart.frame.sub') || 'entity';
    var tabs = h('div', {'class': 'ftabs', role: 'tablist', 'aria-label': 'Frame mode'});
    var body = h('div', {'class': 'fbody'});
    var api = {};

    function setSub(s) {
      sub = s; live.sub = s; d.store('cart.frame.sub', s);
      F.widgets.releaseWithin(body);
      renderTabs();
      try { (s === 'new' ? renderNew : s === 'types' ? renderTypes : renderEntity)(); }
      catch (e) { d.replace(body, d.fail(e)); setTimeout(function () { throw e; }); }
    }
    function renderTabs() {
      d.replace(tabs, SUBS.map(function (t) {
        return h('button', {type: 'button', role: 'tab', 'class': 'ftab', 'aria-selected': String(t[0] === sub), onclick: function () { setSub(t[0]); }}, t[1]);
      }), h('span', {'class': 'mut fmode'}, ' ', m.id, ' · ', m.layer, ' · mode ', m.mode,
        Cart.cmd.queue.isOpen() ? h('strong', {'class': 'fqueue'}, ' · Begin Edits open: writes queue') : null));
    }

    var ef = {qid: live.qid[m.id] || null, draft: {}, dirty: {}, extra: [], envelope: null, reason: '', slotEls: {}, meta: null, metaDirty: false};

    function loadEntity(qid, keepDirty) {
      ef.qid = qid;
      live.qid[m.id] = qid;
      if (!keepDirty) { ef.dirty = {}; ef.extra = []; ef.envelope = null; ef.meta = null; ef.metaDirty = false; }
    }

    function entityMetaSpec(e) {
      if (!e || !ef.meta) return null;
      var origName = e.canonical_name || '';
      var newName = String(ef.meta.canonical_name || '').trim();
      var origSummary = e.summary || '';
      var newSummary = String(ef.meta.summary || '');
      var origAliases = (e.aliases || []).slice().sort().join('\u0000');
      var newAliases = String(ef.meta.aliases || '').split(',').map(function (x) { return x.trim(); }).filter(Boolean);
      var newAliasesKey = newAliases.slice().sort().join('\u0000');
      var origType = e.type || '';
      var newType = String(ef.meta.type || '').trim();
      var spec = {slug: e.slug};
      var changed = false;
      if (newName !== origName && newName) { spec.canonical_name = newName; changed = true; }
      if (newSummary !== origSummary) { spec.summary = newSummary; changed = true; }
      if (newAliasesKey !== origAliases) { spec.aliases = newAliases; changed = true; }
      if (newType !== origType && newType) { spec.type = newType; changed = true; }
      return changed ? spec : null;
    }

    function entitySlots() {
      var slots = F.slots.entitySlots(m, ef.qid, m.id);
      var have = {};
      slots.forEach(function (s) { s.alternatives.forEach(function (p) { have[p] = 1; }); });
      ef.extra.forEach(function (p) {
        if (!have[p]) { have[p] = 1; slots.push(mkOther(p)); }
      });
      return slots;
    }
    function mkOther(p) {
      return {facet: p, alternatives: [p], chosen: p, source: 'other', required: false, satisfied: false, relations: [], values: {},
        info: (function () { var o = {}; o[p] = F.slots.predicateInfo(m, p); return o; })()};
    }

    function currentDiff() {
      var draft = {};
      Object.keys(ef.dirty).forEach(function (p) { draft[p] = ef.draft[p] || []; });
      return F.slots.diff(m, m.id, ef.qid, draft);
    }

    function renderEntity() {
      var picker = F.widgets.entityPicker({model: mdl, value: ef.qid || '', label: 'Entity to edit', prompt: 'Edit in Frame', size: 30,
        onChange: function (q) { if (q && m.entities.has(q) && q !== ef.qid) { loadEntity(q); renderEntity(); ctx.setFocus(q, 'entity'); } }});
      var top = h('div', {'class': 'bar'}, h('span', {'class': 'mut'}, 'Entity '), picker, ' ',
        d.button('Edit', function () {
          var q = picker.value();
          if (m.entities.has(q)) { loadEntity(q); renderEntity(); ctx.setFocus(q, 'entity'); } else Cart.toast('Frame', 'No entity ' + q + ' in ' + m.id, 'warn');
        }));
      var e = ef.qid ? m.entity(ef.qid) : null;
      if (!e || !m.entities.has(ef.qid)) {
        var ranked = m.sortedEntities().filter(function (x) { return !x.is_stub; })
          .map(function (x) { return {qid: x.qid, c: F.slots.completeness(m, x.qid)}; })
          .sort(function (a, b) { return b.c.missing - a.c.missing; });
        d.replace(body, top, h('p', {'class': 'mut'}, ef.qid ? ef.qid + ' is not an entity of ' + m.id + '.' : 'Pick an entity (type, Accept, or click one below or in another pane).'),
          h('div', {'class': 'fpick'}, d.more(ranked, 40, function (r) {
            return h('div', null, h('span', {'class': 'fglyph comp-' + r.c.cls}, r.c.glyph), ' ', P(r.qid, 'entity'), h('span', {'class': 'mut'}, r.c.missing ? ' −' + r.c.missing : ''));
          })));
        return;
      }
      if (!ef.metaDirty || !ef.meta) {
        ef.meta = {
          canonical_name: e.canonical_name || '',
          summary: e.summary || '',
          aliases: (e.aliases || []).join(', '),
          type: e.type || ''
        };
      }
      var slots = entitySlots();
      var allPreds = [];
      slots.forEach(function (s) { s.alternatives.forEach(function (p) { allPreds.push(p); }); });
      var fresh = F.slots.draftFrom(m, m.id, ef.qid, allPreds);
      allPreds.forEach(function (p) { if (!ef.dirty[p]) ef.draft[p] = fresh[p]; });
      var editable = F.slots.canTell(m);
      var diffEl = h('div', {'class': 'fdiff'});
      var reason = h('textarea', {rows: 2, cols: 50, value: ef.reason, placeholder: 'Reason recorded on each untell', 'aria-label': 'Untell reason',
        oninput: function () { ef.reason = reason.value; }});
      var reasonRow = h('label', {'class': 'freason'}, h('span', {'class': 'mut'}, 'Reason (untells): '), reason);
      var catalog = m.layer === 'source-catalog';
      var autoKeys = catalog ? F.slots.anchorKeysFor(m, [ef.qid]) : [];
      var anchors = catalog && editable ? F.widgets.anchorPicker({model: mdl, selected: autoKeys}) : null;
      var err = h('div', {'class': 'err-inline', role: 'alert'});
      var applyBtn = d.button(Cart.cmd.queue.isOpen() ? 'Queue edits' : 'End', apply, {'class': 'act primary'});
      function updateDiff() {
        var df = currentDiff();
        var metaSpec = entityMetaSpec(e);
        var metaFields = metaSpec ? Object.keys(metaSpec).filter(function (k) { return k !== 'slug'; }) : [];
        var total = df.tells.length + df.untells.length + metaFields.length;
        var metaNote = metaFields.length ? h('div', {'class': 'fmeta-diff mut'}, 'Entity metadata: ' + metaFields.join(', ')) : null;
        d.replace(diffEl, h('div', {'class': 'fsec'}, 'Pending changes (' + total + ')'), metaNote, F.widgets.diffList(df));
        applyBtn.disabled = !total;
        reasonRow.classList.toggle('needed', df.untells.length > 0);
      }
      function onSlot(state, preds) {
        preds.forEach(function (p) { ef.draft[p] = state.values[p] || []; ef.dirty[p] = 1; });
        ef.envelope = null;
        updateDiff();
      }
      function onMetaChange() { ef.metaDirty = true; ef.envelope = null; updateDiff(); }
      var metaTypes = F.slots.typeTree(m);
      var metaName = h('input', {'class': 'fmeta-name', size: 32, value: ef.meta.canonical_name, disabled: !editable, 'aria-label': 'Canonical name', placeholder: 'Canonical name',
        oninput: function () { ef.meta.canonical_name = metaName.value; onMetaChange(); }});
      var metaTypeOpts = [['', '(no type)']].concat(metaTypes.map(function (t) {
        return [t.type, new Array(t.depth + 1).join('  ') + t.type + (t.card ? ' · ' + t.card.meta_kind : '')];
      }));
      if (ef.meta.type && !metaTypes.some(function (t) { return t.type === ef.meta.type; })) metaTypeOpts.push([ef.meta.type, ef.meta.type]);
      var metaType = d.select(metaTypeOpts, ef.meta.type, {'class': 'fmeta-type', disabled: !editable, 'aria-label': 'Entity type',
        onchange: function () { ef.meta.type = metaType.value; onMetaChange(); }});
      metaType.value = ef.meta.type;
      var metaAliases = h('input', {'class': 'fmeta-aliases', size: 32, value: ef.meta.aliases, disabled: !editable, 'aria-label': 'Aliases', placeholder: 'comma-separated',
        oninput: function () { ef.meta.aliases = metaAliases.value; onMetaChange(); }});
      var metaSummary = h('textarea', {'class': 'fmeta-summary', rows: 2, cols: 48, value: ef.meta.summary, disabled: !editable, 'aria-label': 'Summary',
        oninput: function () { ef.meta.summary = metaSummary.value; onMetaChange(); }});
      var metaBox = h('fieldset', {'class': 'fgroup fmeta'}, h('legend', null, 'Entity metadata'),
        h('div', {'class': 'av'},
          h('div', {'class': 'av-row'}, h('label', null, h('span', {'class': 'av-prompt'}, 'Canonical name:'), ' ', metaName)),
          h('div', {'class': 'av-row'}, h('label', null, h('span', {'class': 'av-prompt'}, 'Type:'), ' ', metaType)),
          h('div', {'class': 'av-row'}, h('label', null, h('span', {'class': 'av-prompt'}, 'Aliases:'), ' ', metaAliases)),
          h('div', {'class': 'av-row'}, h('label', null, h('span', {'class': 'av-prompt'}, 'Summary:'), ' ', metaSummary))));
      function apply() {
        var df = currentDiff();
        var metaSpec = entityMetaSpec(e);
        if (!df.tells.length && !df.untells.length && !metaSpec) return;
        if (df.untells.length && !ef.reason.trim()) { d.replace(err, 'A reason is required to retract ' + df.untells.length + ' value(s).'); reason.focus(); return; }
        var why = ef.reason.trim();
        var payload = {};
        if (typeof m.version === 'number') payload.expected_version = m.version;
        if (df.untells.length) payload.untells = df.untells.map(function (f) { return {fact_id: f.id, reason: why}; });
        if (metaSpec) payload.entities = [metaSpec];
        if (df.tells.length) payload.facts = df.tells;
        var opts = {view: 'frame', label: 'Frame: mutate ' + m.label(ef.qid)};
        if (catalog && df.tells.length) {
          if (!anchors.keys().length) { d.replace(err, 'Catalog facts must cite at least one source anchor.'); return; }
          opts.source_anchor_keys = anchors.keys();
        }
        d.replace(err, '');
        applyBtn.disabled = true;
        Cart.cmd.mutate(m.id, payload, opts).then(function (r) {
          ef.dirty = {}; ef.extra = []; ef.reason = ''; ef.meta = null; ef.metaDirty = false;
          ef.envelope = r && r.queued ? h('p', {'class': 'mut'}, 'Queued. End Edits in the edit bar sends them with a version check.')
            : (r ? Cart.cmd.envelope(r, m.id) : null) || h('p', {'class': 'mut'}, 'Saved.');
          renderEntity();
        }, function (e2) { applyBtn.disabled = false; d.replace(err, e2.message); });
      }
      var comp = F.slots.completeness(m, ef.qid);
      ef.slotEls = {};
      var groups = slotGroups(slots).map(function (g) {
        return h('fieldset', {'class': 'fgroup'}, h('legend', null, g.title, g.key === 'pillar' ? ' (' + e.meta_kind + ')' : g.key === 'schema' && e.type ? [' (type ', P(e.type, 'type'), ')'] : null),
          g.slots.map(function (s) {
            var vals = {};
            s.alternatives.forEach(function (p) { vals[p] = ef.draft[p] || []; });
            var chosen = s.alternatives.filter(function (p) { return (ef.draft[p] || []).length; })[0] || s.chosen;
            var node = slotEditor({model: mdl, slot: s, values: vals, chosen: chosen, readOnly: !editable, subjectLabel: m.label(ef.qid), onChange: onSlot});
            s.alternatives.forEach(function (p) { ef.slotEls[p] = node; });
            return node;
          }));
      });
      var addPred = editable ? F.widgets.predicateSelect({model: mdl, qid: ef.qid, label: 'Add slot'}) : null;
      var addRow = editable ? h('div', {'class': 'bar fadd-slot'}, h('span', {'class': 'mut'}, 'Add a slot: '), addPred, ' ', d.button('Add', function () {
        var p = addPred.value();
        if (!p) return;
        if (ef.slotEls[p]) { ef.slotEls[p].focusEditor(); return; }
        ef.extra.push(p);
        renderEntity();
        if (ef.slotEls[p]) ef.slotEls[p].focusEditor();
      })) : null;
      d.replace(body, top,
        h('div', {'class': 'fhead'}, h('strong', {'class': 'ftitle'}, P(ef.qid, 'entity')), ' ', metaBadge(e.meta_kind), e.type ? [' type ', P(e.type, 'type')] : null,
          ' ', h('span', {'class': 'fglyph comp-' + comp.cls, title: comp.label}, comp.glyph + ' ' + comp.label), h('div', {'class': 'mut fqid'}, ef.qid),
          ctx.isEnabled('miller') ? d.button('Miller', function () { ctx.navigate('miller', ef.qid, 'entity'); }) : null, ' ',
          ctx.isEnabled('inspector') ? d.button('Inspect', function () { ctx.navigate('inspector', ef.qid, 'entity'); }) : null),
        editable ? null : h('p', {'class': 'mut fnote'}, 'Read-only: ' + m.layer + ' clusters do not take mutate/tell. Synthesis entities change through apply_derivation (Alignment view).'),
        metaBox, groups, addRow,
        editable ? h('div', {'class': 'fend'}, diffEl,
          reasonRow,
          anchors ? h('details', {'class': 'fanchors', open: !autoKeys.length},
            h('summary', null, 'Source anchors ' + (autoKeys.length ? '(' + autoKeys.join(', ') + ')' : '(required: none found on the entity)')), anchors) : null,
          err,
          h('div', {'class': 'av-end'}, d.button('Abort', function () { ef.dirty = {}; ef.extra = []; ef.meta = null; ef.metaDirty = false; ef.envelope = null; renderEntity(); }), ' ', applyBtn,
            h('span', {'class': 'mut'}, ' atomic mutate (source_ref: ' + Cart.cmd.sourceRef('frame') + ')'))) : null,
        ef.envelope ? h('div', {'class': 'fenv card'}, h('div', {'class': 'fsec'}, 'Server envelope'), ef.envelope) : null);
      updateDiff();
      api.focusSlot = function (p) { if (ef.slotEls[p]) { ef.slotEls[p].scrollIntoView({block: 'nearest'}); ef.slotEls[p].focusEditor(); } };
    }

    var nf = {meta: 'concept', type: '', values: {}, touched: {}, chosen: {}, extra: [], envelope: null, name: '', slug: '', aliases: '', summary: '', slugTouched: false};

    function renderNew() {
      if (!F.slots.canTell(m)) {
        d.replace(body, h('p', {'class': 'mut fnote'}, 'Synthesis clusters create entities through apply_derivation targets. ',
          ctx.isEnabled('alignment') ? d.button('Open Alignment', function () { ctx.navigate('alignment'); }) : null));
        return;
      }
      var catalog = m.layer === 'source-catalog';
      var name = h('input', {size: 32, value: nf.name, 'aria-label': 'Canonical name', placeholder: 'Canonical name'});
      var slug = h('input', {size: 28, value: nf.slug, 'aria-label': 'Slug', placeholder: 'slug'});
      var aliases = h('input', {size: 32, value: nf.aliases, 'aria-label': 'Aliases', placeholder: 'comma-separated'});
      var summary = h('textarea', {rows: 2, cols: 48, value: nf.summary, 'aria-label': 'Summary'});
      name.addEventListener('input', function () {
        nf.name = name.value;
        if (!nf.slugTouched) { slug.value = F.slots.slugify(name.value); nf.slug = slug.value; }
      });
      slug.addEventListener('input', function () { nf.slug = slug.value; nf.slugTouched = !!slug.value; });
      aliases.addEventListener('input', function () { nf.aliases = aliases.value; });
      summary.addEventListener('input', function () { nf.summary = summary.value; });
      var kindCtl;
      if (catalog) {
        kindCtl = d.select(F.slots.PILLAR_KINDS, nf.meta, {'aria-label': 'Meta kind', onchange: function () { nf.meta = kindCtl.value; nf.values = {}; nf.touched = {}; renderNew(); }});
      } else {
        var types = F.slots.typeTree(m);
        kindCtl = d.select([['', '(no type)']].concat(types.map(function (t) {
          return [t.type, new Array(t.depth + 1).join('  ') + t.type + (t.card ? ' · ' + t.card.meta_kind : '')];
        })), nf.type, {'aria-label': 'Type', onchange: function () { nf.type = kindCtl.value; nf.values = {}; nf.touched = {}; renderNew(); }});
      }
      var slots = catalog ? F.slots.templateSlots(m, nf.meta, null) : F.slots.templateSlots(m, null, nf.type || null);
      var have = {};
      slots.forEach(function (s) { s.alternatives.forEach(function (p) { have[p] = 1; }); });
      nf.extra.forEach(function (p) {
        if (have[p]) return;
        have[p] = 1;
        var o = {}; o[p] = F.slots.predicateInfo(m, p);
        slots.push({facet: p, alternatives: [p], chosen: p, source: 'other', required: false, satisfied: false, relations: [], values: {}, info: o});
      });
      slots.forEach(function (s) {
        var p = nf.chosen[s.facet] || s.chosen;
        var i = s.info[p] || F.slots.predicateInfo(m, p);
        if (!nf.touched[p] && !(nf.values[p] && nf.values[p].length) && i && i.defaultValue !== undefined) {
          var defObj = F.slots.defaultObject(m, i);
          if (defObj) nf.values[p] = [defObj];
        }
      });
      var slotEls = slotGroups(slots).map(function (g) {
        return h('fieldset', {'class': 'fgroup'}, h('legend', null, g.title), g.slots.map(function (s) {
          var vals = {};
          s.alternatives.forEach(function (p) { vals[p] = nf.values[p] || []; });
          return slotEditor({model: mdl, slot: s, values: vals, chosen: nf.chosen[s.facet] || s.chosen, isNew: true, subjectLabel: nf.name || 'the new entity',
            onChange: function (state, preds) {
              nf.chosen[s.facet] = state.chosen;
              preds.forEach(function (p) { nf.values[p] = state.values[p]; nf.touched[p] = 1; });
            }});
        }));
      });
      var addPred = F.widgets.predicateSelect({model: mdl, label: 'Add slot', allowNew: !catalog, pillar: !catalog});
      var anchors = catalog ? F.widgets.anchorPicker({model: mdl, label: 'Source anchors'}) : null;
      var dupEl = h('div', {'class': 'fdup'});
      var err = h('div', {'class': 'err-inline', role: 'alert'});
      function checkDup() {
        if (!name.value.trim()) return;
        d.replace(dupEl, d.loading('Checking…'));
        ctx.api.tool('resolve_entity', m.mode, {cluster: m.id, name: name.value.trim(), limit: 8}).then(function (r) {
          var c = r.candidates || [];
          d.replace(dupEl, r.exact ? h('div', {'class': 'disputed'}, 'Exact match exists: ', P(r.exact, 'entity')) : null,
            c.length ? h('div', null, h('span', {'class': 'mut'}, 'Near: '), c.map(function (x, i) {
              return [i ? ', ' : '', P(x.qid, 'entity'), h('span', {'class': 'mut'}, ' ' + Number(x.score).toFixed(2))];
            })) : h('span', {'class': 'mut'}, 'No near duplicates (' + r.resolver + ').'));
        }, function (e) { d.replace(dupEl, d.fail(e)); });
      }
      function filled() {
        var out = [];
        slots.forEach(function (s) {
          var p = nf.chosen[s.facet] || s.chosen;
          var vs = nf.values[p] || [];
          if (vs.length) out.push({slot: s, predicate: p, values: vs, info: s.info[p] || F.slots.predicateInfo(m, p)});
        });
        return out;
      }
      function submit() {
        var s = nf.slug.trim();
        if (!/^[a-z0-9*+=!?_.-]{1,128}$/.test(s)) { d.replace(err, 'Slug must match [a-z0-9*+=!?_.-]{1,128}.'); slug.focus(); return; }
        if (m.entities.has(m.id + '#' + s)) { d.replace(err, m.id + '#' + s + ' already exists; edit it in Entity Frame.'); return; }
        var al = nf.aliases.split(',').map(function (x) { return x.trim(); }).filter(Boolean);
        var vals = filled();
        d.replace(err, '');
        var done = function (r) {
          nf.envelope = r && r.queued ? h('p', {'class': 'mut'}, 'Queued. End Edits sends it.') : Cart.cmd.envelope(r, m.id);
          var qid = m.id + '#' + s;
          nf.lastQid = qid;
          nf.values = {}; nf.touched = {}; nf.chosen = {}; nf.extra = []; nf.name = ''; nf.slug = ''; nf.aliases = ''; nf.summary = ''; nf.slugTouched = false;
          renderNew();
        };
        if (catalog) {
          var args = {meta_kind: nf.meta, slug: s, facets: {}, source_anchor_keys: anchors.keys()};
          if (!args.source_anchor_keys.length) { d.replace(err, 'catalog_entity needs at least one source anchor.'); return; }
          if (nf.name.trim()) args.canonical_name = nf.name.trim();
          if (al.length) args.aliases = al;
          if (nf.summary.trim()) args.summary = nf.summary.trim();
          var relations = [];
          try {
            vals.forEach(function (v) {
              if (v.slot.source === 'other' && v.info.valueKind === 'entity' && !v.info.defined) {
                v.values.forEach(function (o) { relations.push({predicate: v.predicate, target: o.entity}); });
                return;
              }
              var xs = v.values.map(catalogFacetValue);
              args.facets[v.predicate] = v.info.cardinality === 'single' ? xs[0] : xs;
            });
          } catch (e) { d.replace(err, e.message); return; }
          if (relations.length) args.relations = relations;
          Cart.cmd.catalogEntity(m.id, args, {label: 'catalog_entity ' + s}).then(done, function (e) { d.replace(err, e.message); });
          return;
        }
        var spec = {slug: s, canonical_name: nf.name.trim() || s};
        if (al.length) spec.aliases = al;
        if (nf.type) spec.type = nf.type;
        if (nf.summary.trim()) spec.summary = nf.summary.trim();
        var subject = m.id + '#' + s;
        var facts = [];
        vals.forEach(function (v) { v.values.forEach(function (o) { facts.push({subject: subject, predicate: v.predicate, object: o}); }); });
        var payload = {entities: [spec], facts: facts};
        if (typeof m.version === 'number') payload.expected_version = m.version;
        Cart.cmd.mutate(m.id, payload, {view: 'frame', label: 'create ' + s}).then(done, function (e) { d.replace(err, e.message); });
      }
      d.replace(body,
        h('p', {'class': 'mut fnote'}, catalog ? 'catalog_entity: one pillar entity, its facets and relations, cited against source anchors.'
          : 'Creates the entity atomically through mutate (facts are optional); its type drives the expected slots.'),
        h('div', {'class': 'av fnew'},
          h('div', {'class': 'av-row'}, h('label', null, h('span', {'class': 'av-prompt'}, catalog ? 'Meta kind:' : 'Type:'), ' ', kindCtl)),
          h('div', {'class': 'av-row'}, h('label', null, h('span', {'class': 'av-prompt'}, 'Name:'), ' ', name), ' ', d.button('Check duplicates', checkDup)),
          h('div', {'class': 'av-row'}, h('label', null, h('span', {'class': 'av-prompt'}, 'Slug:'), ' ', slug, h('span', {'class': 'mut'}, ' → ' + m.id + '#…'))),
          h('div', {'class': 'av-row'}, h('label', null, h('span', {'class': 'av-prompt'}, 'Aliases:'), ' ', aliases)),
          h('div', {'class': 'av-row'}, h('label', null, h('span', {'class': 'av-prompt'}, 'Summary:'), ' ', summary)),
          dupEl),
        slotEls,
        h('div', {'class': 'bar fadd-slot'}, h('span', {'class': 'mut'}, catalog ? 'Add a facet or relation: ' : 'Add a slot: '), addPred, ' ',
          d.button('Add', function () { var p = addPred.value(); if (p && !have[p]) { nf.extra.push(p); renderNew(); } })),
        anchors ? h('div', {'class': 'fanchors'}, h('div', {'class': 'fsec'}, 'Source anchors (required; uncataloged first)'), anchors) : null,
        err,
        h('div', {'class': 'av-end'}, d.button('Abort', function () { nf.values = {}; nf.touched = {}; nf.chosen = {}; nf.extra = []; nf.name = ''; nf.slug = ''; nf.aliases = ''; nf.summary = ''; nf.slugTouched = false; renderNew(); }), ' ',
          d.button(catalog ? 'Catalog entity' : 'Create entity', submit, {'class': 'act primary'}),
          h('span', {'class': 'mut'}, Cart.cmd.queue.isOpen() ? ' queued until End Edits' : ' uses these values')),
        nf.envelope ? h('div', {'class': 'fenv card'}, h('div', {'class': 'fsec'}, 'Server envelope'), nf.envelope,
          nf.lastQid ? d.button('Edit ' + nf.lastQid + ' in Entity Frame', function () { loadEntity(nf.lastQid); setSub('entity'); }) : null) : null);
    }

    var tf = {type: live.type || null, isNew: false, rows: [], parent: '', meta: '', envelope: null};

    function loadType(t) {
      tf.type = t; tf.isNew = !t; live.type = t; tf.envelope = null;
      var card = t ? m.schema.get(t) : null;
      tf.parent = card && card.parent_type || '';
      tf.meta = card ? card.meta_kind : 'general';
      tf.rows = ((card && card.expected_predicates) || []).map(function (p) {
        var def = m.predicateDef(p);
        var info = F.slots.predicateInfo(m, p);
        return {slug: p, existing: true, locked: !!def, cardinality: info.cardinality, value_kind: info.valueKind,
          inverse: def && def.inverse || '', description: def && def.description || ''};
      });
    }

    function renderTypes() {
      var tree = F.slots.typeTree(m);
      if (tf.type && !m.schema.get(tf.type) && !tf.isNew) loadType(tf.type);
      if (!tf.type && !tf.isNew && tree.length) loadType(tree[0].type);
      var editable = m.mode !== 'synthesize';
      var list = h('div', {'class': 'ftypes-list', role: 'listbox', 'aria-label': 'Schema cards'},
        tree.map(function (t) {
          var n = F.slots.entitiesOfType(m, t.type).length;
          var row = h('div', {'class': 'ftype' + (t.type === tf.type && !tf.isNew ? ' active' : ''), role: 'option'},
            P(t.type, 'type'), ' ', t.card ? metaBadge(t.card.meta_kind) : h('span', {'class': 'mut'}, '(no card)'),
            h('span', {'class': 'mut'}, ' ' + n + ' ent · ' + ((t.card && t.card.expected_predicates) || []).length + ' exp'));
          row.style.paddingLeft = (4 + t.depth * 14) + 'px';
          row.addEventListener('click', function (ev) { if (!(ev.target.closest && ev.target.closest('.pres'))) { loadType(t.type); renderTypes(); } });
          return row;
        }),
        editable ? d.button('+ New type', function () { loadType(null); renderTypes(); }) : null);
      var slugIn = h('input', {size: 24, value: tf.isNew ? (tf.type || '') : tf.type, disabled: !tf.isNew, 'aria-label': 'Type slug', placeholder: 'type slug',
        oninput: function () { tf.type = slugIn.value.trim(); }});
      var parentSel = d.select([['', '(no parent)']].concat(tree.filter(function (t) { return t.type !== tf.type; }).map(function (t) { return [t.type, t.type]; })),
        tf.parent, {'aria-label': 'Parent type', onchange: function () { tf.parent = parentSel.value; renderTypes(); }});
      var metaSel = d.select(F.slots.META_KINDS, tf.meta || 'general', {'aria-label': 'Meta kind', onchange: function () { tf.meta = metaSel.value; }});
      var inherited = [];
      if (tf.parent) m.expectedPredicates(tf.parent).forEach(function (p) { if (!tf.rows.some(function (r) { return r.slug === p; })) inherited.push(p); });
      var grid = h('table', {'class': 'grid ftgrid'},
        h('thead', null, h('tr', null, ['slug', 'cardinality', 'value kind', 'inverse', 'description', ''].map(function (t) { return h('th', null, t); }))),
        h('tbody', null, tf.rows.map(function (r, i) {
          function inp(key, size) {
            return h('input', {size: size, value: r[key] || '', disabled: !editable, 'aria-label': key + ' of ' + (r.slug || 'new predicate'), oninput: function (ev) { r[key] = ev.target.value; }});
          }
          return h('tr', {'class': r.existing ? 'existing' : 'added'},
            h('td', null, r.existing ? P(r.slug, 'predicate') : inp('slug', 16)),
            h('td', null, r.locked ? h('span', {title: 'define_type cannot change an existing predicate\'s cardinality'}, r.cardinality + ' 🔒')
              : d.select(['single', 'multi'], r.cardinality, {disabled: !editable, 'aria-label': 'Cardinality', onchange: function (ev) { r.cardinality = ev.target.value; }})),
            h('td', null, d.select(['entity', 'literal'], r.value_kind, {disabled: !editable, 'aria-label': 'Value kind', onchange: function (ev) { r.value_kind = ev.target.value; }})),
            h('td', null, inp('inverse', 12)),
            h('td', null, inp('description', 28)),
            h('td', null, r.existing ? h('span', {'class': 'mut', title: 'define_type only extends a card'}, '·')
              : h('button', {type: 'button', 'class': 'cf-x', 'aria-label': 'Remove row', onclick: function () { tf.rows.splice(i, 1); renderTypes(); }}, '×')));
        }), inherited.map(function (p) {
          var info = F.slots.predicateInfo(m, p);
          return h('tr', {'class': 'inherited mut'}, h('td', null, P(p, 'predicate')), h('td', null, info.cardinality), h('td', null, info.valueKind),
            h('td', {colspan: '3'}, 'inherited from ', P(tf.parent, 'type')));
        })));
      var err = h('div', {'class': 'err-inline', role: 'alert'});
      function submit() {
        var t = (tf.type || '').trim();
        if (!/^[a-z0-9*+=!?_.-]{1,128}$/.test(t)) { d.replace(err, 'Type slug must match [a-z0-9*+=!?_.-]{1,128}.'); return; }
        var specs = [];
        var bad = null;
        tf.rows.forEach(function (r) {
          var slug = String(r.slug || '').trim();
          if (!slug) return;
          if (!/^[a-z0-9*+=!?_.-]{1,128}$/.test(slug)) bad = 'Predicate slug ' + slug + ' is not a valid slug.';
          var spec = {slug: slug, cardinality: r.cardinality, value_kind: r.value_kind};
          if (String(r.inverse || '').trim()) spec.inverse = String(r.inverse).trim();
          if (String(r.description || '').trim()) spec.description = String(r.description).trim();
          specs.push(spec);
        });
        if (bad) { d.replace(err, bad); return; }
        if (!specs.length) { d.replace(err, 'define_type needs at least one expected predicate.'); return; }
        var args = {type: t, expected_predicates: specs, meta_kind: tf.meta || 'general'};
        if (tf.parent) args.parent_type = tf.parent;
        d.replace(err, '');
        Cart.cmd.defineType(m.id, args, {label: 'define_type ' + t}).then(function (r) {
          tf.isNew = false;
          tf.envelope = r && r.queued ? h('p', {'class': 'mut'}, 'Queued. End Edits sends it.')
            : h('div', null, 'v' + r.cluster_version + ' · inherited expected: ', (r.inherited_expected || []).map(function (p, i) { return [i ? ', ' : '', P(p, 'predicate')]; }));
          live.type = t;
          renderTypes();
        }, function (e) { d.replace(err, e.message); });
      }
      var editor = h('div', {'class': 'ftype-editor'},
        h('div', {'class': 'av'},
          h('div', {'class': 'av-group'}, tf.isNew ? 'New schema card' : ['Schema card ', P(tf.type, 'type')]),
          h('div', {'class': 'av-row'}, h('label', null, h('span', {'class': 'av-prompt'}, 'Type:'), ' ', slugIn)),
          h('div', {'class': 'av-row'}, h('label', null, h('span', {'class': 'av-prompt'}, 'Parent type:'), ' ', parentSel)),
          h('div', {'class': 'av-row'}, h('label', null, h('span', {'class': 'av-prompt'}, 'Meta kind:'), ' ', metaSel))),
        h('div', {'class': 'fsec'}, 'Expected predicates'),
        grid,
        editable ? h('div', {'class': 'bar'}, d.button('+ predicate', function () {
          tf.rows.push({slug: '', existing: false, locked: false, cardinality: 'single', value_kind: 'literal', inverse: '', description: ''});
          renderTypes();
          var added = body.querySelectorAll('.ftgrid tr.added');
          var first = added.length ? added[added.length - 1].querySelector('input') : null;
          if (first) first.focus();
        }), h('span', {'class': 'mut'}, ' define_type only extends a card: rows cannot be removed and an existing predicate keeps its cardinality.')) : null,
        err,
        editable ? h('div', {'class': 'av-end'}, d.button('Abort', function () { loadType(tf.isNew ? null : tf.type); renderTypes(); }), ' ',
          d.button('Commit define_type', submit, {'class': 'act primary'}),
          h('span', {'class': 'mut'}, ' mode ' + m.mode + (Cart.cmd.queue.isOpen() ? ' · queued until End Edits' : ''))) :
          h('p', {'class': 'mut fnote'}, 'define_type is not available in synthesize mode; schema cards are read-only here.'),
        tf.envelope ? h('div', {'class': 'fenv card'}, tf.envelope) : null,
        !tf.isNew && tf.type ? h('div', {'class': 'fents'}, h('div', {'class': 'fsec'}, 'Entities of this type'),
          d.more(F.slots.entitiesOfType(m, tf.type).sort(), 30, function (q) { return h('span', {'class': 'fent'}, P(q, 'entity'), ' '); })) : null);
      d.replace(body, h('div', {'class': 'ftypes'}, list, editor));
    }

    api.loadEntity = function (q, predicate) {
      loadEntity(q);
      if (sub !== 'entity') setSub('entity'); else renderEntity();
      if (predicate && api.focusSlot) api.focusSlot(predicate);
    };
    api.loadType = function (t) { loadType(t); if (sub !== 'types') setSub('types'); else renderTypes(); };
    api.sub = function () { return sub; };
    live.instance = api;

    d.replace(el, h('div', {'class': 'frame'}, h('div', {'class': 'bar'}, tabs), body));
    if (ctx.focus && Cart.presentation.isa(ctx.focus.type, 'entity') && m.entities.has(ctx.focus.obj)) { loadEntity(ctx.focus.obj); sub = 'entity'; }
    if (ctx.focus && ctx.focus.type === 'type') { loadType(ctx.focus.obj); sub = 'types'; }
    setSub(sub);

    return {
      focus: function (obj, type) {
        if (Cart.presentation.isa(type, 'entity') && m.entities.has(obj)) api.loadEntity(obj);
        else if (type === 'missing-facet') api.loadEntity(obj.qid, obj.predicate);
        else if (type === 'type') api.loadType(obj);
      },
      refresh: function (nm) {
        m = nm;
        F.widgets.releaseWithin(body);
        renderTabs();
        if (sub === 'types' && tf.type && !tf.isNew && m.schema.get(tf.type)) { var keep = tf.envelope; loadType(tf.type); tf.envelope = keep; }
        if (sub === 'entity') renderEntity(); else if (sub === 'new') renderNew(); else renderTypes();
      },
      unmount: function () { F.widgets.releaseWithin(el); live.instance = null; }
    };
  }
});

Cart.translator({name: 'Edit in Frame', from: 'entity', gesture: 'left', view: 'frame', priority: 6,
  test: function (q, ctx) { return ctx.view === 'frame' && !!live.instance && live.instance.sub() === 'entity' && !!ctx.model && ctx.model.entities.has(q); },
  doc: function (q) { return 'Edit ' + Cart.presentation.describe(q, 'entity') + ' in the frame editor'; },
  run: function (q, ctx) { live.instance.loadEntity(q); ctx.setFocus(q, 'entity'); }});
Cart.translator({name: 'Edit in Frame', from: 'entity', view: 'frame',
  test: function (q, ctx) { return ctx.view !== 'frame' && !!ctx.model && ctx.model.entities.has(q) && !ctx.model.entity(q).is_stub; },
  run: function (q, ctx) { ctx.navigate('frame', q, 'entity'); }});
Cart.translator({name: 'Fill slot in Frame', from: 'missing-facet', gesture: 'left', view: 'frame', priority: 4,
  test: function (o, ctx) { return ctx.view === 'frame' && !!live.instance; },
  doc: function (o) { return 'Open the ' + o.predicate + ' slot'; },
  run: function (o) { live.instance.loadEntity(o.qid, o.predicate); }});
Cart.translator({name: 'Fill slot in Frame', from: 'missing-facet', view: 'frame',
  test: function (o, ctx) { return ctx.view !== 'frame'; },
  run: function (o, ctx) { ctx.navigate('frame', o.qid, 'entity'); }});
Cart.translator({name: 'Edit schema card', from: 'type', gesture: 'left', view: 'frame', priority: 6,
  test: function (t, ctx) { return ctx.view === 'frame' && !!live.instance; },
  doc: function (t) { return 'Edit the ' + t + ' schema card'; },
  run: function (t) { live.instance.loadType(t); }});
Cart.translator({name: 'Edit schema card', from: 'type', view: 'frame',
  test: function (t, ctx) { return ctx.view !== 'frame'; },
  run: function (t, ctx) { live.sub = 'types'; live.type = t; ctx.navigate('frame', t, 'type'); }});
