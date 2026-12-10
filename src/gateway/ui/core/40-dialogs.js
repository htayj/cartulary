'use strict';
var d = Cart.dom, h = d.h, A = Cart.api;

var toastBox = null;
function toast(title, body, kind, sticky) {
  if (!toastBox) {
    toastBox = h('div', {id: 'toasts', 'class': 'toasts', 'aria-live': 'polite'});
    document.body.appendChild(toastBox);
  }
  var el = h('div', {'class': 'toast ' + (kind || ''), role: 'status'},
    h('div', {'class': 'toast-head'}, h('strong', null, title),
      h('button', {type: 'button', 'class': 'toast-x', 'aria-label': 'Dismiss', onclick: function () { remove(); }}, '×')),
    body ? h('div', {'class': 'toast-body'}, body) : null);
  function remove() { if (el.parentNode) el.parentNode.removeChild(el); }
  toastBox.appendChild(el);
  if (!sticky) {
    var timer = setTimeout(remove, kind === 'bad' ? 15000 : 7000);
    el.addEventListener('pointerenter', function () { clearTimeout(timer); });
  }
  return el;
}

function form(title, fields, opts) {
  opts = opts || {};
  return new Promise(function (resolve) {
    var controls = {};
    var accepting = null;
    var errorBox = h('div', {'class': 'err-inline', role: 'alert'});
    var rows = fields.map(function (f) {
      var c;
      if (f.type === 'textarea') c = h('textarea', {rows: f.rows || 3, cols: 48, value: f.value || '', placeholder: f.placeholder || null});
      else if (f.type === 'select') c = d.select(f.options || [], f.value);
      else if (f.type === 'checkbox') c = h('input', {type: 'checkbox', checked: !!f.value});
      else c = h('input', {type: f.type || 'text', size: f.size || 40, value: f.value === undefined ? '' : f.value, placeholder: f.placeholder || null});
      controls[f.name] = c;
      var pick = f.accept ? d.button('pick…', function () {
        if (accepting) Cart.context.pop(accepting);
        accepting = Cart.context.push({accepting: f.accept, prompt: 'Use as ' + (f.label || f.name), resolve: function (obj) {
          accepting = null;
          c.value = typeof obj === 'string' ? obj : (obj.qid || obj.id || JSON.stringify(obj));
          c.focus();
        }, cancel: function () { accepting = null; }});
      }, {title: 'Click a ' + [].concat(f.accept).join('/') + ' presentation anywhere to fill this field'}) : null;
      return h('div', {'class': 'av-row'}, h('label', null, h('span', {'class': 'av-prompt'}, (f.label || f.name) + ':'), ' ', c, pick ? ' ' : null, pick),
        f.hint ? h('div', {'class': 'av-hint'}, f.hint) : null);
    });
    function values() {
      var out = {};
      Object.keys(controls).forEach(function (k) {
        var c = controls[k];
        out[k] = c.type === 'checkbox' ? c.checked : c.value;
      });
      return out;
    }
    function close(v) {
      if (dlg.parentNode) dlg.parentNode.removeChild(dlg);
      if (accepting) Cart.context.pop(accepting);
      resolve(v);
    }
    function submit(ev) {
      if (ev) ev.preventDefault();
      var v = values();
      for (var i = 0; i < fields.length; i++) {
        var f = fields[i], val = v[f.name];
        if (f.required && !String(val).trim()) { d.replace(errorBox, (f.label || f.name) + ' is required.'); controls[f.name].focus(); return; }
        if (f.minLength && String(val).trim().length < f.minLength) {
          d.replace(errorBox, (f.label || f.name) + ' needs at least ' + f.minLength + ' characters.'); controls[f.name].focus(); return;
        }
      }
      if (opts.validate) {
        var msg = opts.validate(v);
        if (msg) { d.replace(errorBox, msg); return; }
      }
      close(v);
    }
    var dlg = h('form', {'class': 'dialog av', role: 'dialog', 'aria-label': title, onsubmit: submit},
      h('div', {'class': 'av-group'}, title),
      opts.intro ? h('div', {'class': 'av-intro'}, opts.intro) : null,
      rows, errorBox,
      h('div', {'class': 'av-end'},
        h('button', {type: 'button', 'class': 'act', onclick: function () { close(null); }}, 'Abort'), ' ',
        h('button', {type: 'submit', 'class': 'act primary'}, opts.ok || 'End'),
        h('span', {'class': 'mut'}, ' ', opts.okDoc || 'uses these values')));
    dlg.addEventListener('keydown', function (ev) {
      if (ev.key === 'Escape' && !Cart.context.top()) { ev.preventDefault(); close(null); }
    });
    document.body.appendChild(dlg);
    var first = dlg.querySelector('input,textarea,select');
    if (first) first.focus();
  });
}

function confirmDialog(title, body, ok) {
  return new Promise(function (resolve) {
    var dlg = h('div', {'class': 'dialog av', role: 'dialog', 'aria-label': title},
      h('div', {'class': 'av-group'}, title), h('div', {'class': 'av-intro'}, body),
      h('div', {'class': 'av-end'},
        d.button('Abort', function () { done(false); }), ' ',
        d.button(ok || 'Proceed', function () { done(true); }, {'class': 'act primary'})));
    function done(v) { if (dlg.parentNode) dlg.parentNode.removeChild(dlg); resolve(v); }
    dlg.addEventListener('keydown', function (ev) {
      if (ev.key === 'Escape') { ev.preventDefault(); done(false); }
    });
    document.body.appendChild(dlg);
    var primary = dlg.querySelector('.primary');
    if (primary && primary.focus) primary.focus();
  });
}

function ensureAgent() {
  if (A.hasAgent()) return Promise.resolve(A.agent());
  return form('Who is making this change?', [{name: 'agent', label: 'Agent id', value: 'human:reviewer', required: true,
    hint: 'Sent as X-Cartulary-Agent on every request; stored in this browser.'}], {ok: 'Use'}).then(function (v) {
    if (!v) throw new Error('No agent id; write cancelled.');
    var a = A.setAgent(v.agent);
    if (Cart.shell && Cart.shell.renderStatus) Cart.shell.renderStatus();
    return a;
  });
}

function sourceRef(view) {
  var custom = d.store('cart.sourceRef');
  return custom && custom.trim() ? custom.trim() : 'human-review:/ui/' + (view || (Cart.state && Cart.state.view) || 'ui');
}

function list(xs) { return xs || []; }

function envelopeNodes(r, cluster) {
  if (!r || typeof r !== 'object') return null;
  var P = Cart.present, out = [];
  function row(label, items) { if (items && items.length) out.push(h('div', {'class': 'env-row'}, h('span', {'class': 'env-k'}, label + ' '), items)); }
  function sep(nodes) { var o = []; nodes.forEach(function (n, i) { if (i) o.push(', '); o.push(n); }); return o; }
  if (r.fact_ids && r.fact_ids.length) row('asserted', [r.fact_ids.length + ' fact(s)']);
  if (r.retracted) {
    var ret = Array.isArray(r.retracted) ? r.retracted : [r.retracted];
    if (ret.length) row('retracted', [sep(ret.map(d.shortId))]);
  }
  if (r.retracted_facts && r.retracted_facts.length) row('retracted', [sep(r.retracted_facts.map(d.shortId))]);
  if (r.justification_id) {
    row('unjustified', [d.shortId(r.justification_id) + (r.fact_status ? ' → ' + r.fact_status : '') +
      (r.remaining_justifications !== undefined ? ' (' + r.remaining_justifications + ' remaining)' : '')]);
  }
  if (r.cascaded) row('cascaded', [r.cascaded.length ? sep(r.cascaded.map(d.shortId)) : 'none']);
  row('created', sep(list(r.created_entities).map(function (q) { return P(q, 'entity'); })));
  row('updated', sep(list(r.updated_entities).map(function (q) { return P(q, 'entity'); })));
  if (r.entity && r.entity.qid) row('cataloged', [P(r.entity.qid, 'entity')]);
  list(r.missing_expected_facets).forEach(function (mf) {
    row('missing facets', [P(mf.entity, 'entity'), ': ', sep(list(mf.predicates).map(function (p) {
      return P({qid: mf.entity, predicate: p, cluster: cluster}, 'missing-facet', {label: p});
    }))]);
  });
  if (r.missing_pillar_facets && r.missing_pillar_facets.length && r.entity) {
    row('missing pillar facets', sep(r.missing_pillar_facets.map(function (p) {
      return P({qid: r.entity.qid, predicate: p, cluster: cluster}, 'missing-facet', {label: p});
    })));
  }
  row('frontier stubs', sep(list(r.frontier_stubs || r.new_frontier_stubs).map(function (q) { return P(q, 'entity'); })));
  row('contradictions', sep(list(r.active_contradictions || r.active_invariant_conflicts).map(function (f) { return P(f, 'finding'); })));
  list(r.possible_duplicates).forEach(function (pd) {
    row('possible duplicates of "' + pd.query + '"', sep(list(pd.candidates).map(function (c) {
      return h('span', null, P(c.qid, 'entity'), h('span', {'class': 'mut'}, ' ' + Number(c.score).toFixed(2)));
    })));
  });
  if (r.cluster_version !== undefined) row('version', ['v' + r.cluster_version]);
  if (r.remaining_uncataloged_anchors !== undefined) row('uncataloged anchors left', [String(r.remaining_uncataloged_anchors)]);
  if (r.new_revision_id) row('new revision', [P(r.new_revision_id, 'cluster')]);
  return out.length ? h('div', {'class': 'envelope'}, out) : null;
}

function envelopeHasNews(r) {
  return !!r && ['missing_expected_facets', 'frontier_stubs', 'active_contradictions', 'possible_duplicates', 'missing_pillar_facets', 'new_frontier_stubs']
    .some(function (k) { return r[k] && r[k].length; });
}

function parseLiteral(text, datatype) {
  var raw = text === undefined || text === null ? '' : String(text);
  var t = raw.trim();
  if (datatype === 'integer') {
    if (!/^-?\d+$/.test(t)) throw new Error('Expected an integer literal, got "' + t + '".');
    var nInt = parseInt(t, 10);
    if (!Number.isSafeInteger(nInt)) throw new Error('Integer out of safe range: "' + t + '".');
    return {literal: nInt === 0 ? 0 : nInt, datatype: 'integer'};
  }
  if (datatype === 'decimal') {
    if (!/^-?\d+(?:\.\d+)?$/.test(t)) throw new Error('Expected a decimal literal, got "' + t + '".');
    var nDec = parseFloat(t);
    if (!isFinite(nDec)) throw new Error('Invalid decimal literal: "' + t + '".');
    return {literal: nDec === 0 ? 0 : nDec, datatype: 'decimal'};
  }
  if (datatype === 'boolean') {
    if (t === 'true' || t === 'false') return {literal: t === 'true', datatype: 'boolean'};
    throw new Error('Expected a boolean literal (true or false), got "' + t + '".');
  }
  if (datatype === 'date') {
    return {literal: t, datatype: 'date'};
  }
  if (datatype === 'json') {
    if (text !== null && typeof text === 'object') return {literal: text, datatype: 'json'};
    var val;
    try { val = JSON.parse(t); } catch (e) { throw new Error('Not valid JSON: ' + e.message); }
    return {literal: val, datatype: 'json'};
  }
  if (datatype === 'string') {
    return {literal: t, datatype: 'string'};
  }
  if (t === 'true') return {literal: true, datatype: 'boolean'};
  if (t === 'false') return {literal: false, datatype: 'boolean'};
  if (/^-?\d+$/.test(t)) {
    var autoInt = parseInt(t, 10);
    if (Number.isSafeInteger(autoInt)) return {literal: autoInt === 0 ? 0 : autoInt, datatype: 'integer'};
  }
  if (/^-?\d+\.\d+$/.test(t)) {
    var autoDec = parseFloat(t);
    if (isFinite(autoDec)) return {literal: autoDec === 0 ? 0 : autoDec, datatype: 'decimal'};
  }
  return {literal: t};
}

function objectFor(kind, raw, datatype) {
  if (kind === 'entity') return {entity: String(raw).trim()};
  if (kind === 'json') return parseLiteral(raw, 'json');
  return parseLiteral(raw, datatype);
}

Cart.defineType('missing-facet', {describe: function (o) { return o.predicate + ' missing'; }});
Cart.defineType('pending-fact', {supertypes: [], describe: function (f) { return 'pending: ' + f.subject + ' ' + f.predicate; }});

Cart.toast = toast;
Cart.ui = {
  form: form,
  confirm: confirmDialog,
  ensureAgent: ensureAgent,
  sourceRef: sourceRef,
  envelope: envelopeNodes,
  envelopeHasNews: envelopeHasNews,
  parseLiteral: parseLiteral,
  objectFor: objectFor
};
