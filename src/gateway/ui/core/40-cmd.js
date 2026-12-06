'use strict';
var d = Cart.dom, h = d.h, A = Cart.api, S = Cart.store;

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

var openDialogs = [];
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
      var i = openDialogs.indexOf(dlg);
      if (i >= 0) openDialogs.splice(i, 1);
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
    openDialogs.push(dlg);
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
    document.body.appendChild(dlg);
    dlg.querySelector('.primary').focus();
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
  if (r.fact_ids) row('asserted', [r.fact_ids.length + ' fact(s)']);
  if (r.retracted) row('retracted', [d.shortId(r.retracted)]);
  if (r.cascaded) row('cascaded', [r.cascaded.length ? sep(r.cascaded.map(d.shortId)) : 'none']);
  row('created', sep(list(r.created_entities).map(function (q) { return P(q, 'entity'); })));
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

var queue = null;
var queueListeners = [];
function notifyQueue() {
  queueListeners.forEach(function (fn) { try { fn(queue); } catch (e) { setTimeout(function () { throw e; }); } });
}

function modeOf(cluster, fixed) {
  if (fixed) return Promise.resolve(fixed);
  return S.info(cluster).then(function (inf) { return A.modeFor(inf); });
}

function lastWrite(text, kind) {
  if (Cart.shell && Cart.shell.noteWrite) Cart.shell.noteWrite(text, kind);
}

function send(toolName, cluster, args, meta) {
  return ensureAgent().then(function () { return modeOf(cluster, meta.mode); }).then(function (mode) {
    return A.tool(toolName, mode, args);
  }).then(function (r) {
    S.invalidate(cluster);
    lastWrite(toolName + ' ok' + (r && r.cluster_version !== undefined ? ' → v' + r.cluster_version : ''), 'ok');
    if (!meta.quiet) toast(meta.label || toolName, envelopeNodes(r, cluster), envelopeHasNews(r) ? 'warn' : 'ok', envelopeHasNews(r));
    return r;
  }, function (e) {
    lastWrite(toolName + ' failed: ' + e.message, 'bad');
    if (!meta.quiet) { toast(toolName + ' failed', d.fail(e), 'bad'); e.reported = true; }
    throw e;
  });
}

function write(toolName, cluster, args, meta) {
  meta = meta || {};
  if (queue && meta.queueable !== false) {
    var base = S.peek(cluster);
    if (!queue.base.has(cluster)) queue.base.set(cluster, base);
    queue.ops.push({tool: toolName, cluster: cluster, args: args, meta: meta});
    notifyQueue();
    return Promise.resolve({queued: true});
  }
  return send(toolName, cluster, args, meta);
}

function anchorKeysFor(cluster, facts) {
  var m = S.peek(cluster);
  if (!m || m.layer !== 'source-catalog') return undefined;
  var keys = [];
  facts.forEach(function (f) {
    m.anchorsOfEntity(f.subject).forEach(function (a) { if (!a.missing && keys.indexOf(a.anchor_key) < 0) keys.push(a.anchor_key); });
  });
  return keys.length ? keys : undefined;
}

function tell(cluster, facts, opts) {
  opts = opts || {};
  if (opts.source_anchor_keys === undefined) opts = Object.assign({}, opts, {source_anchor_keys: anchorKeysFor(cluster, facts)});
  var args = {cluster: cluster, facts: facts, source_ref: opts.source_ref || sourceRef(opts.view)};
  ['entities', 'confidence', 'source_anchor_keys', 'on_conflict'].forEach(function (k) { if (opts[k] !== undefined) args[k] = opts[k]; });
  return write('tell', cluster, args, {label: opts.label || 'tell ' + facts.length + ' fact(s)', quiet: opts.quiet});
}

function untell(cluster, factId, reason, opts) {
  opts = opts || {};
  return write('untell', cluster, {cluster: cluster, fact_id: factId, reason: reason}, {label: 'untell ' + d.shortId(factId), quiet: opts.quiet});
}

function simple(toolName, clusterKey, fixedMode) {
  return function (cluster, args, opts) {
    var a = Object.assign({}, args);
    a[clusterKey] = cluster;
    return write(toolName, cluster, a, Object.assign({mode: fixedMode, label: toolName}, opts || {}));
  };
}

function pendingOps(cluster) {
  return queue ? queue.ops.filter(function (op) { return op.cluster === cluster; }) : [];
}

function pendingFacts(cluster, subject) {
  var out = [];
  pendingOps(cluster).forEach(function (op) {
    if (op.tool !== 'tell') return;
    op.args.facts.forEach(function (f) {
      if (!subject || f.subject === subject) out.push({subject: f.subject, predicate: f.predicate, object: f.object, status: 'pending', pending: true, id: null});
    });
  });
  return out;
}

function pendingRetractions(cluster) {
  var set = new Set();
  pendingOps(cluster).forEach(function (op) { if (op.tool === 'untell') set.add(op.args.fact_id); });
  return set;
}

function valuesOf(model, subject, predicate) {
  if (!model) return [];
  return model.factsAbout(subject, predicate).map(function (f) { return JSON.stringify(f.object); }).sort();
}

function conflictsFor(cluster, base, fresh) {
  var rows = [];
  var seen = {};
  pendingOps(cluster).forEach(function (op) {
    var touches = [];
    if (op.tool === 'tell') op.args.facts.forEach(function (f) { touches.push([f.subject, f.predicate, JSON.stringify(f.object)]); });
    if (op.tool === 'untell') {
      var f = base && base.facts.get(op.args.fact_id);
      if (f) touches.push([f.subject, f.predicate, '(retract ' + JSON.stringify(f.object) + ')']);
      var cur = fresh.facts.get(op.args.fact_id);
      if (!cur || !S.isLive(cur)) rows.push({subject: f ? f.subject : '?', predicate: f ? f.predicate : '?', old: 'live', current: cur ? cur.status : 'missing', proposed: 'retract'});
    }
    touches.forEach(function (t) {
      var key = t[0] + '\u0000' + t[1];
      var oldV = valuesOf(base, t[0], t[1]).join(' | '), curV = valuesOf(fresh, t[0], t[1]).join(' | ');
      if (seen[key]) { seen[key].proposed += ' ; ' + t[2]; return; }
      if (oldV !== curV) { seen[key] = {subject: t[0], predicate: t[1], old: oldV || '∅', current: curV || '∅', proposed: t[2]}; rows.push(seen[key]); }
    });
  });
  return rows;
}

function begin() {
  if (queue) return;
  queue = {ops: [], base: new Map()};
  lastWrite('Begin Edits: writes are queued', 'warn');
  notifyQueue();
}

function abort() {
  if (!queue) return;
  var n = queue.ops.length;
  queue = null;
  lastWrite('Abort Edits: dropped ' + n + ' queued write(s)', 'warn');
  notifyQueue();
}

function flushCluster(cluster, ops) {
  var untells = ops.filter(function (o) { return o.tool === 'untell'; });
  var tells = ops.filter(function (o) { return o.tool === 'tell'; });
  var others = ops.filter(function (o) { return o.tool !== 'tell' && o.tool !== 'untell'; });
  var batches = [];
  tells.forEach(function (o) {
    var b = batches[batches.length - 1];
    if (!b || b.args.source_ref !== o.args.source_ref || b.args.facts.length + o.args.facts.length > 200 ||
        JSON.stringify(b.extra) !== JSON.stringify(extraOf(o.args))) {
      b = {args: Object.assign({}, o.args, {facts: []}), extra: extraOf(o.args), entities: []};
      batches.push(b);
    }
    b.args.facts = b.args.facts.concat(o.args.facts);
    if (o.args.entities) b.entities = b.entities.concat(o.args.entities);
  });
  var steps = [];
  untells.forEach(function (o) { steps.push(function () { return send('untell', cluster, o.args, {label: o.meta.label}); }); });
  batches.forEach(function (b) {
    if (b.entities.length) b.args.entities = b.entities;
    else delete b.args.entities;
    steps.push(function () { return send('tell', cluster, b.args, {label: 'End Edits: tell ' + b.args.facts.length + ' fact(s)'}); });
  });
  others.forEach(function (o) { steps.push(function () { return send(o.tool, cluster, o.args, o.meta); }); });
  return steps.reduce(function (p, step) { return p.then(step); }, Promise.resolve());
}

function extraOf(args) { return {confidence: args.confidence, on_conflict: args.on_conflict, keys: args.source_anchor_keys}; }

function end() {
  if (!queue) return Promise.resolve();
  var q = queue;
  if (!q.ops.length) { queue = null; notifyQueue(); return Promise.resolve(); }
  var clusters = [];
  q.ops.forEach(function (o) { if (clusters.indexOf(o.cluster) < 0) clusters.push(o.cluster); });
  return ensureAgent().then(function () {
    return Promise.all(clusters.map(function (c) { S.invalidate(c); return S.cluster(c).then(function (m) { return [c, m]; }); }));
  }).then(function (pairs) {
    var conflicts = [];
    pairs.forEach(function (p) {
      var base = q.base.get(p[0]);
      if (base && base.version !== p[1].version) {
        conflictsFor(p[0], base, p[1]).forEach(function (r) { r.cluster = p[0]; r.from = base.version; r.to = p[1].version; conflicts.push(r); });
      }
    });
    if (!conflicts.length) return true;
    var table = h('table', {'class': 'grid'},
      h('thead', null, h('tr', null, ['cluster', 'subject', 'predicate', 'old', 'current', 'proposed'].map(function (t) { return h('th', null, t); }))),
      h('tbody', null, conflicts.map(function (r) {
        return h('tr', null, h('td', null, r.cluster + ' v' + r.from + '→v' + r.to), h('td', null, Cart.present(r.subject, 'entity')),
          h('td', null, r.predicate), h('td', null, r.old), h('td', null, r.current), h('td', null, r.proposed));
      })));
    return confirmDialog('End Edits: the cluster changed while you were editing', [
      h('p', null, 'These subject/predicate pairs were modified by someone else since Begin Edits. Proceed sends your queued writes anyway.'),
      table], 'Send anyway');
  }).then(function (go) {
    if (!go) { lastWrite('End Edits paused: queue kept', 'warn'); return; }
    queue = null;
    notifyQueue();
    return clusters.reduce(function (p, c) {
      return p.then(function () { return flushCluster(c, q.ops.filter(function (o) { return o.cluster === c; })); });
    }, Promise.resolve()).then(function () {
      lastWrite('End Edits: sent ' + q.ops.length + ' queued write(s)', 'ok');
    }, function (e) {
      queue = q;
      notifyQueue();
      lastWrite('End Edits failed; queue restored: ' + e.message, 'bad');
      throw e;
    });
  });
}

function parseLiteral(text) {
  var t = String(text).trim();
  if (t === 'true') return true;
  if (t === 'false') return false;
  return t;
}

function objectFor(kind, value) {
  return kind === 'entity' ? {entity: String(value).trim()} : {literal: parseLiteral(value)};
}

function quickAssert(cluster, subject, predicate, opts) {
  opts = opts || {};
  var m = S.peek(cluster);
  var def = m && predicate ? m.predicateDef(predicate) : null;
  var kind = def ? def.value_kind : (opts.kind || 'literal');
  var fields = [
    {name: 'subject', label: 'Subject', value: subject, required: true, accept: 'entity'},
    {name: 'predicate', label: 'Predicate', value: predicate || '', required: true,
      hint: def ? def.cardinality + '-valued ' + def.value_kind + (def.description ? '; ' + def.description : '') : null},
    {name: 'kind', label: 'Value kind', type: 'select', value: kind, options: ['entity', 'literal']},
    {name: 'value', label: 'Value', value: opts.value || '', required: true, accept: 'entity',
      hint: 'For an entity, click any entity presentation or type its qid or slug.'}
  ];
  var catalog = m && m.layer === 'source-catalog';
  if (catalog) {
    fields.push({name: 'anchors', label: 'Source anchors', value: (anchorKeysFor(cluster, [{subject: subject}]) || []).join(', '),
      required: true, hint: 'Comma-separated anchor keys; catalog facts must cite at least one.'});
  }
  return form('Quick-Assert on ' + (m ? m.label(subject) : subject), fields, {ok: 'Tell'}).then(function (v) {
    if (!v) return null;
    var fact = {subject: v.subject.trim(), predicate: v.predicate.trim(), object: objectFor(v.kind, v.value)};
    var keys = catalog ? v.anchors.split(',').map(function (k) { return k.trim(); }).filter(Boolean) : undefined;
    return tell(cluster, [fact], {view: opts.view, label: 'tell ' + fact.predicate, source_anchor_keys: keys});
  });
}

function retractFact(cluster, fact, opts) {
  opts = opts || {};
  var m = S.peek(cluster);
  return form('Retract fact ' + d.shortId(fact.id), [
    {name: 'reason', label: 'Reason', type: 'textarea', required: true, value: opts.reason || ''}
  ], {intro: m ? Cart.presentation.describe(fact, 'fact') : fact.id, ok: 'Untell'}).then(function (v) {
    if (!v) return null;
    return untell(cluster, fact.id, v.reason.trim());
  });
}

Cart.defineType('missing-facet', {describe: function (o) { return o.predicate + ' missing'; }});
Cart.defineType('pending-fact', {supertypes: [], describe: function (f) { return 'pending: ' + f.subject + ' ' + f.predicate; }});

Cart.toast = toast;
Cart.ui = {form: form, confirm: confirmDialog, ensureAgent: ensureAgent};
Cart.cmd = {
  tell: tell,
  untell: untell,
  defineType: simple('define_type', 'cluster'),
  catalogEntity: simple('catalog_entity', 'cluster', 'catalog'),
  recordAlignment: simple('record_alignment', 'synth_cluster', 'synthesize'),
  applyDerivation: simple('apply_derivation', 'synth_cluster', 'synthesize'),
  reweightProfile: simple('reweight_synthesis_profile', 'synth_cluster', 'synthesize'),
  markOutOfScope: function (cluster, anchorKeys, rationale, opts) {
    return write('mark_anchor_out_of_scope', cluster, {cluster: cluster, anchor_keys: anchorKeys, rationale: rationale},
      Object.assign({mode: 'catalog', label: 'mark out of scope'}, opts || {}));
  },
  resolveCq: simple('resolve_competency_question', 'cluster', 'catalog'),
  sourceRef: sourceRef,
  envelope: envelopeNodes,
  queue: {
    begin: begin, end: end, abort: abort,
    isOpen: function () { return !!queue; },
    size: function () { return queue ? queue.ops.length : 0; },
    ops: function () { return queue ? queue.ops.slice() : []; },
    subscribe: function (fn) { queueListeners.push(fn); }
  },
  quickAssert: quickAssert,
  retractFact: retractFact,
  objectFor: objectFor,
  parseLiteral: parseLiteral,
  pendingFacts: pendingFacts,
  pendingRetractions: pendingRetractions
};
