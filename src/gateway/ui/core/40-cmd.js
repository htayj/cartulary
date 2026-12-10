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

function isStaleVersionError(e) {
  if (!e) return false;
  var errObj = e.data && e.data.error ? e.data.error : null;
  var code = errObj && errObj.code;
  var kind = errObj && errObj.data && errObj.data.kind;
  if (code === -32013 || kind === 'stale-cluster-version') return true;
  return e.status === 409 && /stale|version/i.test(String(e.message || ''));
}

function staleConflictMessage(e, cluster) {
  var errObj = e && e.data && e.data.error ? e.data.error : null;
  var info = errObj && errObj.data ? errObj.data : null;
  var detail = info && info.expected !== undefined && info.actual !== undefined
    ? ' (expected v' + info.expected + ', actual v' + info.actual + ')' : '';
  return (cluster ? cluster + ': ' : '') + 'Cluster changed concurrently' + detail +
    '. No changes were committed; refresh and retry.';
}

function send(toolName, cluster, args, meta) {
  meta = meta || {};
  return ensureAgent().then(function () { return modeOf(cluster, meta.mode); }).then(function (mode) {
    return A.tool(toolName, mode, args);
  }).then(function (r) {
    S.invalidate(cluster);
    lastWrite(toolName + ' ok' + (r && r.cluster_version !== undefined ? ' → v' + r.cluster_version : ''), 'ok');
    if (!meta.quiet) toast(meta.label || toolName, envelopeNodes(r, cluster), envelopeHasNews(r) ? 'warn' : 'ok', envelopeHasNews(r));
    return r;
  }, function (e) {
    if (isStaleVersionError(e)) {
      var msg = staleConflictMessage(e, cluster);
      lastWrite(toolName + ' conflict (409): ' + msg, 'bad');
      if (!meta.quiet) { toast('Version conflict (HTTP 409)', msg, 'bad', true); e.reported = true; }
    } else {
      lastWrite(toolName + ' failed: ' + e.message, 'bad');
      if (!meta.quiet) { toast(toolName + ' failed', d.fail(e), 'bad'); e.reported = true; }
    }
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
  ['entities', 'confidence', 'source_anchor_keys', 'on_conflict', 'expected_version'].forEach(function (k) {
    if (opts[k] !== undefined && opts[k] !== null) args[k] = opts[k];
  });
  return write('tell', cluster, args, {label: opts.label || 'tell ' + facts.length + ' fact(s)', quiet: opts.quiet, queueable: opts.queueable});
}

function untell(cluster, factId, reason, opts) {
  opts = opts || {};
  var args = {cluster: cluster, fact_id: factId, reason: reason};
  if (opts.expected_version !== undefined && opts.expected_version !== null) args.expected_version = opts.expected_version;
  return write('untell', cluster, args, {label: opts.label || 'untell ' + d.shortId(factId), quiet: opts.quiet, queueable: opts.queueable});
}

function mutate(cluster, payload, opts) {
  payload = payload || {};
  opts = opts || {};
  var args = {cluster: cluster};
  var expected = payload.expected_version !== undefined ? payload.expected_version : opts.expected_version;
  if (expected !== undefined && expected !== null) args.expected_version = expected;
  if (payload.untells && payload.untells.length) args.untells = payload.untells;
  if (payload.entities && payload.entities.length) args.entities = payload.entities;
  if (payload.facts !== undefined) args.facts = payload.facts;
  var facts = args.facts || [];
  var srcRef = payload.source_ref || opts.source_ref || (facts.length ? sourceRef(opts.view) : undefined);
  if (srcRef) args.source_ref = srcRef;
  var anchorKeys = payload.source_anchor_keys !== undefined ? payload.source_anchor_keys
    : (opts.source_anchor_keys !== undefined ? opts.source_anchor_keys : (facts.length ? anchorKeysFor(cluster, facts) : undefined));
  if (anchorKeys && anchorKeys.length) args.source_anchor_keys = anchorKeys;
  var onConflict = payload.on_conflict || opts.on_conflict;
  if (onConflict) args.on_conflict = onConflict;
  var parts = [];
  if (args.untells && args.untells.length) parts.push('-' + args.untells.length);
  if (args.entities && args.entities.length) parts.push(args.entities.length + ' ent');
  if (facts.length) parts.push('+' + facts.length);
  var defaultLabel = 'mutate' + (parts.length ? ' (' + parts.join(', ') + ')' : '');
  return write('mutate', cluster, args, {label: opts.label || defaultLabel, quiet: opts.quiet, queueable: opts.queueable});
}

function unjustify(cluster, justificationId, reason, opts) {
  opts = opts || {};
  var args = {cluster: cluster, justification_id: justificationId, reason: reason};
  if (opts.expected_version !== undefined && opts.expected_version !== null) args.expected_version = opts.expected_version;
  return write('unjustify', cluster, args, {
    mode: 'general',
    label: opts.label || 'unjustify ' + d.shortId(justificationId),
    quiet: opts.quiet,
    queueable: opts.queueable
  });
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
    if (op.tool !== 'tell' && op.tool !== 'mutate') return;
    (op.args.facts || []).forEach(function (f) {
      if (!subject || f.subject === subject) out.push({subject: f.subject, predicate: f.predicate, object: f.object, status: 'pending', pending: true, id: null});
    });
  });
  return out;
}

function pendingRetractions(cluster) {
  var set = new Set();
  pendingOps(cluster).forEach(function (op) {
    if (op.tool === 'untell') set.add(op.args.fact_id);
    if (op.tool === 'mutate') (op.args.untells || []).forEach(function (u) { if (u && u.fact_id) set.add(u.fact_id); });
  });
  return set;
}

var COMPARE_POLICIES = ['none', 'changed', 'all'];
var DIFF_ACTIONS = ['query', 'abort', 'ignore'];
var comparePolicyState = null;
var diffActionState = null;

function getComparePolicy() {
  if (comparePolicyState) return comparePolicyState;
  var stored = d.store('cart.edit.compare');
  return COMPARE_POLICIES.indexOf(stored) >= 0 ? stored : 'changed';
}
function setComparePolicy(v) {
  if (COMPARE_POLICIES.indexOf(v) < 0) return getComparePolicy();
  comparePolicyState = v;
  d.store('cart.edit.compare', v);
  notifyQueue();
  return v;
}
function getDifferenceAction() {
  if (diffActionState) return diffActionState;
  var stored = d.store('cart.edit.diffAction');
  return DIFF_ACTIONS.indexOf(stored) >= 0 ? stored : 'query';
}
function setDifferenceAction(v) {
  if (DIFF_ACTIONS.indexOf(v) < 0) return getDifferenceAction();
  diffActionState = v;
  d.store('cart.edit.diffAction', v);
  notifyQueue();
  return v;
}

function valuesOf(model, subject, predicate) {
  if (!model) return [];
  return model.factsAbout(subject, predicate).map(function (f) { return JSON.stringify(f.object); }).sort();
}

function conflictKey(subject, predicate) {
  return String(subject) + '\u0000' + String(predicate);
}

function conflictsFor(cluster, base, fresh, policy, opsOverride) {
  policy = policy || getComparePolicy();
  if (policy === 'none' || !base || !fresh) return [];
  var ops = opsOverride || pendingOps(cluster);
  var rows = [];
  var seen = {};
  var touchedSubjects = new Set();

  function noteTouch(subj, pred, desc, retractedDead) {
    if (!subj || !pred) return;
    touchedSubjects.add(subj);
    var key = conflictKey(subj, pred);
    if (seen[key]) {
      if (desc) seen[key].proposed = seen[key].proposed ? (seen[key].proposed + ' ; ' + desc) : desc;
      if (retractedDead) seen[key].retractedDead = true;
      return;
    }
    var oldFacts = base.factsAbout(subj, pred).slice();
    var curFacts = fresh.factsAbout(subj, pred).slice();
    var oldV = valuesOf(base, subj, pred).join(' | ');
    var curV = valuesOf(fresh, subj, pred).join(' | ');
    seen[key] = {
      cluster: cluster,
      subject: subj,
      predicate: pred,
      from: base.version,
      to: fresh.version,
      old: oldV || '∅',
      current: curV || '∅',
      proposed: desc || '(modified)',
      oldFacts: oldFacts,
      currentFacts: curFacts,
      touched: true,
      retractedDead: !!retractedDead,
      differs: oldV !== curV,
      defaultChoice: 'proposed'
    };
  }

  ops.forEach(function (op) {
    if (op.tool === 'tell' || op.tool === 'mutate') {
      (op.args.facts || []).forEach(function (f) {
        noteTouch(f.subject, f.predicate, JSON.stringify(f.object), false);
      });
      (op.args.entities || []).forEach(function (e) {
        if (e && e.slug) touchedSubjects.add(cluster + '#' + e.slug);
      });
    }
    var retractIds = [];
    if (op.tool === 'untell') retractIds.push(op.args.fact_id);
    if (op.tool === 'mutate') (op.args.untells || []).forEach(function (u) { if (u && u.fact_id) retractIds.push(u.fact_id); });
    retractIds.forEach(function (fid) {
      var f = (base && base.facts.get(fid)) || (fresh && fresh.facts.get(fid));
      var cur = fresh.facts.get(fid);
      var dead = !cur || !S.isLive(cur);
      if (f) {
        noteTouch(f.subject, f.predicate, '(retract ' + JSON.stringify(f.object) + ')', dead);
      } else if (dead) {
        rows.push({
          cluster: cluster, subject: '?', predicate: '?', from: base.version, to: fresh.version,
          old: 'live', current: cur ? cur.status : 'missing', proposed: 'retract',
          oldFacts: [], currentFacts: [], touched: true, retractedDead: true, differs: true, defaultChoice: 'current'
        });
      }
    });
  });

  Object.keys(seen).forEach(function (k) {
    var row = seen[k];
    if (row.differs || row.retractedDead) rows.push(row);
  });

  if (policy === 'all') {
    touchedSubjects.forEach(function (subj) {
      var preds = new Set();
      (base.factsAbout(subj) || []).forEach(function (f) { preds.add(f.predicate); });
      (fresh.factsAbout(subj) || []).forEach(function (f) { preds.add(f.predicate); });
      Array.from(preds).sort().forEach(function (pred) {
        var key = conflictKey(subj, pred);
        if (seen[key]) return;
        var oldV = valuesOf(base, subj, pred).join(' | ');
        var curV = valuesOf(fresh, subj, pred).join(' | ');
        if (oldV !== curV) {
          rows.push({
            cluster: cluster,
            subject: subj,
            predicate: pred,
            from: base.version,
            to: fresh.version,
            old: oldV || '∅',
            current: curV || '∅',
            proposed: '(unchanged)',
            oldFacts: base.factsAbout(subj, pred).slice(),
            currentFacts: fresh.factsAbout(subj, pred).slice(),
            touched: false,
            retractedDead: false,
            differs: true,
            defaultChoice: 'current'
          });
        }
      });
    });
  }

  return rows;
}

function resolveConflictOps(cluster, ops, conflicts, choices, base, fresh) {
  choices = choices || {};
  var byKey = {};
  var conflictByKey = {};
  (conflicts || []).forEach(function (c) {
    var k = conflictKey(c.subject, c.predicate);
    conflictByKey[k] = c;
    var chosen = choices[cluster + '\u0000' + k] || choices[k] || c.defaultChoice || 'proposed';
    byKey[k] = chosen;
  });

  function factKey(fid) {
    var f = (base && base.facts.get(fid)) || (fresh && fresh.facts.get(fid));
    return f ? conflictKey(f.subject, f.predicate) : null;
  }

  function isLiveFresh(fid) {
    var cur = fresh && fresh.facts.get(fid);
    return !!(cur && S.isLive(cur));
  }

  var originalRetractedKeys = {};
  var originalAssertedKeys = {};
  var keptUntellIds = {};
  var resolved = [];

  (ops || []).forEach(function (op) {
    if (op.tool === 'untell') {
      var fid = op.args.fact_id;
      var k = factKey(fid);
      if (k) originalRetractedKeys[k] = 1;
      var ch = k ? byKey[k] : null;
      if (ch === 'current' || ch === 'old') return;
      if (ch === 'proposed' && !isLiveFresh(fid)) return;
      keptUntellIds[fid] = 1;
      resolved.push(op);
      return;
    }
    if (op.tool === 'tell' || op.tool === 'mutate') {
      var nextArgs = Object.assign({}, op.args);
      if (Array.isArray(op.args.facts)) {
        nextArgs.facts = op.args.facts.filter(function (f) {
          var fk = conflictKey(f.subject, f.predicate);
          originalAssertedKeys[fk] = 1;
          var ch = byKey[fk];
          return ch !== 'current' && ch !== 'old';
        });
      }
      if (Array.isArray(op.args.untells)) {
        nextArgs.untells = op.args.untells.filter(function (u) {
          if (!u || !u.fact_id) return false;
          var uk = factKey(u.fact_id);
          if (uk) originalRetractedKeys[uk] = 1;
          var ch = uk ? byKey[uk] : null;
          if (ch === 'current' || ch === 'old') return false;
          if (ch === 'proposed' && !isLiveFresh(u.fact_id)) return false;
          keptUntellIds[u.fact_id] = 1;
          return true;
        });
      }
      var hasFacts = nextArgs.facts && nextArgs.facts.length > 0;
      var hasUntells = nextArgs.untells && nextArgs.untells.length > 0;
      var hasEnts = nextArgs.entities && nextArgs.entities.length > 0;
      if (hasFacts || hasUntells || hasEnts) {
        resolved.push(Object.assign({}, op, {args: nextArgs}));
      }
      return;
    }
    resolved.push(op);
  });

  (conflicts || []).forEach(function (c) {
    var k = conflictKey(c.subject, c.predicate);
    var ch = byKey[k] || c.defaultChoice || 'proposed';
    if (ch === 'old') {
      (c.currentFacts || []).forEach(function (cf) {
        if (cf && cf.id && !keptUntellIds[cf.id] && isLiveFresh(cf.id)) {
          keptUntellIds[cf.id] = 1;
          resolved.push({tool: 'untell', cluster: cluster, args: {cluster: cluster, fact_id: cf.id, reason: '3-way conflict resolution: restore old value'}, meta: {}});
        }
      });
      var restoreFacts = (c.oldFacts || []).map(function (of) {
        return {subject: c.subject, predicate: c.predicate, object: of.object};
      });
      if (restoreFacts.length) {
        resolved.push({tool: 'tell', cluster: cluster, args: {cluster: cluster, facts: restoreFacts, source_ref: sourceRef()}, meta: {}});
      }
    } else if (ch === 'proposed') {
      var pdef = fresh && fresh.predicateDef ? fresh.predicateDef(c.predicate) : null;
      var shouldReplaceCurrent = !!(originalRetractedKeys[k] || (originalAssertedKeys[k] && pdef && pdef.cardinality === 'single'));
      if (shouldReplaceCurrent) {
        (c.currentFacts || []).forEach(function (cf) {
          if (cf && cf.id && !keptUntellIds[cf.id] && isLiveFresh(cf.id)) {
            keptUntellIds[cf.id] = 1;
            resolved.push({tool: 'untell', cluster: cluster, args: {cluster: cluster, fact_id: cf.id, reason: '3-way conflict resolution: apply proposed value'}, meta: {}});
          }
        });
      }
    }
  });

  return resolved;
}

function conflictResolutionDialog(conflicts) {
  return new Promise(function (resolve) {
    var choices = {};
    var radiosByRow = [];
    conflicts.forEach(function (r, idx) {
      var fullKey = r.cluster + '\u0000' + conflictKey(r.subject, r.predicate);
      choices[fullKey] = r.defaultChoice || 'proposed';
      radiosByRow.push({fullKey: fullKey, inputs: {}});
    });

    function setAll(val) {
      radiosByRow.forEach(function (row) {
        choices[row.fullKey] = val;
        ['old', 'current', 'proposed'].forEach(function (k) {
          if (row.inputs[k]) row.inputs[k].checked = (k === val);
        });
      });
    }

    var tbody = h('tbody', null, conflicts.map(function (r, idx) {
      var rowRec = radiosByRow[idx];
      var radioName = 'cr-row-' + idx;
      function makeRadio(val, label) {
        var inp = h('input', {
          type: 'radio', name: radioName, value: val, checked: choices[rowRec.fullKey] === val,
          'class': 'cr-radio cr-radio-' + val,
          onchange: function () { if (inp.checked) choices[rowRec.fullKey] = val; }
        });
        rowRec.inputs[val] = inp;
        return h('label', {'class': 'cr-opt'}, inp, ' ', label);
      }
      return h('tr', {'class': 'cr-row', 'data-subject': r.subject, 'data-predicate': r.predicate},
        h('td', null, r.cluster + ' v' + r.from + '→v' + r.to),
        h('td', null, Cart.present ? Cart.present(r.subject, 'entity') : r.subject),
        h('td', null, r.predicate),
        h('td', {'class': 'cr-val cr-old'}, r.old),
        h('td', {'class': 'cr-val cr-cur'}, r.current),
        h('td', {'class': 'cr-val cr-prop'}, r.proposed),
        h('td', {'class': 'cr-choices'},
          makeRadio('old', 'Old'), ' ',
          makeRadio('current', 'Current'), ' ',
          makeRadio('proposed', 'Proposed')));
    }));

    var table = h('table', {'class': 'grid cr-table'},
      h('thead', null, h('tr', null, ['cluster', 'subject', 'predicate', 'old', 'current', 'proposed', 'keep'].map(function (t) { return h('th', null, t); }))),
      tbody);

    var cmpSel = d.select([['none', 'None'], ['changed', 'Changed'], ['all', 'All']], getComparePolicy(), {
      'aria-label': 'Compare policy', 'class': 'cr-compare-sel',
      onchange: function () { setComparePolicy(cmpSel.value); }
    });
    var actSel = d.select([['query', 'Query'], ['abort', 'Abort'], ['ignore', 'Ignore']], getDifferenceAction(), {
      'aria-label': 'Difference action', 'class': 'cr-diff-sel',
      onchange: function () { setDifferenceAction(actSel.value); }
    });

    function done(v) {
      if (dlg.parentNode) dlg.parentNode.removeChild(dlg);
      resolve(v);
    }

    var dlg = h('div', {'class': 'dialog av cr-dialog', role: 'dialog', 'aria-label': '3-Way End Edits Conflict Resolution'},
      h('div', {'class': 'av-group'}, 'End Edits: 3-Way Conflict Resolution'),
      h('div', {'class': 'av-intro'},
        h('p', null, 'Concurrent changes were detected since Begin Edits. Choose Old (base), Current (server), or Proposed (yours) for each field, then commit against the fresh cluster version.'),
        h('div', {'class': 'bar cr-policy-bar'},
          d.field('Compare', cmpSel),
          d.field('On difference', actSel),
          d.button('All Proposed', function () { setAll('proposed'); }),
          d.button('All Current', function () { setAll('current'); }),
          d.button('All Old', function () { setAll('old'); }))),
      table,
      h('div', {'class': 'av-end'},
        d.button('Abort', function () { done(null); }, {'class': 'act cr-abort'}), ' ',
        d.button('Commit Resolved', function () { done({choices: choices}); }, {'class': 'act primary cr-commit'})));

    dlg.addEventListener('keydown', function (ev) {
      if (ev.key === 'Escape') { ev.preventDefault(); done(null); }
    });
    document.body.appendChild(dlg);
    var commitBtn = dlg.querySelector('.cr-commit');
    if (commitBtn && commitBtn.focus) commitBtn.focus();
  });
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

function buildMutateBatch(cluster, ops, expectedVersion) {
  var untells = [], untellSeen = {};
  var entities = [], entityBySlug = {};
  var facts = [];
  var anchorKeys = [];
  var srcRef = null;
  var onConflict = null;
  var others = [];
  ops.forEach(function (o) {
    if (o.tool === 'untell') {
      if (!untellSeen[o.args.fact_id]) {
        untellSeen[o.args.fact_id] = 1;
        untells.push({fact_id: o.args.fact_id, reason: o.args.reason});
      }
      return;
    }
    if (o.tool === 'tell' || o.tool === 'mutate') {
      (o.args.untells || []).forEach(function (u) {
        if (u && u.fact_id && !untellSeen[u.fact_id]) {
          untellSeen[u.fact_id] = 1;
          untells.push({fact_id: u.fact_id, reason: u.reason});
        }
      });
      (o.args.entities || []).forEach(function (e) {
        if (!e || !e.slug) return;
        if (entityBySlug[e.slug]) Object.assign(entityBySlug[e.slug], e);
        else { entityBySlug[e.slug] = Object.assign({}, e); entities.push(entityBySlug[e.slug]); }
      });
      (o.args.facts || []).forEach(function (f) { facts.push(f); });
      (o.args.source_anchor_keys || []).forEach(function (k) { if (anchorKeys.indexOf(k) < 0) anchorKeys.push(k); });
      if (!srcRef && o.args.source_ref) srcRef = o.args.source_ref;
      if (o.args.on_conflict === 'reject' || (!onConflict && o.args.on_conflict)) onConflict = o.args.on_conflict;
      return;
    }
    others.push(o);
  });
  var hasMutate = untells.length > 0 || entities.length > 0 || facts.length > 0;
  var payload = null;
  if (hasMutate) {
    payload = {};
    if (expectedVersion !== undefined && expectedVersion !== null) payload.expected_version = expectedVersion;
    if (untells.length) payload.untells = untells;
    if (entities.length) payload.entities = entities;
    if (facts.length) payload.facts = facts;
    if (srcRef || facts.length) payload.source_ref = srcRef || sourceRef();
    if (anchorKeys.length) payload.source_anchor_keys = anchorKeys;
    if (onConflict) payload.on_conflict = onConflict;
  }
  return {payload: payload, others: others};
}

function flushCluster(cluster, ops, expectedVersion) {
  var batch = buildMutateBatch(cluster, ops, expectedVersion);
  var steps = [];
  if (batch.payload) {
    var allFacts = batch.payload.facts || [];
    if (allFacts.length <= 200) {
      steps.push(function () {
        return mutate(cluster, batch.payload, {queueable: false, label: 'End Edits: atomic mutate (' + cluster + ')'});
      });
    } else {
      var firstPayload = Object.assign({}, batch.payload, {facts: allFacts.slice(0, 200)});
      var restFacts = allFacts.slice(200);
      var lastVersion = expectedVersion;
      steps.push(function () {
        return mutate(cluster, firstPayload, {queueable: false, label: 'End Edits: atomic mutate (1)'}).then(function (r) {
          if (r && typeof r.cluster_version === 'number') lastVersion = r.cluster_version;
          return r;
        });
      });
      for (var i = 0; i < restFacts.length; i += 200) {
        (function (chunk) {
          steps.push(function () {
            var p = {facts: chunk, source_ref: batch.payload.source_ref};
            if (lastVersion !== undefined && lastVersion !== null) p.expected_version = lastVersion;
            if (batch.payload.source_anchor_keys) p.source_anchor_keys = batch.payload.source_anchor_keys;
            if (batch.payload.on_conflict) p.on_conflict = batch.payload.on_conflict;
            return mutate(cluster, p, {queueable: false, label: 'End Edits: mutate +' + chunk.length + ' fact(s)'}).then(function (r) {
              if (r && typeof r.cluster_version === 'number') lastVersion = r.cluster_version;
              return r;
            });
          });
        })(restFacts.slice(i, i + 200));
      }
    }
  }
  batch.others.forEach(function (o) { steps.push(function () { return send(o.tool, cluster, o.args, o.meta); }); });
  return steps.reduce(function (p, step) { return p.then(step); }, Promise.resolve());
}

function end(opts) {
  opts = opts || {};
  if (!queue) return Promise.resolve();
  var q = queue;
  if (!q.ops.length) { queue = null; notifyQueue(); return Promise.resolve(); }
  var clusters = [];
  q.ops.forEach(function (o) { if (clusters.indexOf(o.cluster) < 0) clusters.push(o.cluster); });
  var freshMap = new Map();
  var conflictsByCluster = new Map();
  var compare = opts.comparePolicy || getComparePolicy();
  var diffAction = opts.differenceAction || getDifferenceAction();
  var useFreshVersion = (compare === 'none');
  var resolutionChoices = null;

  return ensureAgent().then(function () {
    return Promise.all(clusters.map(function (c) { S.invalidate(c); return S.cluster(c).then(function (m) { return [c, m]; }); }));
  }).then(function (pairs) {
    var conflicts = [];
    pairs.forEach(function (p) {
      var c = p[0], fresh = p[1];
      freshMap.set(c, fresh);
      var base = q.base.get(c);
      if (compare !== 'none' && base && base.version !== fresh.version) {
        var cRows = conflictsFor(c, base, fresh, compare, q.ops.filter(function (o) { return o.cluster === c; }));
        if (cRows.length) {
          conflictsByCluster.set(c, cRows);
          cRows.forEach(function (r) { conflicts.push(r); });
        } else {
          // Cluster version bumped on disjoint fields; safe to commit against fresh version
          useFreshVersion = true;
        }
      }
    });
    if (!conflicts.length) return {go: true};
    if (diffAction === 'abort') {
      lastWrite('End Edits aborted: ' + conflicts.length + ' concurrent difference(s); queue kept', 'warn');
      toast('End Edits aborted', conflicts.length + ' concurrent difference(s) detected (On difference = Abort). Queue preserved.', 'warn');
      return {go: false, aborted: true, conflicts: conflicts};
    }
    if (diffAction === 'ignore') {
      useFreshVersion = true;
      resolutionChoices = {};
      conflicts.forEach(function (r) {
        resolutionChoices[r.cluster + '\u0000' + conflictKey(r.subject, r.predicate)] = r.touched ? 'proposed' : 'current';
      });
      return {go: true};
    }
    var chooser = opts.resolveDialog || conflictResolutionDialog;
    return chooser(conflicts).then(function (res) {
      if (!res) return {go: false, cancelled: true, conflicts: conflicts};
      useFreshVersion = true;
      resolutionChoices = res.choices || res;
      return {go: true};
    });
  }).then(function (outcome) {
    if (!outcome || !outcome.go) {
      if (!outcome || !outcome.aborted) lastWrite('End Edits paused: queue kept', 'warn');
      return outcome;
    }
    queue = null;
    notifyQueue();
    var sentOps = 0;
    return clusters.reduce(function (p, c) {
      return p.then(function () {
        var base = q.base.get(c);
        var fresh = freshMap.get(c);
        var cOps = q.ops.filter(function (o) { return o.cluster === c; });
        var cConflicts = conflictsByCluster.get(c) || [];
        if (resolutionChoices && cConflicts.length) {
          cOps = resolveConflictOps(c, cOps, cConflicts, resolutionChoices, base, fresh);
        }
        if (!cOps.length) return null;
        sentOps += cOps.length;
        var expected = useFreshVersion && fresh && typeof fresh.version === 'number'
          ? fresh.version
          : (base && typeof base.version === 'number' ? base.version : undefined);
        return flushCluster(c, cOps, expected);
      });
    }, Promise.resolve()).then(function () {
      lastWrite('End Edits: sent ' + sentOps + ' write(s)', 'ok');
    }, function (e) {
      queue = q;
      notifyQueue();
      if (isStaleVersionError(e)) {
        lastWrite('End Edits conflict (HTTP 409 stale-cluster-version): no changes committed; queue kept', 'bad');
        if (!e.reported) { toast('Version conflict (HTTP 409)', staleConflictMessage(e), 'bad', true); e.reported = true; }
      } else {
        lastWrite('End Edits failed; queue restored: ' + e.message, 'bad');
      }
      throw e;
    });
  });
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

function quickAssert(cluster, subject, predicate, opts) {
  opts = opts || {};
  var m = S.peek(cluster);
  var def = m && predicate ? m.predicateDef(predicate) : null;
  var kind = def ? def.value_kind : (opts.kind || 'literal');
  var dt = def && def.literal_datatype ? def.literal_datatype : null;
  var valueField = {
    name: 'value', label: 'Value', value: opts.value || '', required: true, accept: 'entity',
    hint: dt ? 'Expected ' + dt + ' literal.' : 'For an entity, click any entity presentation or type its qid or slug.'
  };
  if (kind === 'literal' && def && def.allowed_values && def.allowed_values.length) {
    valueField.type = 'select';
    valueField.options = def.allowed_values;
  } else if (kind === 'literal' && dt === 'boolean') {
    valueField.type = 'select';
    valueField.options = ['true', 'false'];
  }
  var fields = [
    {name: 'subject', label: 'Subject', value: subject, required: true, accept: 'entity'},
    {name: 'predicate', label: 'Predicate', value: predicate || '', required: true,
      hint: def ? def.cardinality + '-valued ' + def.value_kind + (dt ? ' (' + dt + ')' : '') + (def.description ? '; ' + def.description : '') : null},
    {name: 'kind', label: 'Value kind', type: 'select', value: kind, options: ['entity', 'literal']},
    valueField
  ];
  var catalog = m && m.layer === 'source-catalog';
  if (catalog) {
    fields.push({name: 'anchors', label: 'Source anchors', value: (anchorKeysFor(cluster, [{subject: subject}]) || []).join(', '),
      required: true, hint: 'Comma-separated anchor keys; catalog facts must cite at least one.'});
  }
  return form('Quick-Assert on ' + (m ? m.label(subject) : subject), fields, {
    ok: 'Tell',
    validate: function (v) {
      var pDef = m ? m.predicateDef(v.predicate.trim()) : null;
      var pDt = pDef && pDef.literal_datatype ? pDef.literal_datatype : undefined;
      try { objectFor(v.kind, v.value, v.kind === 'literal' ? pDt : undefined); } catch (e) { return e.message; }
      return null;
    }
  }).then(function (v) {
    if (!v) return null;
    var pSlug = v.predicate.trim();
    var pDef = m ? m.predicateDef(pSlug) : null;
    var pDt = pDef && pDef.literal_datatype ? pDef.literal_datatype : undefined;
    var fact = {subject: v.subject.trim(), predicate: pSlug, object: objectFor(v.kind, v.value, v.kind === 'literal' ? pDt : undefined)};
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
  mutate: mutate,
  unjustify: unjustify,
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
  isStaleVersionError: isStaleVersionError,
  buildMutateBatch: buildMutateBatch,
  conflictsFor: conflictsFor,
  resolveConflictOps: resolveConflictOps,
  conflictResolutionDialog: conflictResolutionDialog,
  queue: {
    begin: begin, end: end, abort: abort,
    isOpen: function () { return !!queue; },
    size: function () { return queue ? queue.ops.length : 0; },
    ops: function () { return queue ? queue.ops.slice() : []; },
    comparePolicy: getComparePolicy,
    setComparePolicy: setComparePolicy,
    differenceAction: getDifferenceAction,
    setDifferenceAction: setDifferenceAction,
    subscribe: function (fn) { queueListeners.push(fn); }
  },
  quickAssert: quickAssert,
  retractFact: retractFact,
  objectFor: objectFor,
  parseLiteral: parseLiteral,
  pendingFacts: pendingFacts,
  pendingRetractions: pendingRetractions
};
