'use strict';
var d = Cart.dom, h = d.h, S = Cart.store, U = Cart.ui, C = Cart.cmd;

var queue = null;
var queueListeners = [];

function notifyQueue() {
  queueListeners.slice().forEach(function (fn) { try { fn(queue); } catch (e) { setTimeout(function () { throw e; }); } });
}

C._setQueueEnqueue(function (toolName, cluster, args, meta) {
  if (!queue) return false;
  var base = S.peek(cluster);
  if (!queue.base.has(cluster)) queue.base.set(cluster, base);
  queue.ops.push({tool: toolName, cluster: cluster, args: args, meta: meta});
  notifyQueue();
  return true;
});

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
  (conflicts || []).forEach(function (c) {
    var k = conflictKey(c.subject, c.predicate);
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
        resolved.push({tool: 'tell', cluster: cluster, args: {cluster: cluster, facts: restoreFacts, source_ref: U.sourceRef()}, meta: {}});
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
    conflicts.forEach(function (r) {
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
  C._lastWrite('Begin Edits: writes are queued', 'warn');
  notifyQueue();
}

function abort() {
  if (!queue) return;
  var n = queue.ops.length;
  queue = null;
  C._lastWrite('Abort Edits: dropped ' + n + ' queued write(s)', 'warn');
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
    if (srcRef || facts.length) payload.source_ref = srcRef || U.sourceRef();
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
        return C.mutate(cluster, batch.payload, {queueable: false, label: 'End Edits: atomic mutate (' + cluster + ')'});
      });
    } else {
      var firstPayload = Object.assign({}, batch.payload, {facts: allFacts.slice(0, 200)});
      var restFacts = allFacts.slice(200);
      var lastVersion = expectedVersion;
      steps.push(function () {
        return C.mutate(cluster, firstPayload, {queueable: false, label: 'End Edits: atomic mutate (1)'}).then(function (r) {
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
            return C.mutate(cluster, p, {queueable: false, label: 'End Edits: mutate +' + chunk.length + ' fact(s)'}).then(function (r) {
              if (r && typeof r.cluster_version === 'number') lastVersion = r.cluster_version;
              return r;
            });
          });
        })(restFacts.slice(i, i + 200));
      }
    }
  }
  batch.others.forEach(function (o) { steps.push(function () { return C._send(o.tool, cluster, o.args, o.meta); }); });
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

  return U.ensureAgent().then(function () {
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
          useFreshVersion = true;
        }
      }
    });
    if (!conflicts.length) return {go: true};
    if (diffAction === 'abort') {
      C._lastWrite('End Edits aborted: ' + conflicts.length + ' concurrent difference(s); queue kept', 'warn');
      Cart.toast('End Edits aborted', conflicts.length + ' concurrent difference(s) detected (On difference = Abort). Queue preserved.', 'warn');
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
      if (!outcome || !outcome.aborted) C._lastWrite('End Edits paused: queue kept', 'warn');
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
      C._lastWrite('End Edits: sent ' + sentOps + ' write(s)', 'ok');
    }, function (e) {
      queue = q;
      notifyQueue();
      if (C.isStaleVersionError(e)) {
        C._lastWrite('End Edits conflict (HTTP 409 stale-cluster-version): no changes committed; queue kept', 'bad');
        if (!e.reported) { Cart.toast('Version conflict (HTTP 409)', C._staleConflictMessage(e), 'bad', true); e.reported = true; }
      } else {
        C._lastWrite('End Edits failed; queue restored: ' + e.message, 'bad');
      }
      throw e;
    });
  });
}

C.buildMutateBatch = buildMutateBatch;
C.conflictsFor = conflictsFor;
C.resolveConflictOps = resolveConflictOps;
C.conflictResolutionDialog = conflictResolutionDialog;
C.pendingFacts = pendingFacts;
C.pendingRetractions = pendingRetractions;
C.queue = {
  begin: begin, end: end, abort: abort,
  isOpen: function () { return !!queue; },
  size: function () { return queue ? queue.ops.length : 0; },
  ops: function () { return queue ? queue.ops.slice() : []; },
  comparePolicy: getComparePolicy,
  setComparePolicy: setComparePolicy,
  differenceAction: getDifferenceAction,
  setDifferenceAction: setDifferenceAction,
  subscribe: function (fn) {
    queueListeners.push(fn);
    return function () { queueListeners = queueListeners.filter(function (x) { return x !== fn; }); };
  }
};
