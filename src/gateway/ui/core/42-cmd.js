'use strict';
var d = Cart.dom, A = Cart.api, S = Cart.store, U = Cart.ui;

var queueEnqueue = null;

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
  return U.ensureAgent().then(function () { return modeOf(cluster, meta.mode); }).then(function (mode) {
    return A.tool(toolName, mode, args);
  }).then(function (r) {
    S.invalidate(cluster);
    lastWrite(toolName + ' ok' + (r && r.cluster_version !== undefined ? ' → v' + r.cluster_version : ''), 'ok');
    if (!meta.quiet) Cart.toast(meta.label || toolName, U.envelope(r, cluster), U.envelopeHasNews(r) ? 'warn' : 'ok', U.envelopeHasNews(r));
    return r;
  }, function (e) {
    if (isStaleVersionError(e)) {
      var msg = staleConflictMessage(e, cluster);
      lastWrite(toolName + ' conflict (409): ' + msg, 'bad');
      if (!meta.quiet) { Cart.toast('Version conflict (HTTP 409)', msg, 'bad', true); e.reported = true; }
    } else {
      lastWrite(toolName + ' failed: ' + e.message, 'bad');
      if (!meta.quiet) { Cart.toast(toolName + ' failed', d.fail(e), 'bad'); e.reported = true; }
    }
    throw e;
  });
}

function write(toolName, cluster, args, meta) {
  meta = meta || {};
  if (queueEnqueue && meta.queueable !== false) {
    var queued = queueEnqueue(toolName, cluster, args, meta);
    if (queued) return Promise.resolve({queued: true});
  }
  return send(toolName, cluster, args, meta);
}

function anchorKeysFor(cluster, facts) {
  var m = S.peek(cluster);
  if (!m || m.layer !== 'source-catalog') return undefined;
  var keys = m.anchorKeysFor(facts.map(function (f) { return f.subject; }));
  return keys.length ? keys : undefined;
}

function tell(cluster, facts, opts) {
  opts = opts || {};
  if (opts.source_anchor_keys === undefined) opts = Object.assign({}, opts, {source_anchor_keys: anchorKeysFor(cluster, facts)});
  var args = {cluster: cluster, facts: facts, source_ref: opts.source_ref || U.sourceRef(opts.view)};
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
  var srcRef = payload.source_ref || opts.source_ref || (facts.length ? U.sourceRef(opts.view) : undefined);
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
  return U.form('Quick-Assert on ' + (m ? m.label(subject) : subject), fields, {
    ok: 'Tell',
    validate: function (v) {
      var pDef = m ? m.predicateDef(v.predicate.trim()) : null;
      var pDt = pDef && pDef.literal_datatype ? pDef.literal_datatype : undefined;
      try { U.objectFor(v.kind, v.value, v.kind === 'literal' ? pDt : undefined); } catch (e) { return e.message; }
      return null;
    }
  }).then(function (v) {
    if (!v) return null;
    var pSlug = v.predicate.trim();
    var pDef = m ? m.predicateDef(pSlug) : null;
    var pDt = pDef && pDef.literal_datatype ? pDef.literal_datatype : undefined;
    var fact = {subject: v.subject.trim(), predicate: pSlug, object: U.objectFor(v.kind, v.value, v.kind === 'literal' ? pDt : undefined)};
    var keys = catalog ? v.anchors.split(',').map(function (k) { return k.trim(); }).filter(Boolean) : undefined;
    return tell(cluster, [fact], {view: opts.view, label: 'tell ' + fact.predicate, source_anchor_keys: keys});
  });
}

function retractFact(cluster, fact, opts) {
  opts = opts || {};
  var m = S.peek(cluster);
  return U.form('Retract fact ' + d.shortId(fact.id), [
    {name: 'reason', label: 'Reason', type: 'textarea', required: true, value: opts.reason || ''}
  ], {intro: m ? Cart.presentation.describe(fact, 'fact') : fact.id, ok: 'Untell'}).then(function (v) {
    if (!v) return null;
    return untell(cluster, fact.id, v.reason.trim());
  });
}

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
  sourceRef: U.sourceRef,
  envelope: U.envelope,
  isStaleVersionError: isStaleVersionError,
  quickAssert: quickAssert,
  retractFact: retractFact,
  objectFor: U.objectFor,
  parseLiteral: U.parseLiteral,
  pendingFacts: function () { return []; },
  pendingRetractions: function () { return new Set(); },
  _send: send,
  _lastWrite: lastWrite,
  _staleConflictMessage: staleConflictMessage,
  _setQueueEnqueue: function (fn) { queueEnqueue = fn; }
};
