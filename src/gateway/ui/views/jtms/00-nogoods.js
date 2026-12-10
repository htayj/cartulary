'use strict';
var d = Cart.dom, h = d.h, P = Cart.present, S = Cart.store, L = Cart.lib.layout, J = L.jtms;

function isLinkDisabled(l) {
  return !!(l && (l.disabled || (l.just && J.isDisabledJust && J.isDisabledJust(l.just))));
}

function linkMnemonic(l) {
  if (!l) return 'no justification';
  if (l.mnemonic) return l.mnemonic;
  if (l.rule) return l.rule;
  if (l.source) return (l.support ? l.support + ':' : '') + l.source;
  return l.support || 'justification';
}

function linkText(l) {
  if (!l) return 'no justification';
  var mn = linkMnemonic(l);
  if (l.implicit) return mn || 'source premise';
  if (!l.antecedents.length && !(l.outAntecedents && l.outAntecedents.length)) return mn + (mn === l.support ? ' premise' : '');
  return mn;
}

function shortText(s, n) { s = String(s); return s.length > n ? s.slice(0, n - 1) + '…' : s; }

function extractNogoodsFromFindings(m) {
  var out = [];
  var seen = {};
  (m.findings || []).forEach(function (f) {
    var det = f && f.detail;
    if (!det) return;
    var culprits = Array.isArray(det.culprit_fact_ids) ? det.culprit_fact_ids : [];
    var conflicts = Array.isArray(det.fact_ids) ? det.fact_ids
      : (Array.isArray(det.conflicting_fact_ids) ? det.conflicting_fact_ids : []);
    if (!culprits.length && !det.nogood_summary) return;
    var key = (f.kind || '') + '|' + culprits.slice().sort().join(',') + '|' + conflicts.slice().sort().join(',');
    if (seen[key]) return;
    seen[key] = 1;
    out.push({
      kind: f.kind || 'contradiction',
      mnemonic: det.mnemonic || f.kind || 'nogood',
      subjects: f.subjects || [],
      predicate: det.predicate || null,
      conflicting_fact_ids: conflicts.slice(),
      culprit_fact_ids: culprits.slice(),
      nogood_summary: det.nogood_summary || ('Nogood (' + (f.kind || 'conflict') + ')')
    });
  });
  return out;
}

function buildNogoodIndex(m, explainNogoodsByFact, conflicting) {
  var combined = extractNogoodsFromFindings(m);
  var seen = {};
  combined.forEach(function (ng) {
    var k = (ng.mnemonic || ng.kind || '') + '|' + (ng.culprit_fact_ids || []).slice().sort().join(',');
    seen[k] = 1;
  });
  explainNogoodsByFact.forEach(function (list) {
    (list || []).forEach(function (ng) {
      var k = (ng.mnemonic || ng.kind || '') + '|' + (ng.culprit_fact_ids || []).slice().sort().join(',');
      if (!seen[k]) { seen[k] = 1; combined.push(ng); }
    });
  });
  var culpritSet = new Set();
  var nogoodsByFact = new Map();
  function note(fid, ng) {
    if (!fid) return;
    var list = nogoodsByFact.get(fid);
    if (!list) nogoodsByFact.set(fid, list = []);
    if (list.indexOf(ng) < 0) list.push(ng);
  }
  combined.forEach(function (ng) {
    (ng.culprit_fact_ids || []).forEach(function (cid) { culpritSet.add(cid); note(cid, ng); });
    (ng.conflicting_fact_ids || []).forEach(function (fid) { note(fid, ng); });
    (ng.subjects || []).forEach(function (sq) {
      (m.factsAbout(sq, ng.predicate || undefined) || []).forEach(function (sf) {
        if (conflicting && conflicting.has(sf.id)) note(sf.id, ng);
      });
    });
  });
  return {nogoods: combined, culpritSet: culpritSet, nogoodsByFact: nogoodsByFact};
}

function retractCulprit(ctx, m, cid, ng) {
  if (!cid) return Promise.resolve(null);
  var reason = 'Retract nogood culprit (' + (ng && (ng.mnemonic || ng.kind) ? (ng.mnemonic || ng.kind) : 'contradiction') + ')';
  var opts = {label: 'retract culprit ' + d.shortId(cid)};
  if (m && typeof m.version === 'number') opts.expected_version = m.version;
  return Cart.cmd.untell(ctx.cluster, cid, reason, opts);
}

function renderNogoodsPanel(nogoodsEl, state, onRetract) {
  var relevant = (state.rootId && state.nogoodsByFact.get(state.rootId)) || [];
  var showList = relevant.length ? relevant : (state.nogoods.length ? state.nogoods : []);
  if (!showList.length) { d.clear(nogoodsEl); nogoodsEl.hidden = true; return; }
  nogoodsEl.hidden = false;
  var heading = relevant.length
    ? 'Contradiction / Nogood Analysis (' + relevant.length + ' implicating this fact)'
    : 'Cluster Contradictions / Nogoods (' + showList.length + ')';
  var cards = showList.map(function (ng) {
    var culprits = ng.culprit_fact_ids || [];
    var culpritNodes = culprits.map(function (cid) {
      var cf = state.m.facts.get(cid);
      var liveCulprit = cf && S.isLive(cf);
      return h('div', {'class': 'jnogood-culprit', 'data-culprit-id': cid},
        h('span', {'class': 'jpill jculprit-pill'}, 'culprit'), ' ',
        cf ? P(cf, 'fact', {label: shortText(Cart.presentation.describe(cf, 'fact'), 64), title: cid}) : h('code', null, cid), ' ',
        liveCulprit ? d.button('Retract culprit', function () { onRetract(cid, ng); },
          {'class': 'act jbtn-retract-culprit', 'data-culprit-id': cid,
            title: 'Retract this culprit premise to resolve the contradiction'}) : h('span', {'class': 'mut'}, '(already retracted)'));
    });
    return h('div', {'class': 'jnogood-item'},
      h('div', {'class': 'jnogood-head'},
        h('span', {'class': 'jpill s-retracted'}, ng.kind || 'nogood'), ' ',
        h('span', {'class': 'jmnemonic'}, ng.mnemonic || 'nogood'), ' ',
        ng.nogood_summary ? h('span', {'class': 'mut'}, ng.nogood_summary) : null),
      culpritNodes.length ? h('div', {'class': 'jnogood-culprits'}, culpritNodes) : null);
  });
  d.replace(nogoodsEl, h('div', {'class': 'isec-h'}, heading), cards);
}

function factList(m, factEls, ids, cls, limit) {
  if (!ids.length) return h('span', {'class': 'mut'}, 'none');
  return d.more(ids, limit || 12, function (id) {
    var f = m.facts.get(id);
    return h('li', {'class': cls}, f ? P(f, 'fact', {label: shortText(Cart.presentation.describe(f, 'fact'), 64), title: id}) : id,
      f && factEls.has(id) ? null : h('span', {'class': 'mut'}, ' (not drawn)'));
  }, h('ul', {'class': 'plain jfacts'}));
}

function renderWhatIfPanel(whatIf, state, actions) {
  var sim = state.sim;
  if (!sim) {
    d.replace(whatIf, h('p', {'class': 'mut'}, 'What if? Click an IN fact in the graph to retract it hypothetically. ',
      'The client computes the well-founded 3-valued fixpoint (including non-monotonic re-activation when OUT-antecedent exceptions retract).'));
    return;
  }
  var unaffected = 0;
  state.base.in.forEach(function (id) { if (J.isFact(state.net, id) && sim.state(id) === 'in') unaffected++; });
  var queueOpen = Cart.cmd.queue.isOpen();
  var reactivated = sim.reactivated || [];
  var cols = [
    h('div', null, h('div', {'class': 'isec-h'}, 'Directly retracted'), factList(state.m, state.factEls, sim.direct, 'retracted')),
    h('div', null, h('div', {'class': 'isec-h'}, 'Cascaded OUT'), factList(state.m, state.factEls, sim.cascaded, 'cascaded')),
    h('div', null, h('div', {'class': 'isec-h'}, 'Still IN via a backup path'), factList(state.m, state.factEls, sim.survivors, 'survives'))
  ];
  if (reactivated.length) {
    cols.push(h('div', null, h('div', {'class': 'isec-h'}, 'Re-activated IN (¬ exception cleared)'), factList(state.m, state.factEls, reactivated, 'reactivated')));
  }
  d.replace(whatIf,
    h('div', {'class': 'jsum'},
      h('span', {'class': 'jpill s-retracted'}, 'Directly retracted ' + sim.direct.length), ' ',
      h('span', {'class': 'jpill s-cascaded'}, 'Cascaded OUT ' + sim.cascaded.length), ' ',
      reactivated.length ? [h('span', {'class': 'jpill s-reactivated'}, 'Re-activated IN ' + reactivated.length), ' '] : null,
      h('span', {'class': 'jpill s-survives'}, 'Survives via alternate support ' + sim.survivors.length), ' ',
      h('span', {'class': 'jpill s-in'}, 'Unaffected IN ' + unaffected)),
    h('div', {'class': 'jcols' + (reactivated.length ? ' cols-4' : '')}, cols),
    h('div', {'class': 'bar'},
      d.button(queueOpen ? 'Queue retraction…' : 'Apply retraction…', actions.applyRetraction, {'class': 'act primary',
        title: queueOpen ? 'Edit Mode is on: untells are queued until End Edits' : 'untell each fact and compare the server cascade with this prediction'}),
      d.button('Clear what-if', actions.clearWhatIf)));
}

function renderBannerPanel(bannerEl, banners, cluster, onDismiss) {
  var b = banners.get(cluster);
  if (!b) { d.clear(bannerEl); return; }
  d.replace(bannerEl, h('div', {'class': 'jbanner-box ' + b.kind, role: 'status'},
    h('strong', null, b.title), ' ', b.text,
    b.missing && b.missing.length ? h('div', null, 'Predicted but not cascaded by the server: ', b.missing.map(function (id, i) { return [i ? ', ' : '', h('code', null, d.shortId(id))]; })) : null,
    b.extra && b.extra.length ? h('div', null, 'Cascaded by the server but not predicted: ', b.extra.map(function (id, i) { return [i ? ', ' : '', h('code', null, d.shortId(id))]; })) : null,
    ' ', d.button('Dismiss', onDismiss)));
}

function applyWhatIfRetraction(sim, cluster, banners, callbacks) {
  if (!sim || !sim.direct.length) return;
  var ids = sim.direct.slice();
  var predicted = sim.direct.concat(sim.cascaded);
  Cart.ui.form('Retract ' + ids.length + ' fact(s)', [
    {name: 'reason', label: 'Reason', type: 'textarea', required: true}
  ], {intro: 'Predicted: ' + sim.cascaded.length + ' cascade OUT, ' + (sim.reactivated || []).length + ' re-activated IN, ' + sim.survivors.length + ' survive via alternate support.', ok: 'Untell'}).then(function (v) {
    if (!v) return null;
    var reason = v.reason.trim();
    if (Cart.cmd.queue.isOpen()) {
      return ids.reduce(function (p, id) { return p.then(function () { return Cart.cmd.untell(cluster, id, reason); }); }, Promise.resolve()).then(function () {
        banners.set(cluster, {kind: 'warn', title: 'Queued ' + ids.length + ' untell(s).', text: 'The server computes the cascade at End Edits; the prediction was ' + sim.cascaded.length + ' fact(s).'});
        callbacks.onQueued();
      });
    }
    var gone = new Set(), retracted = [];
    return ids.reduce(function (p, id) {
      return p.then(function () {
        if (gone.has(id)) return null;
        return Cart.cmd.untell(cluster, id, reason).then(function (r) {
          retracted.push(r.retracted || id);
          gone.add(r.retracted || id);
          (r.cascaded || []).forEach(function (c) { gone.add(c); });
        });
      });
    }, Promise.resolve()).then(function () {
      var cmp = J.compare(predicted, Array.from(gone));
      banners.set(cluster, cmp.equal
        ? {kind: 'ok', title: 'Server cascade matches the prediction.', text: retracted.length + ' untold, ' + (gone.size - retracted.length) + ' cascaded.'}
        : {kind: 'bad', title: 'Server cascade differs from the client prediction.', text: 'The client simulation drifted from the engine.',
          missing: cmp.missing, extra: cmp.extra});
      callbacks.onApplied();
    }, function (e) {
      banners.set(cluster, {kind: 'bad', title: 'Retraction stopped.', text: (e && e.message ? e.message : String(e)) + ' (' + retracted.length + ' of ' + ids.length + ' untold).'});
      callbacks.onStopped();
    });
  }).catch(function (e) { Cart.toast('Retraction failed', d.fail(e), 'bad'); });
}

L.jtmsPanels = {
  isLinkDisabled: isLinkDisabled,
  linkMnemonic: linkMnemonic,
  linkText: linkText,
  shortText: shortText,
  extractNogoodsFromFindings: extractNogoodsFromFindings,
  buildNogoodIndex: buildNogoodIndex,
  retractCulprit: retractCulprit,
  renderNogoodsPanel: renderNogoodsPanel,
  renderWhatIfPanel: renderWhatIfPanel,
  renderBannerPanel: renderBannerPanel,
  applyWhatIfRetraction: applyWhatIfRetraction
};
