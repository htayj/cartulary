'use strict';
Cart.lib = Cart.lib || {};
var L = Cart.lib.layout = Cart.lib.layout || {};

// Mirrors jtms-from-snapshot, relabel / relabel-well-founded and retract-node in src/jtms/jtms.lisp.

function uniq(xs) {
  var seen = {}, out = [];
  (xs || []).forEach(function (x) { if (!seen[x]) { seen[x] = 1; out.push(x); } });
  return out;
}

function setsEqual(a, b) {
  if (a.size !== b.size) return false;
  var eq = true;
  a.forEach(function (x) { if (!b.has(x)) eq = false; });
  return eq;
}

function isDisabledJust(j) {
  return !!(j && j.detail && j.detail.disabled === true);
}

function justSource(j, fact) {
  if (j && j.detail && typeof j.detail.source_ref === 'string' && j.detail.source_ref) return j.detail.source_ref;
  if (j && typeof j.source === 'string' && j.source) return j.source;
  if (j && j.support === 'source' && fact && fact.source_ref) return fact.source_ref;
  return null;
}

function justMnemonic(j, fact) {
  if (!j) return null;
  if (j.mnemonic) return j.mnemonic;
  if (j.detail && typeof j.detail.mnemonic === 'string' && j.detail.mnemonic) return j.detail.mnemonic;
  if (j.rule_name) return j.rule_name;
  var src = justSource(j, fact);
  if (src) return (j.support ? j.support + ':' : '') + src;
  return j.support || null;
}

function build(model, opts) {
  opts = opts || {};
  var nodes = new Map(), links = [];
  var hasOutAntecedents = false;
  function ensure(id) {
    var n = nodes.get(id);
    if (!n) nodes.set(id, n = {id: id, fact: null, links: [], cons: [], outCons: [], retracted: false});
    return n;
  }
  function addLink(consequent, antecedents, info) {
    info = info || {};
    var c = ensure(consequent);
    var outAntes = uniq(info.outAntecedents || []);
    if (outAntes.length) hasOutAntecedents = true;
    var link = {
      index: links.length, id: info.id || null, consequent: consequent,
      antecedents: uniq(antecedents), outAntecedents: outAntes,
      support: info.support || null, rule: info.rule || null, source: info.source || null,
      mnemonic: info.mnemonic || null, just: info.just || null, implicit: !!info.implicit,
      disabled: !!info.disabled, enabled: info.enabled !== false && !info.disabled
    };
    link.antecedents.forEach(function (a) { ensure(a).cons.push(link); });
    link.outAntecedents.forEach(function (oa) { ensure(oa).outCons.push(link); });
    c.links.push(link);
    links.push(link);
    return link;
  }
  model.facts.forEach(function (f) { ensure(f.id).fact = f; });
  model.justsByFact.forEach(function (js) {
    js.forEach(function (j) {
      var f = model.facts.get(j.fact_id) || null;
      var disabled = isDisabledJust(j);
      addLink(j.fact_id, j.antecedents || [], {
        id: j.id, support: j.support, rule: j.rule_name,
        source: justSource(j, f), mnemonic: justMnemonic(j, f),
        outAntecedents: j.out_antecedents || [],
        just: j, disabled: disabled, enabled: !disabled
      });
    });
  });
  nodes.forEach(function (n) {
    if (n.fact && !n.links.length) {
      var src = n.fact.source_ref || null;
      addLink(n.id, [], {support: 'source', source: src, mnemonic: src ? 'source:' + src : 'source', implicit: true});
    }
  });
  nodes.forEach(function (n) {
    if (n.id.indexOf('gate:') !== 0 || n.links.length) return;
    var gate = opts.gate ? opts.gate(n.id.slice(5)) : undefined;
    if (gate !== undefined) addLink(n.id, [], {support: 'gate', enabled: !!gate});
  });
  nodes.forEach(function (n) {
    var f = n.fact;
    if (f && f.status === 'retracted' && (!f.retraction_cause || f.retraction_cause === f.id)) n.retracted = true;
  });
  return {nodes: nodes, links: links, hasOutAntecedents: hasOutAntecedents};
}

function outsClear(link, blockedSet) {
  var outs = link.outAntecedents;
  if (!outs || !outs.length) return true;
  for (var i = 0; i < outs.length; i++) {
    if (blockedSet.has(outs[i])) return false;
  }
  return true;
}

function positiveClosure(net, extra, blockedSet, recordSupport) {
  var count = new Int32Array(net.links.length);
  var enabled = new Uint8Array(net.links.length);
  var stack = [];
  for (var i = 0; i < net.links.length; i++) {
    var l = net.links[i];
    var c = net.nodes.get(l.consequent);
    enabled[i] = l.enabled && !c.retracted && !extra.has(l.consequent) ? 1 : 0;
    count[i] = l.antecedents.length;
    if (enabled[i] && count[i] === 0 && outsClear(l, blockedSet)) stack.push(l);
  }
  var inSet = new Set(), support = recordSupport ? new Map() : null;
  while (stack.length) {
    var link = stack.pop();
    var id = link.consequent;
    if (inSet.has(id)) continue;
    inSet.add(id);
    if (recordSupport) support.set(id, link);
    var cons = net.nodes.get(id).cons;
    for (var j = 0; j < cons.length; j++) {
      var cl = cons[j];
      if (--count[cl.index] === 0 && enabled[cl.index] && outsClear(cl, blockedSet)) stack.push(cl);
    }
  }
  return {inSet: inSet, support: support};
}

function labelWellFounded(net, extra) {
  var definitelyIn = new Set();
  var possiblyIn = null;
  var finalSupport = new Map();
  var guard = Math.max(4, net.nodes.size + 4);
  for (var iter = 0; iter < guard; iter++) {
    possiblyIn = positiveClosure(net, extra, definitelyIn, false).inSet;
    var next = positiveClosure(net, extra, possiblyIn, true);
    if (setsEqual(definitelyIn, next.inSet)) {
      definitelyIn = next.inSet;
      finalSupport = next.support;
      break;
    }
    definitelyIn = next.inSet;
    finalSupport = next.support;
  }
  var unknownSet = new Set();
  var labels = new Map();
  net.nodes.forEach(function (_n, id) {
    if (definitelyIn.has(id)) {
      labels.set(id, 'in');
    } else if (possiblyIn && possiblyIn.has(id)) {
      unknownSet.add(id);
      labels.set(id, 'unknown');
      finalSupport.delete(id);
    } else {
      labels.set(id, 'out');
      finalSupport.delete(id);
    }
  });
  return {in: definitelyIn, unknown: unknownSet, labels: labels, support: finalSupport, extra: extra};
}

function label(net, extra) {
  extra = extra || new Set();
  if (net.hasOutAntecedents) return labelWellFounded(net, extra);
  var res = positiveClosure(net, extra, new Set(), true);
  var labels = new Map();
  net.nodes.forEach(function (_n, id) {
    labels.set(id, res.inSet.has(id) ? 'in' : 'out');
  });
  return {in: res.inSet, unknown: new Set(), labels: labels, support: res.support, extra: extra};
}

function isFact(net, id) { var n = net.nodes.get(id); return !!(n && n.fact); }

function supportClosure(lab, ids, limit) {
  var nodesOut = new Set(), linksOut = new Set(), queue = ids.slice();
  limit = limit || 400;
  while (queue.length && nodesOut.size < limit) {
    var id = queue.shift();
    if (nodesOut.has(id)) continue;
    nodesOut.add(id);
    var l = lab.support.get(id);
    if (!l) continue;
    linksOut.add(l);
    l.antecedents.forEach(function (a) { if (!nodesOut.has(a)) queue.push(a); });
  }
  return {nodes: nodesOut, links: linksOut};
}

function simulate(net, retractIds, baseline) {
  var direct = uniq(retractIds).filter(function (id) { return net.nodes.has(id); });
  var directSet = new Set(direct);
  var base = baseline || label(net);
  var after = direct.length ? label(net, directSet) : base;
  var cascaded = [], reactivated = [], becameUnknown = [], survivors = [], lost = new Map();
  net.nodes.forEach(function (n, id) {
    if (!n.fact || directSet.has(id)) return;
    if (base.in.has(id) && !after.in.has(id)) cascaded.push(id);
    else if (!base.in.has(id) && after.in.has(id)) reactivated.push(id);
    if (after.unknown && after.unknown.has(id) && !(base.unknown && base.unknown.has(id))) becameUnknown.push(id);
  });
  var outSet = new Set(direct.concat(cascaded));
  var inNowSet = new Set(reactivated);
  net.nodes.forEach(function (n, id) {
    if (!n.fact || directSet.has(id) || !base.in.has(id) || !after.in.has(id)) return;
    var dead = n.links.filter(function (l) {
      return l.antecedents.some(function (a) { return outSet.has(a); }) ||
        (l.outAntecedents || []).some(function (oa) { return inNowSet.has(oa) || (after.unknown && after.unknown.has(oa)); });
    });
    if (dead.length) { survivors.push(id); lost.set(id, dead); }
  });
  cascaded.sort(); reactivated.sort(); becameUnknown.sort(); survivors.sort();
  var cascadedSet = new Set(cascaded), reactivatedSet = new Set(reactivated), survivorSet = new Set(survivors);
  var backup = supportClosure(after, survivors.concat(reactivated), 600);
  return {
    direct: direct, cascaded: cascaded, reactivated: reactivated, becameUnknown: becameUnknown,
    survivors: survivors, base: base, after: after, lost: lost,
    backupNodes: backup.nodes, backupLinks: backup.links,
    state: function (id) {
      if (directSet.has(id)) return 'retracted';
      if (cascadedSet.has(id)) return 'cascaded';
      if (reactivatedSet.has(id)) return 'reactivated';
      if (survivorSet.has(id)) return 'survives';
      if (!net.nodes.has(id)) return 'unknown';
      if (after.in.has(id)) return 'in';
      if (after.unknown && after.unknown.has(id)) return 'unknown';
      return 'out';
    }
  };
}

function upstream(net, id, depth, limit) {
  var nodesOut = new Map(), linksOut = new Set(), frontier = [id];
  limit = limit || 300;
  nodesOut.set(id, 0);
  for (var d = 0; d < depth && frontier.length; d++) {
    var next = [];
    frontier.forEach(function (fid) {
      var n = net.nodes.get(fid);
      if (!n) return;
      n.links.forEach(function (l) {
        if (nodesOut.size >= limit) return;
        linksOut.add(l);
        l.antecedents.forEach(function (a) {
          if (!nodesOut.has(a) && nodesOut.size < limit) { nodesOut.set(a, d + 1); next.push(a); }
        });
        (l.outAntecedents || []).forEach(function (oa) {
          if (!nodesOut.has(oa) && nodesOut.size < limit) { nodesOut.set(oa, d + 1); next.push(oa); }
        });
      });
    });
    frontier = next;
  }
  return {nodes: nodesOut, links: linksOut, truncated: nodesOut.size >= limit};
}

function downstream(net, id, depth, limit) {
  var nodesOut = new Map(), linksOut = new Set(), frontier = [id];
  limit = limit || 300;
  nodesOut.set(id, 0);
  for (var d = 0; d < depth && frontier.length; d++) {
    var next = [];
    frontier.forEach(function (fid) {
      var n = net.nodes.get(fid);
      if (!n) return;
      n.cons.forEach(function (l) {
        if (nodesOut.size >= limit) return;
        linksOut.add(l);
        if (!nodesOut.has(l.consequent)) { nodesOut.set(l.consequent, d + 1); next.push(l.consequent); }
      });
      (n.outCons || []).forEach(function (l) {
        if (nodesOut.size >= limit) return;
        linksOut.add(l);
        if (!nodesOut.has(l.consequent)) { nodesOut.set(l.consequent, d + 1); next.push(l.consequent); }
      });
    });
    frontier = next;
  }
  return {nodes: nodesOut, links: linksOut, truncated: nodesOut.size >= limit};
}

function whyTree(net, lab, id, depth, seen) {
  seen = seen || new Set();
  var n = net.nodes.get(id);
  var shared = seen.has(id);
  seen.add(id);
  var link = lab.support.get(id) || (n ? n.links.filter(function (l) { return l.enabled; })[0] || n.links[0] : null) || null;
  var lbl = lab.labels ? (lab.labels.get(id) || 'out') : (lab.in.has(id) ? 'in' : 'out');
  return {
    id: id, fact: n ? n.fact : null, in: lab.in.has(id), label: lbl, link: link, shared: shared,
    alternatives: n ? n.links.length : 0,
    children: !shared && link && depth > 0 ? link.antecedents.map(function (a) { return whyTree(net, lab, a, depth - 1, seen); }) : [],
    outChildren: !shared && link && depth > 0 ? (link.outAntecedents || []).map(function (oa) { return whyTree(net, lab, oa, depth - 1, seen); }) : []
  };
}

function statusLabel(f) {
  if (!f) return 'OUT';
  switch (f.status) {
    case 'active': case 'human-verified': return 'IN';
    case 'disputed': return 'DISPUTED';
    case 'blocked': return 'BLOCKED';
    default: return 'OUT';
  }
}

function sameSet(a, b) {
  var A = new Set(a), B = new Set(b);
  var missing = [], extra = [];
  A.forEach(function (x) { if (!B.has(x)) missing.push(x); });
  B.forEach(function (x) { if (!A.has(x)) extra.push(x); });
  return {equal: !missing.length && !extra.length, missing: missing.sort(), extra: extra.sort()};
}

L.jtms = {
  build: build, label: label, simulate: simulate, upstream: upstream, downstream: downstream,
  whyTree: whyTree, supportClosure: supportClosure, statusLabel: statusLabel, compare: sameSet, isFact: isFact,
  isDisabledJust: isDisabledJust, justMnemonic: justMnemonic
};
