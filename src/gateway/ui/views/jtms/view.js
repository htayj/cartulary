'use strict';
var d = Cart.dom, h = d.h, P = Cart.present, S = Cart.store, L = Cart.lib.layout, J = Cart.lib.layout.jtms;

var VIEW = 'jtms';
var GRAPH_LIMIT = 260;
var LIST_PAGE = 60;
var FILTERS = [['all', 'all facts'], ['in', 'IN'], ['out', 'OUT'], ['derived', 'derived'], ['conflicting', 'conflicting'], ['justified', 'with justifications']];
var live = {instance: null};
var banners = new Map();
var markerSeq = 0;

function gateFor(m) {
  return function (rev) {
    if (m.layer !== 'app-design' || (m.cluster.imports || []).indexOf(rev) < 0) return undefined;
    var im = m.imports.get(rev);
    var info = im ? im.info : (Cart.state.clusters || []).filter(function (c) { return c.id === rev; })[0];
    if (!info || info.layer_kind !== 'synthesis') return undefined;
    return info.gate_status === 'ready';
  };
}

function isDerived(net, id) {
  var n = net.nodes.get(id);
  return !!n && n.links.some(function (l) { return l.support === 'rule' || l.support === 'derivation'; });
}

function hasJusts(net, id) {
  var n = net.nodes.get(id);
  return !!n && n.links.some(function (l) { return !l.implicit; });
}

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
  if (!l.antecedents.length) return mn + (mn === l.support ? ' premise' : '');
  return mn;
}

function shortText(s, n) { s = String(s); return s.length > n ? s.slice(0, n - 1) + '…' : s; }

function mountJtms(el, ctx) {
  var m = ctx.model;
  var net = null, base = null, conflicting = null, textIndex = null;
  var rootId = null;
  var upDepth = Number(d.store('cart.jtms.up')) || 2, downDepth = d.store('cart.jtms.down') === null ? 1 : Number(d.store('cart.jtms.down'));
  var filter = d.store('cart.jtms.filter') || 'all';
  var toggled = [];
  var sim = null;
  var R = null, job = null, needFit = true;
  var factEls = new Map(), justEls = new Map(), edgeEls = [];
  var mid = 'j-arrow-' + (++markerSeq);

  function prepare() {
    net = J.build(m, {gate: gateFor(m)});
    base = J.label(net);
    conflicting = new Set();
    m.facts.forEach(function (f) { if (f.status === 'disputed') conflicting.add(f.id); });
    m.entities.forEach(function (e) {
      m.disputesOf(e.qid).forEach(function (dp) { dp.facts.forEach(function (f) { conflicting.add(f.id); }); });
    });
    textIndex = new Map();
    m.facts.forEach(function (f, id) { textIndex.set(id, (Cart.presentation.describe(f, 'fact') + ' ' + id + ' ' + f.subject).toLowerCase()); });
    toggled = toggled.filter(function (id) { return base.in.has(id); });
    sim = toggled.length ? J.simulate(net, toggled, base) : null;
  }

  var search = h('input', {type: 'search', size: 22, placeholder: 'search facts…', 'aria-label': 'Search facts'});
  var filterSel = d.select(FILTERS, filter, {'aria-label': 'Fact filter', onchange: function (ev) {
    filter = ev.target.value; d.store('cart.jtms.filter', filter); renderList();
  }});
  var listCount = h('div', {'class': 'mut jcount'});
  var listEl = h('div', {'class': 'jlist', role: 'list'});
  var head = h('div', {'class': 'jhead'});
  var why = h('div', {'class': 'jwhy'});
  var justsEl = h('div', {'class': 'jjusts'});
  var status = h('span', {'class': 'mut jstatus', 'aria-live': 'polite'});
  var upOut = h('output', null, String(upDepth)), downOut = h('output', null, String(downDepth));
  var upRange = h('input', {type: 'range', min: 1, max: 6, value: upDepth, 'aria-label': 'Why depth', oninput: function () {
    upDepth = Number(upRange.value); d.replace(upOut, String(upDepth)); d.store('cart.jtms.up', String(upDepth)); relayoutSoon();
  }});
  var downRange = h('input', {type: 'range', min: 0, max: 4, value: downDepth, 'aria-label': 'Consequent depth', oninput: function () {
    downDepth = Number(downRange.value); d.replace(downOut, String(downDepth)); d.store('cart.jtms.down', String(downDepth)); relayoutSoon();
  }});
  var whatIf = h('div', {'class': 'jwhatif', 'aria-live': 'polite'});
  var bannerEl = h('div', {'class': 'jbanner'});
  var empty = h('div', {'class': 'jempty mut', hidden: true});

  var svg = d.svg('svg', {'class': 'jsvg', role: 'img', 'aria-label': 'Justification graph', preserveAspectRatio: 'xMidYMid meet'});
  d.add(svg, d.svg('defs', null, d.svg('marker', {id: mid, viewBox: '0 -4 8 8', refX: 8, refY: 0, markerWidth: 7, markerHeight: 7, orient: 'auto'},
    d.svg('path', {d: 'M0,-4L8,0L0,4Z', 'class': 'arrowhead'}))));
  var gEdges = d.svg('g', {'class': 'j-edges'}), gNodes = d.svg('g', {'class': 'j-nodes'});
  d.add(svg, gEdges, gNodes);
  var pz = L.panZoom(svg, {maxFitScale: 1.1});

  var relayoutSoon = d.debounce(function () { relayout(); }, 120);

  function setStatus(t) { d.replace(status, t || ''); }

  function matches(f) {
    var id = f.id;
    switch (filter) {
      case 'in': if (!base.in.has(id)) return false; break;
      case 'out': if (base.in.has(id)) return false; break;
      case 'derived': if (!isDerived(net, id)) return false; break;
      case 'conflicting': if (!conflicting.has(id)) return false; break;
      case 'justified': if (!hasJusts(net, id)) return false; break;
    }
    var q = search.value.trim().toLowerCase();
    return !q || textIndex.get(id).indexOf(q) >= 0;
  }

  function stateOf(id) {
    if (sim) return sim.state(id);
    if (!net.nodes.has(id)) return 'unknown';
    return base.in.has(id) ? 'in' : 'out';
  }

  function labelPill(id) {
    var f = m.facts.get(id);
    var st = stateOf(id);
    var stored = J.statusLabel(f);
    var text = st === 'retracted' ? 'RETRACT' : st === 'cascaded' ? 'OUT (cascade)' : st === 'survives' ? 'IN (backup)' :
      st === 'in' ? (stored === 'DISPUTED' ? 'IN · disputed' : 'IN') : (stored === 'BLOCKED' ? 'BLOCKED' : 'OUT');
    return h('span', {'class': 'jpill s-' + st}, text);
  }

  function renderList() {
    var items = [];
    m.facts.forEach(function (f) { if (matches(f)) items.push(f); });
    items.sort(function (a, b) {
      var da = isDerived(net, a.id) ? 0 : 1, db = isDerived(net, b.id) ? 0 : 1;
      if (da !== db) return da - db;
      var ta = textIndex.get(a.id), tb = textIndex.get(b.id);
      return ta < tb ? -1 : ta > tb ? 1 : 0;
    });
    d.replace(listCount, items.length + ' of ' + m.facts.size + ' facts');
    d.clear(listEl);
    d.more(items, LIST_PAGE, function (f) {
      return h('div', {'class': 'jrow' + (f.id === rootId ? ' current' : '') + (toggled.indexOf(f.id) >= 0 ? ' toggled' : ''), role: 'listitem'},
        labelPill(f.id), ' ', P(f, 'fact', {label: shortText(Cart.presentation.describe(f, 'fact'), 70), title: f.id}),
        isDerived(net, f.id) ? h('span', {'class': 'mut'}, ' ⊢') : null);
    }, listEl);
  }
  search.addEventListener('input', d.debounce(renderList, 150));

  function setRoot(id, opts) {
    opts = opts || {};
    if (!m.facts.has(id)) { Cart.toast('Fact not in this cluster', id, 'warn'); return; }
    rootId = id;
    needFit = true;
    renderHead();
    renderList();
    relayout();
    if (!opts.silent) ctx.setFocus(m.facts.get(id), 'fact');
  }

  function unjustifyOne(j) {
    if (!j || !j.id) return Promise.resolve(null);
    var mn = J.justMnemonic ? J.justMnemonic(j, m.facts.get(j.fact_id)) : (j.rule_name || j.support || d.shortId(j.id));
    return Cart.ui.form('Unjustify ' + d.shortId(j.id), [
      {name: 'reason', label: 'Reason', type: 'textarea', required: true, placeholder: 'Why disable this justification?'}
    ], {
      intro: 'Selectively disable justification "' + mn + '" without permanently retracting the fact.',
      ok: 'Unjustify'
    }).then(function (v) {
      if (!v) return null;
      var opts = {label: 'unjustify ' + d.shortId(j.id)};
      if (m && typeof m.version === 'number') opts.expected_version = m.version;
      return Cart.cmd.unjustify(ctx.cluster, j.id, v.reason.trim(), opts);
    });
  }

  function renderJusts() {
    var f = rootId ? m.facts.get(rootId) : null;
    if (!f) { d.clear(justsEl); justsEl.hidden = true; return; }
    var node = net.nodes.get(f.id);
    var links = node ? node.links : [];
    if (!links.length) { d.clear(justsEl); justsEl.hidden = true; return; }
    justsEl.hidden = false;
    var lab = sim ? sim.after : base;
    var activeSupport = lab.support.get(f.id);
    var enabledCount = links.filter(function (l) { return !isLinkDisabled(l); }).length;
    var disabledCount = links.length - enabledCount;
    var rows = links.map(function (l) {
      var dis = isLinkDisabled(l);
      var isActive = !dis && activeSupport === l;
      var pill = dis
        ? h('span', {'class': 'jpill jjust-disabled'}, 'disabled')
        : (isActive ? h('span', {'class': 'jpill s-in jjust-active'}, 'active support')
          : (l.enabled ? h('span', {'class': 'jpill jjust-alt'}, 'enabled') : h('span', {'class': 'jpill s-out'}, 'inactive')));
      var mn = linkMnemonic(l);
      var reason = dis && l.just && l.just.detail && l.just.detail.disabled_reason
        ? h('span', {'class': 'mut jjust-reason'}, '— ' + l.just.detail.disabled_reason) : null;
      var anteNode = l.antecedents.length ? h('span', {'class': 'mut jjust-antes'}, 'from ',
        Cart.prose ? Cart.prose.join(l.antecedents.map(function (a) {
          var af = m.facts.get(a);
          return af ? P(af, 'fact', {label: shortText(Cart.presentation.describe(af, 'fact'), 40)}) : h('code', null, a);
        })) : l.antecedents.join(', ')) : null;
      var unjBtn = !dis && l.just && l.id
        ? d.button('Unjustify…', function () { unjustifyOne(l.just); },
          {'class': 'act jbtn-unjustify', 'data-just-id': l.id, title: 'Selectively disable this justification without permanently retracting the fact'})
        : null;
      return h('div', {'class': 'jjust-row' + (dis ? ' is-disabled' : '') + (isActive ? ' is-active' : ''), 'data-just-id': l.id || null},
        pill, ' ',
        h('span', {'class': 'jmnemonic'}, mn),
        l.just ? [' ', P(l.just, 'justification', {label: d.shortId(l.id)})] : null,
        anteNode ? [' ', anteNode] : null,
        reason ? [' ', reason] : null,
        unjBtn ? [' ', unjBtn] : null);
    });
    d.replace(justsEl,
      h('div', {'class': 'isec-h'}, 'Justifications (' + enabledCount + ' enabled' + (disabledCount ? ', ' + disabledCount + ' disabled' : '') + ')'),
      rows);
  }

  function renderHead() {
    var f = rootId ? m.facts.get(rootId) : null;
    if (!f) { d.replace(head, h('span', {'class': 'mut'}, 'Pick a fact on the left.')); d.clear(why); d.clear(justsEl); justsEl.hidden = true; return; }
    var q = S.objectQid(f);
    var canRetract = base.in.has(f.id) && S.isLive(f);
    d.replace(head,
      labelPill(f.id), ' ', h('strong', null, 'fact ' + d.shortId(f.id)), ' ',
      P(f.subject, 'entity'), ' —', P(f.predicate, 'predicate'), '→ ',
      S.isAbsentFact(f) ? P(f, 'fact', {label: 'none (verified)', 'class': 'attr-absent', title: Cart.attrs ? Cart.attrs.absentTitle(f) : 'Verified absent'})
        : (q ? P(q, 'entity') : P(f, 'fact', {label: d.literalText(f.object.literal)})), ' ',
      canRetract ? d.button(toggled.indexOf(f.id) >= 0 ? 'Undo what-if' : 'What if I retract this?', function () { toggle(f.id); },
        {'class': 'act' + (toggled.indexOf(f.id) >= 0 ? '' : ' primary')}) : null,
      ' ', L.navButtons(ctx, f, 'fact', ['inspector']));
    renderWhy();
    renderJusts();
  }

  function renderWhy() {
    var f = rootId ? m.facts.get(rootId) : null;
    if (!f) { d.clear(why); return; }
    var lab = sim ? sim.after : base;
    var isIn = lab.in.has(f.id);
    var link = lab.support.get(f.id);
    var node = net.nodes.get(f.id);
    var parts = [h('strong', null, (sim ? 'After the what-if, ' : 'Why is it ') + (isIn ? 'IN? ' : 'OUT? '))];
    if (isIn && link) {
      parts.push('Well-founded support: ', h('span', {'class': 'jmnemonic'}, linkText(link)));
      if (link.antecedents.length) {
        parts.push(' from ', Cart.prose ? Cart.prose.join(link.antecedents.map(function (a) {
          var af = m.facts.get(a);
          return af ? P(af, 'fact', {label: shortText(Cart.presentation.describe(af, 'fact'), 48)}) : h('code', null, a);
        })) : link.antecedents.join(', '));
      }
      var otherEnabled = node.links.filter(function (l) { return l !== link && !isLinkDisabled(l); }).length;
      var otherDisabled = node.links.filter(function (l) { return l !== link && isLinkDisabled(l); }).length;
      if (otherEnabled || otherDisabled) {
        var extra = [];
        if (otherEnabled) extra.push(otherEnabled + ' other enabled');
        if (otherDisabled) extra.push(otherDisabled + ' disabled');
        parts.push(h('span', {'class': 'mut'}, ' · ' + extra.join(', ') + ' justification(s)'));
      }
    } else if (node && node.retracted) {
      parts.push('retracted' + (f.retracted_at ? ' ' + d.fmtDate(f.retracted_at) : '') + '.');
    } else if (sim && sim.direct.indexOf(f.id) >= 0) {
      parts.push('retracted by the what-if.');
    } else {
      var enabledLinks = node ? node.links.filter(function (l) { return !isLinkDisabled(l); }) : [];
      var dead = enabledLinks.map(function (l) {
        return l.antecedents.filter(function (a) { return !lab.in.has(a); });
      }).filter(function (x) { return x.length; });
      var disabledAll = node && node.links.length > 0 && enabledLinks.length === 0;
      parts.push(dead.length ? 'every enabled justification has an OUT antecedent' : (disabledAll ? 'all justifications are disabled' : 'no enabled justification'));
      if (f.retraction_cause && m.facts.get(f.retraction_cause)) parts.push('; cause ', P(m.facts.get(f.retraction_cause), 'fact', {label: d.shortId(f.retraction_cause)}));
      parts.push('.');
    }
    d.replace(why, parts);
  }

  function collect() {
    var up = J.upstream(net, rootId, upDepth, GRAPH_LIMIT);
    var down = J.downstream(net, rootId, downDepth, Math.max(40, GRAPH_LIMIT - up.nodes.size));
    var facts = new Set(), links = new Set();
    up.nodes.forEach(function (v, id) { facts.add(id); });
    down.nodes.forEach(function (v, id) { facts.add(id); });
    up.links.forEach(function (l) { if (l.antecedents.length) links.add(l); });
    down.links.forEach(function (l) {
      links.add(l);
      l.antecedents.forEach(function (a) { if (facts.size < GRAPH_LIMIT + 60) facts.add(a); });
    });
    var adj = new Map();
    function edge(a, b, info) {
      var list = adj.get(a);
      if (!list) adj.set(a, list = []);
      list.push(Object.assign({id: b}, info));
    }
    links.forEach(function (l) {
      var jid = 'j:' + l.index;
      l.antecedents.forEach(function (a) { if (facts.has(a)) edge('f:' + a, jid, {ante: a, link: l}); });
      edge(jid, 'f:' + l.consequent, {link: l, c: l.consequent});
    });
    var nodes = new Set();
    facts.forEach(function (id) { nodes.add('f:' + id); });
    links.forEach(function (l) { nodes.add('j:' + l.index); });
    var hasIn = new Set();
    adj.forEach(function (list) { list.forEach(function (e) { hasIn.add(e.id); }); });
    var roots = [];
    nodes.forEach(function (id) { if (!hasIn.has(id)) roots.push(id); });
    if (!roots.length) roots.push('f:' + rootId);
    return {adj: adj, roots: roots, links: links, truncated: up.truncated || down.truncated, size: nodes.size};
  }

  function relayout() {
    if (job) job.cancel();
    if (!rootId) { d.clear(gEdges); d.clear(gNodes); return; }
    var c = collect();
    var linkByIndex = new Map();
    c.links.forEach(function (l) { linkByIndex.set(l.index, l); });
    setStatus('Laying out ' + c.size + ' nodes…');
    job = L.layered.graphFromRootsAsync(c.roots, function (id) { return c.adj.get(id) || []; }, {
      orientation: 'right', merge: true, edgeStyle: 'bezier', rankSep: 46, nodeSep: 12, maxNodes: GRAPH_LIMIT + 200,
      nodeSize: function (nd) { return nd.id.charAt(0) === 'j' ? {w: 124, h: 22} : {w: 250, h: 36}; }
    });
    job.promise.then(function (res) {
      job = null;
      R = res;
      R.linkByIndex = linkByIndex;
      render();
      setStatus(res.nodes.length + ' nodes' + (c.truncated ? ' (truncated: lower the depth)' : '') + (res.cyclic ? ' · cyclic support drawn with back edges' : ''));
      if (needFit) { needFit = false; pz.fit({x: 0, y: 0, w: Math.max(1, R.width), h: Math.max(1, R.height)}, 24, false); }
    }, function (e) { job = null; Cart.toast('Layout failed', d.fail(e), 'bad'); });
  }

  function factNode(nd, id) {
    var f = m.facts.get(id);
    var w = nd.w, hh = nd.h;
    var n = net.nodes.get(id);
    var premise = n && n.links.length && n.links.every(function (l) { return !l.antecedents.length; });
    var line1 = shortText(f ? Cart.presentation.describe(f, 'fact') : 'gate ' + id.slice(5), 32);
    var line2 = shortText((f ? d.shortId(id) : 'synthetic') + (premise ? ' · ' + linkText(n.links[0]) : '') + (f && f.status !== 'active' ? ' · ' + f.status : ''), 26);
    var g = f ? P(f, 'fact', {svg: true, tag: 'g', 'class': 'jf'}) : d.svg('g', {'class': 'jf gate'});
    d.add(g,
      d.svg('rect', {x: -w / 2, y: -hh / 2, width: w, height: hh, rx: 3, 'class': 'jrect'}),
      d.svg('text', {'class': 'jt1', x: -w / 2 + 7, y: -3}, line1),
      d.svg('text', {'class': 'jt2', x: -w / 2 + 7, y: 12}, line2),
      d.svg('text', {'class': 'jst', x: w / 2 - 6, y: 12, 'text-anchor': 'end'}, ''));
    g.setAttribute('transform', 'translate(' + nd.x.toFixed(1) + ',' + nd.y.toFixed(1) + ')');
    if (id === rootId) g.classList.add('root');
    return g;
  }

  function justNode(nd, l) {
    var w = nd.w, hh = nd.h;
    var dis = isLinkDisabled(l);
    var label = shortText(linkMnemonic(l), 17);
    var cls = 'jj' + (dis ? ' disabled' : '');
    var g = l.just ? P(l.just, 'justification', {svg: true, tag: 'g', 'class': cls}) : d.svg('g', {'class': cls});
    var prefix = dis ? '✕ ' : (l.support === 'rule' ? '⊢ ' : '∧ ');
    d.add(g, d.svg('rect', {x: -w / 2, y: -hh / 2, width: w, height: hh, rx: 11, 'class': 'jrect'}),
      d.svg('text', {'class': 'jt1', 'text-anchor': 'middle', y: 4}, prefix + label));
    g.setAttribute('transform', 'translate(' + nd.x.toFixed(1) + ',' + nd.y.toFixed(1) + ')');
    return g;
  }

  function render() {
    d.clear(gEdges); d.clear(gNodes);
    factEls = new Map(); justEls = new Map(); edgeEls = [];
    if (!R) return;
    R.edges.forEach(function (e) {
      var p = d.svg('path', {d: e.path, 'class': 'je', 'marker-end': 'url(#' + mid + ')'});
      p.__e = e;
      edgeEls.push(p);
      gEdges.appendChild(p);
    });
    R.nodes.forEach(function (nd) {
      var g;
      if (nd.id.charAt(0) === 'j') {
        var l = R.linkByIndex.get(Number(nd.id.slice(2)));
        g = justNode(nd, l);
        justEls.set(l.index, g);
      } else {
        var id = nd.id.slice(2);
        g = factNode(nd, id);
        factEls.set(id, g);
      }
      gNodes.appendChild(g);
    });
    paintStates();
  }

  function paintStates() {
    var lab = sim ? sim.after : base;
    factEls.forEach(function (g, id) {
      var st = stateOf(id);
      ['retracted', 'cascaded', 'survives', 'in', 'out', 'unknown'].forEach(function (s) { g.classList.toggle('s-' + s, s === st); });
      g.classList.toggle('backup', !!sim && sim.backupNodes.has(id) && st !== 'survives');
      g.classList.toggle('toggled', toggled.indexOf(id) >= 0);
      var f = m.facts.get(id);
      var stored = J.statusLabel(f);
      var text = st === 'retracted' ? 'RETRACT' : st === 'cascaded' ? 'OUT ⇣' : st === 'survives' ? 'IN ⟲' : st === 'in' ? 'IN' :
        stored === 'BLOCKED' ? 'BLOCKED' : 'OUT';
      var tEl = g.querySelector('.jst');
      if (tEl) d.replace(tEl, text);
    });
    justEls.forEach(function (g, idx) {
      var l = R.linkByIndex.get(idx);
      var dis = isLinkDisabled(l);
      var support = !dis && lab.support.get(l.consequent) === l;
      var dead = !!sim && l.antecedents.some(function (a) { var s = sim.state(a); return s === 'retracted' || s === 'cascaded'; });
      g.classList.toggle('support', support);
      g.classList.toggle('lost', dead);
      g.classList.toggle('backup', !!sim && sim.backupLinks.has(l));
      g.classList.toggle('disabled', dis || (!lab.in.has(l.consequent) && !dead && l.antecedents.every(function (a) { return lab.in.has(a); })));
    });
    edgeEls.forEach(function (p) {
      var e = p.__e, l = e.link;
      var dis = isLinkDisabled(l);
      var from = e.ante !== undefined ? e.ante : null;
      var st = from ? stateOf(from) : null;
      var dead = from ? st === 'retracted' || st === 'cascaded' : (!!sim && (sim.state(l.consequent) === 'cascaded'));
      p.classList.toggle('lost', !!dead);
      p.classList.toggle('backup', !!sim && sim.backupLinks.has(l));
      p.classList.toggle('support', !dis && lab.support.get(l.consequent) === l);
      p.classList.toggle('disabled', dis);
    });
  }

  function toggle(id) {
    var i = toggled.indexOf(id);
    if (i >= 0) toggled.splice(i, 1);
    else {
      if (!base.in.has(id)) { Cart.toast('Already OUT', 'Only IN facts can be retracted.', 'warn'); return; }
      toggled.push(id);
    }
    sim = toggled.length ? J.simulate(net, toggled, base) : null;
    paintStates();
    renderHead();
    renderWhatIf();
    renderList();
  }

  function factList(ids, cls, limit) {
    if (!ids.length) return h('span', {'class': 'mut'}, 'none');
    return d.more(ids, limit || 12, function (id) {
      var f = m.facts.get(id);
      return h('li', {'class': cls}, f ? P(f, 'fact', {label: shortText(Cart.presentation.describe(f, 'fact'), 64), title: id}) : id,
        f && factEls.has(id) ? null : h('span', {'class': 'mut'}, ' (not drawn)'));
    }, h('ul', {'class': 'plain jfacts'}));
  }

  function renderWhatIf() {
    if (!sim) {
      d.replace(whatIf, h('p', {'class': 'mut'}, 'What if? Click an IN fact in the graph to retract it hypothetically. ',
        'The client relabels to a least fixpoint and shows only the settled result.'));
      return;
    }
    var unaffected = 0;
    base.in.forEach(function (id) { if (J.isFact(net, id) && sim.state(id) === 'in') unaffected++; });
    var queueOpen = Cart.cmd.queue.isOpen();
    d.replace(whatIf,
      h('div', {'class': 'jsum'},
        h('span', {'class': 'jpill s-retracted'}, 'Directly retracted ' + sim.direct.length), ' ',
        h('span', {'class': 'jpill s-cascaded'}, 'Cascaded OUT ' + sim.cascaded.length), ' ',
        h('span', {'class': 'jpill s-survives'}, 'Survives via alternate support ' + sim.survivors.length), ' ',
        h('span', {'class': 'jpill s-in'}, 'Unaffected IN ' + unaffected)),
      h('div', {'class': 'jcols'},
        h('div', null, h('div', {'class': 'isec-h'}, 'Directly retracted'), factList(sim.direct, 'retracted')),
        h('div', null, h('div', {'class': 'isec-h'}, 'Cascaded OUT'), factList(sim.cascaded, 'cascaded')),
        h('div', null, h('div', {'class': 'isec-h'}, 'Still IN via a backup path'), factList(sim.survivors, 'survives'))),
      h('div', {'class': 'bar'},
        d.button(queueOpen ? 'Queue retraction…' : 'Apply retraction…', applyRetraction, {'class': 'act primary',
          title: queueOpen ? 'Edit Mode is on: untells are queued until End Edits' : 'untell each fact and compare the server cascade with this prediction'}),
        d.button('Clear what-if', function () { toggled = []; sim = null; paintStates(); renderHead(); renderWhatIf(); renderList(); })));
  }

  function renderBanner() {
    var b = banners.get(ctx.cluster);
    if (!b) { d.clear(bannerEl); return; }
    d.replace(bannerEl, h('div', {'class': 'jbanner-box ' + b.kind, role: 'status'},
      h('strong', null, b.title), ' ', b.text,
      b.missing && b.missing.length ? h('div', null, 'Predicted but not cascaded by the server: ', b.missing.map(function (id, i) { return [i ? ', ' : '', h('code', null, d.shortId(id))]; })) : null,
      b.extra && b.extra.length ? h('div', null, 'Cascaded by the server but not predicted: ', b.extra.map(function (id, i) { return [i ? ', ' : '', h('code', null, d.shortId(id))]; })) : null,
      ' ', d.button('Dismiss', function () { banners.delete(ctx.cluster); renderBanner(); })));
  }

  function applyRetraction() {
    if (!sim || !sim.direct.length) return;
    var ids = sim.direct.slice();
    var predicted = sim.direct.concat(sim.cascaded);
    var cluster = ctx.cluster;
    Cart.ui.form('Retract ' + ids.length + ' fact(s)', [
      {name: 'reason', label: 'Reason', type: 'textarea', required: true}
    ], {intro: 'Predicted: ' + sim.cascaded.length + ' cascade OUT, ' + sim.survivors.length + ' survive via alternate support.', ok: 'Untell'}).then(function (v) {
      if (!v) return null;
      var reason = v.reason.trim();
      if (Cart.cmd.queue.isOpen()) {
        return ids.reduce(function (p, id) { return p.then(function () { return Cart.cmd.untell(cluster, id, reason); }); }, Promise.resolve()).then(function () {
          banners.set(cluster, {kind: 'warn', title: 'Queued ' + ids.length + ' untell(s).', text: 'The server computes the cascade at End Edits; the prediction was ' + sim.cascaded.length + ' fact(s).'});
          toggled = []; sim = null;
          renderBanner(); paintStates(); renderHead(); renderWhatIf();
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
        toggled = [];
        sim = null;
        renderBanner();
      }, function (e) {
        banners.set(cluster, {kind: 'bad', title: 'Retraction stopped.', text: (e && e.message ? e.message : String(e)) + ' (' + retracted.length + ' of ' + ids.length + ' untold).'});
        renderBanner();
      });
    }).catch(function (e) { Cart.toast('Retraction failed', d.fail(e), 'bad'); });
  }

  function pickDefault() {
    var best = null;
    m.facts.forEach(function (f) {
      if (best) return;
      var n = net.nodes.get(f.id);
      if (n && base.in.has(f.id) && n.links.some(function (l) { return l.antecedents.length; })) best = f.id;
    });
    if (!best) m.facts.forEach(function (f) { if (!best && base.in.has(f.id)) best = f.id; });
    if (!best) m.facts.forEach(function (f) { if (!best) best = f.id; });
    return best;
  }

  function focusEntity(qid) {
    search.value = m.label(qid);
    filter = 'all';
    filterSel.value = 'all';
    renderList();
    var facts = m.factsAbout(qid);
    var pick = facts.filter(function (f) { return isDerived(net, f.id); })[0] || facts[0];
    if (pick) setRoot(pick.id, {silent: true});
  }

  d.replace(el, h('div', {'class': 'jtmsview'},
    h('aside', {'class': 'jside'}, h('div', {'class': 'bar'}, search, filterSel), listCount, listEl),
    h('div', {'class': 'jmain'},
      bannerEl, head, why, justsEl,
      h('div', {'class': 'bar jcontrols'},
        h('label', {'class': 'field'}, 'Why depth ', upRange, ' ', upOut),
        h('label', {'class': 'field'}, 'Consequents ', downRange, ' ', downOut),
        d.button('Fit', function () { if (R) pz.fit({x: 0, y: 0, w: Math.max(1, R.width), h: Math.max(1, R.height)}, 24, true); }),
        d.button('−', function () { pz.zoom(1.25); }, {'aria-label': 'Zoom out'}),
        d.button('+', function () { pz.zoom(0.8); }, {'aria-label': 'Zoom in'}),
        h('span', {'class': 'jlegend'},
          h('span', {'class': 'jpill s-retracted'}, 'retracted'), h('span', {'class': 'jpill s-cascaded'}, 'cascaded OUT'),
          h('span', {'class': 'jpill s-survives'}, 'survives'), h('span', {'class': 'jpill s-in'}, 'IN'), h('span', {'class': 'jpill s-out'}, 'OUT'),
          h('span', {'class': 'jpill backup-key'}, 'backup path')),
        status),
      h('div', {'class': 'jstage'}, svg, empty),
      whatIf)));

  var unmounted = false;

  function ensureJustifications() {
    if (!m.facts.size || m.justificationsLoaded || !S.loadJustifications) return;
    setStatus('Loading justifications…');
    S.loadJustifications(ctx.cluster).then(function (nm) {
      if (unmounted || nm !== m) return;
      prepare();
      if (!rootId || !m.facts.has(rootId)) rootId = pickDefault();
      renderList(); renderHead(); renderWhatIf();
      relayout();
    }, function (e) {
      if (!unmounted) setStatus('Could not load justifications: ' + (e && e.message ? e.message : String(e)));
    });
  }

  function start() {
    prepare();
    renderBanner();
    if (!m.facts.size) {
      empty.hidden = false;
      d.replace(empty, 'This cluster has no facts yet.');
      renderList(); renderHead(); renderWhatIf();
      return;
    }
    var f = ctx.focus;
    if (f && f.type === 'fact' && m.facts.has(f.obj.id)) rootId = f.obj.id;
    else if (f && Cart.presentation.isa(f.type, 'entity') && m.entity(f.obj)) { renderWhatIf(); focusEntity(f.obj); ensureJustifications(); return; }
    if (!rootId) rootId = pickDefault();
    renderList(); renderHead(); renderWhatIf();
    relayout();
    ensureJustifications();
  }
  start();

  var api = {
    explore: function (fact) { setRoot(fact.id); },
    toggle: function (fact) { toggle(fact.id); },
    unjustify: function (j) { return unjustifyOne(j); },
    drawn: function (fact) { return factEls.has(fact.id); },
    canToggle: function (fact) { return toggled.indexOf(fact.id) >= 0 || (!!base && base.in.has(fact.id)); }
  };
  live.instance = api;

  return {
    focus: function (obj, type) {
      if (type === 'fact' && m.facts.has(obj.id)) setRoot(obj.id, {silent: true});
      else if (Cart.presentation.isa(type, 'entity') && m.entity(obj)) focusEntity(obj);
    },
    refresh: function (nm) {
      m = nm;
      prepare();
      if (rootId && !m.facts.has(rootId)) rootId = pickDefault();
      renderBanner(); renderList(); renderHead(); renderWhatIf();
      relayout();
      ensureJustifications();
    },
    unmount: function () {
      unmounted = true;
      if (job) job.cancel();
      pz.destroy();
      if (live.instance === api) live.instance = null;
    }
  };
}

L.registerView({
  id: VIEW, label: 'JTMS', group: 'explore', order: 84, needs: ['jsonl'],
  mount: mountJtms
});

function here(ctx) { return ctx.view === VIEW && !!live.instance; }

Cart.translator({name: 'What if retracted?', from: 'fact', gesture: 'left', view: VIEW, priority: 5,
  test: function (f, ctx, p) { return here(ctx) && !!(p && p.opts && p.opts.svg) && live.instance.canToggle(f); },
  doc: 'Toggle a hypothetical retraction of this fact and show the settled cascade',
  run: function (f) { live.instance.toggle(f); }});
Cart.translator({name: 'Explain in JTMS', from: 'fact', gesture: 'left', view: VIEW, priority: 4,
  test: function (f, ctx) { return here(ctx) && !!f.id; },
  doc: 'Show this fact\'s justification graph',
  run: function (f) { live.instance.explore(f); }});
Cart.translator({name: 'Explain in JTMS', from: 'fact', gesture: 'middle', view: VIEW, priority: 4,
  test: function (f, ctx) { return here(ctx) && !!f.id; },
  doc: 'Re-root the justification graph here',
  run: function (f) { live.instance.explore(f); }});
Cart.translator({name: 'Show in JTMS', from: 'fact', view: VIEW, priority: 0,
  test: function (f, ctx) { return ctx.view !== VIEW && !!f.id; },
  run: function (f, ctx) { ctx.navigate(VIEW, f, 'fact'); }});
Cart.translator({name: 'Facts in JTMS', from: 'entity', view: VIEW, priority: 0,
  test: function (q, ctx) { return ctx.view !== VIEW && !!ctx.model && ctx.model.factsAbout(q).length > 0; },
  run: function (q, ctx) { ctx.navigate(VIEW, q, 'entity'); }});
Cart.translator({name: 'Unjustify…', from: 'justification', view: VIEW, priority: 3,
  test: function (j, ctx) { return here(ctx) && !!j && !!j.id && !(J.isDisabledJust && J.isDisabledJust(j)); },
  doc: 'Selectively disable this justification without permanently retracting its fact',
  run: function (j) { return live.instance.unjustify(j); }});
