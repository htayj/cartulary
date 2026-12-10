'use strict';
var d = Cart.dom, h = d.h, P = Cart.present, L = Cart.lib.layout, R = L.relations;

var VIEW = 'compass';
var CW = 310, NW = 184, NH = 46, GAP_V = 130, GAP_H = 270, SPACE_X = 26, SPACE_Y = 16;
var ZONE_MAX = {top: 10, bottom: 10, left: 12, right: 12};
var TRAIL_MAX = 12;
var ZONES = ['top', 'bottom', 'left', 'right'];
var ZONE_TITLE = {top: 'Supertypes · Owners · Wholes', bottom: 'Subtypes · Parts · Owned', left: 'Incoming · Operations acting on it',
  right: 'Outgoing associations · Governing invariants'};
var live = {instance: null};
var markerSeq = 0;

function wrap(text, perLine, maxLines) {
  var words = String(text || '').split(/\s+/).filter(Boolean), lines = [], cur = '';
  words.forEach(function (w) {
    if (lines.length >= maxLines) return;
    if ((cur + ' ' + w).trim().length > perLine) { if (cur) lines.push(cur); cur = w; }
    else cur = (cur + ' ' + w).trim();
  });
  if (cur && lines.length < maxLines) lines.push(cur);
  var used = lines.join(' ').length;
  if (used < String(text || '').trim().length && lines.length) lines[lines.length - 1] = R.clip(lines[lines.length - 1] + '…', perLine);
  return lines;
}

function zoneOf(m, x) {
  var e = x.edge, out = x.outward;
  var other = m.entity(x.other);
  switch (e.kind) {
    case 'taxonomy': return out ? {zone: 'top', reverse: false} : {zone: 'bottom', reverse: true};
    case 'contains': case 'owns': return out ? {zone: 'bottom', reverse: false} : {zone: 'top', reverse: true};
    case 'process': return out ? {zone: 'right', reverse: false} : {zone: 'left', incoming: true};
    case 'constraint':
      if (out) return {zone: 'right', reverse: false};
      if (other && other.meta_kind === 'operation') return {zone: 'left', incoming: true};
      return {zone: 'right', reverse: true};
    default: return out ? {zone: 'right', reverse: false} : {zone: 'left', incoming: true};
  }
}

function collectZones(m, pj, q, opts) {
  opts = opts || {};
  var foldInverses = opts.foldInverses !== false;
  var groups = {top: new Map(), bottom: new Map(), left: new Map(), right: new Map()};
  R.incident(pj, q).forEach(function (x) {
    var z = zoneOf(m, x);
    var hp = z.incoming ? R.hop(x.edge, x.other) : R.hop(x.edge, q);
    var key = x.other;
    var g = groups[z.zone].get(key);
    if (!g) groups[z.zone].set(key, g = {q: x.other, zone: z.zone, incoming: !!z.incoming, bidirectional: false, hops: []});
    g.hops.push({hop: hp, reverse: !!z.reverse, edge: x.edge, incoming: !!z.incoming});
  });
  var foldedCount = 0;
  if (foldInverses) {
    Array.from(groups.right.keys()).forEach(function (other) {
      if (!groups.left.has(other)) return;
      var rg = groups.right.get(other);
      var lg = groups.left.get(other);
      groups.left.delete(other);
      rg.bidirectional = true;
      rg.outHops = rg.hops.slice();
      rg.inHops = lg.hops.slice();
      rg.hops = rg.outHops.concat(rg.inHops);
      foldedCount++;
    });
  }
  var byRankLabel = function (a, b) {
    return (R.KIND_RANK[a.edge.kind] - R.KIND_RANK[b.edge.kind]) || (a.hop.label < b.hop.label ? -1 : a.hop.label > b.hop.label ? 1 : 0);
  };
  var out = {foldedCount: foldedCount};
  ZONES.forEach(function (zn) {
    var list = Array.from(groups[zn].values());
    list.forEach(function (g) {
      if (g.bidirectional) {
        g.outHops.sort(byRankLabel);
        g.inHops.sort(byRankLabel);
        g.hops = g.outHops.concat(g.inHops);
        g.kind = g.outHops[0].edge.kind;
      } else {
        g.hops.sort(byRankLabel);
        g.kind = g.hops[0].edge.kind;
      }
    });
    list.sort(function (a, b) {
      return (R.KIND_RANK[a.kind] - R.KIND_RANK[b.kind]) || (m.label(a.q).toLowerCase() < m.label(b.q).toLowerCase() ? -1 : 1);
    });
    out[zn] = list;
  });
  return out;
}

function pillLabelFor(g) {
  function uniq(hops) {
    var labels = [];
    hops.forEach(function (x) { if (labels.indexOf(x.hop.label) < 0) labels.push(x.hop.label); });
    return labels;
  }
  if (g.bidirectional && g.outHops && g.inHops) {
    var outL = uniq(g.outHops).join(' · ');
    var inL = uniq(g.inHops).join(' · ');
    if (outL === inL) return R.clip(outL + ' ⇄', 38);
    return R.clip(outL + ' / ' + inL, 38);
  }
  return R.clip(uniq(g.hops).join(' · '), 30);
}

function revMarkers(prefix) {
  return R.KINDS.map(function (k) {
    return d.svg('marker', {id: prefix + '-rev-' + k, viewBox: '0 -4 8 8', refX: 7.5, refY: 0, markerWidth: 9, markerHeight: 9,
      markerUnits: 'userSpaceOnUse', orient: 'auto-start-reverse', 'class': 'sem-marker rk-' + k},
    d.svg('path', {d: 'M0,-4L8,0L0,4Z', 'class': 'sem-mk-fill'}));
  });
}

function mountCompass(el, ctx) {
  var m = ctx.model;
  var mid = 'cp-mk-' + (++markerSeq);
  var proj = R.project(m), projRaw = null;
  var center = null, trail = [], expanded = {}, selectedHop = null;
  var paths = null, pathMsg = '';
  var foldInverses = d.store('cart.compass.foldInverses') !== '0';
  var attrsOpen = d.store('cart.compass.attrsOpen') !== '0';
  var centerKey = L.storageKey(VIEW, ctx.cluster, 'center');

  function projFor(q) {
    if (proj.hidden.has(q)) return projRaw || (projRaw = R.project(m, {collapseRelations: false}));
    return proj;
  }

  function degree(q) { return (proj.byNode.get(q) || []).length; }

  function defaultCenter() {
    var best = null, bestAny = null;
    m.entities.forEach(function (e) {
      if (e.is_stub || proj.hidden.has(e.qid)) return;
      var dg = degree(e.qid);
      if (!bestAny || dg > bestAny.dg) bestAny = {q: e.qid, dg: dg};
      if (e.meta_kind === 'concept' && (!best || dg > best.dg)) best = {q: e.qid, dg: dg};
    });
    return (best || bestAny || {q: null}).q;
  }

  var svg = d.svg('svg', {'class': 'cpsvg', role: 'img', 'aria-label': 'Relation compass of ' + m.id, preserveAspectRatio: 'xMidYMid meet'});
  var gArrows = d.svg('g', {'class': 'cp-arrows'}), gCards = d.svg('g', {'class': 'cp-cards'}), gPills = d.svg('g', {'class': 'cp-pills'});
  var gZones = d.svg('g', {'class': 'cp-zones'});
  d.add(svg, d.svg('defs', null, R.edgeMarkers(mid), revMarkers(mid)), gZones, gArrows, gCards, gPills);
  var pz = L.panZoom(svg, {maxFitScale: 1.3});

  var crumbs = h('nav', {'class': 'cp-trail', 'aria-label': 'Compass trail'});
  var attrsPanel = h('div', {'class': 'cp-attrs', hidden: true, 'aria-label': 'Focused entity attributes'});
  var detail = h('div', {'class': 'cp-detail', hidden: true, 'aria-live': 'polite'});
  var empty = h('div', {'class': 'cp-empty mut', hidden: true});
  var pathOut = h('div', {'class': 'cp-paths', 'aria-live': 'polite'});
  var status = h('span', {'class': 'cp-status mut'});

  var picker = R.entityPicker(m, {placeholder: 'jump to entity…', label: 'Center Compass on entity', size: 22});
  picker.input.addEventListener('change', function () {
    var q = picker.resolve();
    if (q) { recenter(q); picker.set(''); }
  });
  picker.input.addEventListener('keydown', function (ev) {
    if (ev.key !== 'Enter') return;
    ev.preventDefault();
    var q = picker.resolve();
    if (q) { recenter(q); picker.set(''); } else Cart.toast('No such entity', picker.input.value, 'warn');
  });

  var fromPick = R.entityPicker(m, {placeholder: 'from (center)', label: 'Path from', size: 20});
  var toPick = R.entityPicker(m, {placeholder: 'to…', label: 'Path to', size: 20});
  toPick.input.addEventListener('keydown', function (ev) { if (ev.key === 'Enter') { ev.preventDefault(); findPath(); } });

  function findPath() {
    var from = fromPick.resolve() || center, to = toPick.resolve();
    if (!from) { pathMsg = 'Choose a start entity.'; paths = null; renderPaths(); return; }
    if (!to) { pathMsg = toPick.input.value ? 'Unknown target "' + toPick.input.value + '".' : 'Choose a target entity.'; paths = null; renderPaths(); return; }
    paths = R.findPaths(m, from, to, {maxPaths: 3, maxDepth: 6, collapseRelations: true});
    pathMsg = paths.length ? '' : 'No semantic path within 6 hops from ' + m.label(from) + ' to ' + m.label(to) + '.';
    paths.from = from; paths.to = to;
    renderPaths();
  }

  function renderPaths() {
    if (!paths && !pathMsg) { d.clear(pathOut); return; }
    d.replace(pathOut,
      pathMsg ? h('p', {'class': 'mut'}, pathMsg) : null,
      paths && paths.length ? paths.map(function (hops, i) {
        var chain = [h('span', {'class': 'cp-pnum mut'}, (i + 1) + '.'), chip(paths.from)];
        hops.forEach(function (hp) {
          chain.push(P(hp.edge, 'semantic-edge', {'class': 'cp-hop rk-' + hp.relKind,
            label: [h('span', {'class': 'cp-hop-line'}, '—'), h('span', {'class': 'cp-hop-verb'}, hp.label), h('span', {'class': 'cp-hop-line'}, '→')],
            title: R.KIND_META[hp.relKind].title}));
          chain.push(chip(hp.to));
        });
        return h('div', {'class': 'cp-chain'}, chain, h('span', {'class': 'mut cp-plen'}, hops.length + ' hop' + (hops.length === 1 ? '' : 's')));
      }) : null,
      paths ? d.button('Clear', function () { paths = null; pathMsg = ''; renderPaths(); }, {'class': 'act cp-pclear'}) : null);
  }

  function chip(q) {
    var e = m.entity(q);
    return P(q, 'entity', {'class': 'cp-chip k-' + L.kindOf(e), label: m.label(q)});
  }

  var foldCb = h('input', {type: 'checkbox', checked: foldInverses, onchange: function () {
    foldInverses = foldCb.checked;
    d.store('cart.compass.foldInverses', foldInverses ? '1' : '0');
    selectedHop = null;
    detail.hidden = true;
    draw();
    fit(false);
  }});

  var controls = h('div', {'class': 'cp-controls'},
    h('div', {'class': 'bar'}, picker.el,
      h('label', {'class': 'field', title: 'Merge neighbors appearing on both Incoming (left) and Outgoing (right) into one bidirectional card'}, foldCb, ' Fold inverses'),
      d.button('−', function () { pz.zoom(1.25); }, {'aria-label': 'Zoom out'}),
      d.button('+', function () { pz.zoom(0.8); }, {'aria-label': 'Zoom in'}),
      d.button('Fit', function () { fit(true); }),
      d.button('PNG', function () { L.exportPng(svg, m.id + '-compass.png', 2).catch(function (e) { Cart.toast('Export failed', d.fail(e), 'bad'); }); }),
      d.button('SVG', function () { L.exportSvg(svg, m.id + '-compass.svg'); }),
      status),
    h('div', {'class': 'bar cp-pathbar'}, h('strong', {'class': 'cp-pf'}, 'Path Finder'), fromPick.el, h('span', {'class': 'mut'}, '→'), toPick.el,
      d.button('Find path', findPath, {'class': 'act primary'}),
      d.button('⇄', function () {
        var a = fromPick.input.value || center || '', b = toPick.input.value;
        fromPick.set(b); toPick.set(a);
      }, {title: 'Swap from and to', 'aria-label': 'Swap from and to'})),
    pathOut, crumbs);

  d.replace(el, h('div', {'class': 'compassview'}, controls, h('div', {'class': 'cp-stage'}, svg, empty), attrsPanel, detail));

  function renderTrail() {
    var items = trail.slice(-TRAIL_MAX);
    d.replace(crumbs, h('span', {'class': 'mut'}, 'Trail: '), items.map(function (q, i) {
      var last = i === items.length - 1;
      return [i ? h('span', {'class': 'cp-sep mut'}, ' › ') : null,
        last ? h('strong', {'class': 'cp-crumb cur', 'aria-current': 'true'}, m.label(q))
          : h('button', {type: 'button', 'class': 'cp-crumb', onclick: function () { recenter(q); }}, m.label(q))];
    }));
  }

  function collect(q) {
    return collectZones(m, projFor(q), q, {foldInverses: foldInverses});
  }

  function renderAttrs() {
    if (!center || !Cart.attrs) { attrsPanel.hidden = true; d.clear(attrsPanel); return; }
    var litFacts = Cart.attrs.literalFactsOf(m, center);
    if (!litFacts.length) { attrsPanel.hidden = true; d.clear(attrsPanel); return; }
    var classified = Cart.attrs.classify(litFacts);
    var body = attrsOpen ? Cart.attrs.render(classified, {m: m, dense: true, includeProse: true}) : null;
    attrsPanel.hidden = false;
    d.replace(attrsPanel,
      h('div', {'class': 'cp-ahead'},
        h('strong', null, 'Attributes'), ' ',
        h('span', {'class': 'mut'}, '(' + litFacts.length + ' on ' + m.label(center) + ')'),
        d.button(attrsOpen ? 'Hide' : 'Show', function () {
          attrsOpen = !attrsOpen;
          d.store('cart.compass.attrsOpen', attrsOpen ? '1' : '0');
          renderAttrs();
        }, {'class': 'act cp-atoggle', 'aria-expanded': String(attrsOpen)})),
      body);
  }

  function svgText(x, y, text, cls, anchor) {
    return d.svg('text', {x: x, y: y, 'class': cls, 'text-anchor': anchor || 'middle'}, text);
  }

  function centerCard(q, ch) {
    var e = m.entity(q);
    var kind = L.kindOf(e);
    var g = P(q, 'entity', {svg: true, tag: 'g', 'class': 'cp-center k-' + kind});
    var x0 = -CW / 2, y0 = -ch / 2;
    var lines = wrap(e && e.summary, 40, 3);
    d.add(g, d.svg('rect', {x: x0, y: y0, width: CW, height: ch, rx: 8, ry: 8, 'class': 'cp-cbox'}),
      d.svg('rect', {x: x0, y: y0, width: CW, height: 6, rx: 3, 'class': 'cp-cband'}),
      svgText(0, y0 + 28, R.clip(m.label(q), 34), 'cp-cname'),
      svgText(0, y0 + 46, [e ? e.meta_kind || 'entity' : 'imported', e && e.type && e.type !== e.meta_kind ? ' · ' + e.type : '',
        e && e.is_stub ? ' · stub' : ''].join(''), 'cp-cmeta'));
    lines.forEach(function (ln, i) { d.add(g, svgText(0, y0 + 66 + i * 15, ln, 'cp-csum')); });
    return g;
  }

  function actionButtons(q, ch) {
    var acts = [];
    if (ctx.isEnabled('inspector')) acts.push(['Inspector', function () { ctx.navigate('inspector', q, 'entity'); }]);
    if (ctx.isEnabled('frame')) acts.push(['Frame', function () { ctx.navigate('frame', q, 'entity'); }]);
    if (ctx.isEnabled('graph')) acts.push(['Graph', function () { ctx.navigate('graph', q, 'entity'); }]);
    if (ctx.isEnabled('containment')) acts.push(['Boxes', function () { ctx.navigate('containment', q, 'entity'); }]);
    if (m.mode !== 'synthesize' && m.entities.has(q)) acts.push(['Connect edge', function () {
      L.tellEdge(ctx, {subject: q, view: VIEW, title: 'Tell relation from ' + m.label(q)}).catch(function () {});
    }]);
    var widths = acts.map(function (a) { return a[0].length * 7.2 + 14; });
    var total = widths.reduce(function (s, w) { return s + w; }, 0) + (acts.length - 1) * 6;
    var x = -total / 2, y = ch / 2 - 28;
    return acts.map(function (a, i) {
      var w = widths[i];
      var b = d.svg('g', {'class': 'cp-btn', role: 'button', tabindex: '0', 'aria-label': a[0], transform: 'translate(' + x.toFixed(1) + ',' + y + ')'},
        d.svg('rect', {width: w, height: 20, rx: 4, ry: 4}), svgText(w / 2, 14, a[0], 'cp-btxt'));
      b.addEventListener('click', function (ev) { ev.stopPropagation(); a[1](); });
      b.addEventListener('keydown', function (ev) { if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); a[1](); } });
      x += w + 6;
      return b;
    });
  }

  function neighborCard(g, x, y) {
    var e = m.entity(g.q), kind = L.kindOf(e);
    var card = P(g.q, 'entity', {svg: true, tag: 'g', 'class': 'cp-ncard k-' + kind + (selectedHop && selectedHop.q === g.q && selectedHop.zone === g.zone ? ' on' : '')});
    card.setAttribute('transform', 'translate(' + x.toFixed(1) + ',' + y.toFixed(1) + ')');
    d.add(card, d.svg('rect', {x: -NW / 2, y: -NH / 2, width: NW, height: NH, rx: 6, ry: 6, 'class': 'cp-nbox'}),
      d.svg('rect', {x: -NW / 2, y: -NH / 2, width: 5, height: NH, rx: 2, 'class': 'cp-nband'}),
      svgText(-NW / 2 + 12, -3, R.clip(m.label(g.q), 26), 'cp-nname', 'start'),
      svgText(-NW / 2 + 12, 13, R.clip([e ? e.meta_kind || 'entity' : 'imported', e && e.type && e.type !== e.meta_kind ? e.type : '']
        .filter(Boolean).join(' · ') + (g.hops.length > 1 ? '  ×' + g.hops.length : ''), 28), 'cp-nmeta', 'start'));
    return card;
  }

  function moreCard(zone, hidden, x, y) {
    var b = d.svg('g', {'class': 'cp-more', role: 'button', tabindex: '0', transform: 'translate(' + x.toFixed(1) + ',' + y.toFixed(1) + ')'},
      d.svg('rect', {x: -NW / 2, y: -NH / 2, width: NW, height: NH, rx: 6, ry: 6}),
      svgText(0, 5, expanded[zone] ? 'show fewer' : '+' + hidden + ' more', 'cp-nname'));
    var toggle = function () { expanded[zone] = !expanded[zone]; draw(); };
    b.addEventListener('click', function (ev) { ev.stopPropagation(); toggle(); });
    b.addEventListener('keydown', function (ev) { if (ev.key === 'Enter') { ev.preventDefault(); toggle(); } });
    return b;
  }

  function pillLabel(g) { return pillLabelFor(g); }

  function arrowFor(g, card, ch, slot) {
    var x = card.x, y = card.y, path, pill;
    var hw = CW / 2, hh = ch / 2;
    if (g.zone === 'top' || g.zone === 'bottom') {
      var sgn = g.zone === 'top' ? -1 : 1;
      var sx = Math.max(-hw + 16, Math.min(hw - 16, slot)), sy = sgn * hh;
      var ey = y - sgn * NH / 2;
      path = 'M' + sx.toFixed(1) + ',' + sy + 'C' + sx.toFixed(1) + ',' + (sy + sgn * GAP_V * 0.45).toFixed(1) + ' ' + x.toFixed(1) + ',' +
        (ey - sgn * GAP_V * 0.55).toFixed(1) + ' ' + x.toFixed(1) + ',' + ey.toFixed(1);
      pill = {x: x, y: ey - sgn * 20};
      return {d: path, pill: pill, toward: 'out'};
    }
    var s2 = g.zone === 'left' ? -1 : 1;
    var cx = s2 * hw, cy = Math.max(-hh + 12, Math.min(hh - 12, slot));
    var ex = x - s2 * NW / 2;
    path = 'M' + cx + ',' + cy.toFixed(1) + 'C' + (cx + s2 * GAP_H * 0.4).toFixed(1) + ',' + cy.toFixed(1) + ' ' + (ex - s2 * GAP_H * 0.6).toFixed(1) +
      ',' + y.toFixed(1) + ' ' + ex.toFixed(1) + ',' + y.toFixed(1);
    pill = {x: ex - s2 * 16, y: y, anchorSide: s2};
    return {d: path, pill: pill};
  }

  function reversePath(p) {
    var nums = p.replace(/[MC]/g, ' ').trim().split(/[\s,]+/).map(Number);
    return 'M' + nums[6] + ',' + nums[7] + 'C' + nums[4] + ',' + nums[5] + ' ' + nums[2] + ',' + nums[3] + ' ' + nums[0] + ',' + nums[1];
  }

  function draw() {
    d.clear(gZones); d.clear(gArrows); d.clear(gCards); d.clear(gPills);
    if (!center) {
      empty.hidden = false;
      d.replace(empty, m.entities.size ? 'Pick an entity to center the Compass on.' : 'This cluster has no entities yet.');
      renderAttrs();
      return;
    }
    empty.hidden = true;
    var zones = collect(center);
    var e = m.entity(center);
    var lines = wrap(e && e.summary, 40, 3);
    var ch = 66 + lines.length * 15 + 34;
    gCards.appendChild(centerCard(center, ch));
    actionButtons(center, ch).forEach(function (b) { gCards.appendChild(b); });
    var box = {x0: -CW / 2, y0: -ch / 2, x1: CW / 2, y1: ch / 2};
    var total = 0;
    var slots = function (zn) {
      var len = zones[zn].length, shownN = expanded[zn] ? len : Math.min(len, ZONE_MAX[zn]);
      return shownN + (len > ZONE_MAX[zn] ? 1 : 0);
    };
    var sideHalf = Math.max(slots('left'), slots('right')) * (NH + SPACE_Y) / 2;
    ZONES.forEach(function (zn) {
      var list = zones[zn];
      total += list.length;
      if (!list.length) return;
      var shown = expanded[zn] ? list : list.slice(0, ZONE_MAX[zn]);
      var hidden = list.length - shown.length;
      var n = slots(zn);
      var places = [];
      var i;
      if (zn === 'top' || zn === 'bottom') {
        var width = n * NW + (n - 1) * SPACE_X;
        var reach = ch / 2 + GAP_V + NH / 2;
        if (width / 2 > CW / 2 + GAP_H * 0.4 && sideHalf) reach = Math.max(reach, sideHalf + NH / 2 + 50);
        var yy = (zn === 'top' ? -1 : 1) * reach;
        for (i = 0; i < n; i++) places.push({x: -width / 2 + NW / 2 + i * (NW + SPACE_X), y: yy});
        gZones.appendChild(svgText(-width / 2, yy + (zn === 'top' ? -NH / 2 - 10 : NH / 2 + 20), ZONE_TITLE[zn], 'cp-ztitle', 'start'));
      } else {
        var height = n * NH + (n - 1) * SPACE_Y;
        var xx = (zn === 'left' ? -1 : 1) * (CW / 2 + GAP_H + NW / 2);
        for (i = 0; i < n; i++) places.push({x: xx, y: -height / 2 + NH / 2 + i * (NH + SPACE_Y)});
        gZones.appendChild(svgText(xx, -height / 2 - 12, ZONE_TITLE[zn], 'cp-ztitle'));
      }
      places.forEach(function (p) {
        box.x0 = Math.min(box.x0, p.x - NW / 2 - 10); box.x1 = Math.max(box.x1, p.x + NW / 2 + 10);
        box.y0 = Math.min(box.y0, p.y - NH / 2 - 30); box.y1 = Math.max(box.y1, p.y + NH / 2 + 30);
      });
      var spread = zn === 'top' || zn === 'bottom' ? CW - 40 : ch - 24;
      shown.forEach(function (g, k) {
        var p = places[k];
        var slot = shown.length === 1 ? 0 : -spread / 2 + spread * k / (shown.length - 1);
        var geo = arrowFor(g, p, ch, slot);
        var first = g.hops[0];
        var path = d.svg('path', {'class': 'cp-arrow sem-edge rk-' + g.kind + (g.bidirectional ? ' cp-bidir' : ''), d: g.incoming ? reversePath(geo.d) : geo.d});
        R.markEdge(path, mid, g.kind, {reverse: first.reverse});
        if (g.bidirectional) path.setAttribute('marker-start', 'url(#' + mid + '-rev-' + g.kind + ')');
        gArrows.appendChild(path);
        gCards.appendChild(neighborCard(g, p.x, p.y));
        var text = pillLabel(g);
        var pg = P(first.edge, 'semantic-edge', {svg: true, tag: 'g', 'class': 'cp-pill' + (g.bidirectional ? ' cp-bidir' : '')});
        R.pill(text, g.kind, pg);
        var px = geo.pill.x;
        if (geo.pill.anchorSide) px = geo.pill.x - geo.pill.anchorSide * pg.__w / 2;
        pg.setAttribute('transform', 'translate(' + px.toFixed(1) + ',' + geo.pill.y.toFixed(1) + ')');
        pg.__group = g;
        if (selectedHop && selectedHop.q === g.q && selectedHop.zone === g.zone) pg.classList.add('on');
        gPills.appendChild(pg);
      });
      if (n > shown.length) gCards.appendChild(moreCard(zn, hidden, places[n - 1].x, places[n - 1].y));
    });
    if (!total) gZones.appendChild(svgText(0, ch / 2 + 40, 'No semantic relations touch this entity.', 'cp-ztitle'));
    lastBox = {x: box.x0, y: box.y0, w: box.x1 - box.x0, h: box.y1 - box.y0};
    d.replace(status, total + ' related entit' + (total === 1 ? 'y' : 'ies') +
      (zones.foldedCount ? ' (' + zones.foldedCount + ' inverse pair' + (zones.foldedCount === 1 ? '' : 's') + ' folded)' : '') +
      (proj.hidden.has(center) ? ' · relator shown uncollapsed' : ''));
    renderAttrs();
  }

  var lastBox = null;
  function fit(user) { if (lastBox) pz.fit(lastBox, 24, user); }

  function recenter(q, opts) {
    opts = opts || {};
    if (!q || !m.entity(q) && !proj.byNode.has(q)) { if (q && !opts.silent) Cart.toast('Not in this cluster', String(q), 'warn'); return; }
    center = q;
    selectedHop = null;
    detail.hidden = true;
    var at = trail.indexOf(q);
    if (at >= 0) trail = trail.slice(0, at + 1); else trail.push(q);
    if (trail.length > 40) trail = trail.slice(-40);
    d.store(centerKey, q);
    fromPick.input.placeholder = 'from: ' + R.clip(m.label(q), 18);
    renderTrail();
    draw();
    fit(false);
    if (!opts.silent) ctx.setFocus(q, 'entity');
  }

  function showGroup(g) {
    selectedHop = {q: g.q, zone: g.zone};
    detail.hidden = false;
    d.replace(detail, h('div', {'class': 'cp-dhead'}, h('strong', null, P(g.q, 'entity')), ' ',
      h('span', {'class': 'mut'}, g.bidirectional ? 'bidirectional (outgoing & incoming)' : g.zone + ' zone'),
      d.button('×', function () { selectedHop = null; detail.hidden = true; draw(); }, {'class': 'act cp-dx', 'aria-label': 'Close'})),
    h('ul', {'class': 'plain cp-dlist'}, g.hops.map(function (x) {
      var e = x.edge, meta = R.KIND_META[e.kind];
      var isIn = x.incoming !== undefined ? x.incoming : g.incoming;
      var from = isIn ? g.q : center, to = isIn ? center : g.q;
      return h('li', null, h('span', {'class': 'cp-dkind rk-' + e.kind, title: meta.title}, meta.glyph + ' ' + e.kind), ' ',
        P(from, 'entity'), ' ', P(e, 'semantic-edge', {label: '—' + x.hop.label + '→', 'class': 'cp-dverb'}), ' ', P(to, 'entity'),
        e.relator ? h('span', {'class': 'mut'}, ' via ', P(e.relator, 'entity', {label: e.name})) : null,
        e.mutability ? h('div', {'class': 'mut cp-dmut'}, 'mutability: ' + (typeof e.mutability === 'string' ? e.mutability : JSON.stringify(e.mutability))) : null,
        e.relator && ctx.isEnabled('inspector') ? d.button('Relator in Inspector', function () { ctx.navigate('inspector', e.relator, 'entity'); }) : null);
    })),
    h('div', {'class': 'bar'}, d.button('Center on ' + R.clip(m.label(g.q), 24), function () { recenter(g.q); }),
      L.navButtons(ctx, g.q, 'entity', ['inspector', 'graph', 'containment'])));
    draw();
  }

  function showEdge(sem) {
    var other = sem.from === center ? sem.to : sem.to === center ? sem.from : null;
    var found = null;
    if (other) {
      var zones = collect(center);
      ZONES.forEach(function (zn) { zones[zn].forEach(function (g) { if (!found && g.q === other && g.hops.some(function (x) { return x.edge.id === sem.id; })) found = g; }); });
    }
    if (found) { showGroup(found); return; }
    if (sem.from !== center) recenter(sem.from);
  }

  function initial() {
    var q = null;
    if (ctx.focus && Cart.presentation.isa(ctx.focus.type, 'entity') && m.entity(ctx.focus.obj)) q = ctx.focus.obj;
    if (!q) { var stored = d.store(centerKey); if (stored && m.entity(stored)) q = stored; }
    if (!q) q = defaultCenter();
    if (q) recenter(q, {silent: true});
    else draw();
  }
  initial();
  var fitRaf = requestAnimationFrame(function () { fitRaf = null; fit(false); });

  var api = {
    has: function (q) { return !!m.entity(q); },
    center: function (q) { recenter(q); },
    edge: function (sem) { showEdge(sem); },
    pathTo: function (q) { toPick.set(q); findPath(); },
    current: function () { return center; }
  };
  live.instance = api;

  return {
    focus: function (obj, type) {
      if (Cart.presentation.isa(type, 'entity') && obj !== center && m.entity(obj)) recenter(obj, {silent: true});
    },
    refresh: function (nm) {
      m = nm;
      proj = R.project(m); projRaw = null;
      if (picker.refresh) picker.refresh(m);
      if (fromPick.refresh) fromPick.refresh(m);
      if (toPick.refresh) toPick.refresh(m);
      if (center && !m.entity(center)) center = defaultCenter();
      draw();
    },
    unmount: function () {
      if (fitRaf !== null && typeof cancelAnimationFrame === 'function') { cancelAnimationFrame(fitRaf); fitRaf = null; }
      pz.destroy();
      if (live.instance === api) live.instance = null;
    }
  };
}

L.compass = {
  collectZones: collectZones,
  pillLabel: pillLabelFor
};

L.registerView({
  id: VIEW, label: 'Compass', group: 'explore', order: 28, needs: ['jsonl'],
  mount: mountCompass
});

function inCompass(ctx) { return ctx.view === VIEW && !!live.instance; }

Cart.translator({name: 'Center Compass here', from: 'entity', gesture: 'left', view: VIEW, priority: 4,
  test: function (q, ctx) { return inCompass(ctx) && live.instance.has(q) && live.instance.current() !== q; },
  doc: function (q) { return 'Re-center the Compass on ' + Cart.presentation.describe(q, 'entity'); },
  run: function (q) { live.instance.center(q); }});
Cart.translator({name: 'Inspect relation', from: 'semantic-edge', gesture: 'left', view: VIEW, priority: 6,
  test: function (e, ctx) { return inCompass(ctx); },
  doc: function (e) { return 'Show ' + e.verb + ' (' + e.kind + ') details'; },
  run: function (e) { live.instance.edge(e); }});
Cart.translator({name: 'Find path to here', from: 'entity', view: VIEW, priority: 2,
  test: function (q, ctx) { return inCompass(ctx) && live.instance.current() !== q; },
  run: function (q) { live.instance.pathTo(q); }});
Cart.translator({name: 'Show in Compass', from: 'entity', view: VIEW, priority: 1,
  test: function (q, ctx) { return ctx.view !== VIEW; },
  run: function (q, ctx) { ctx.navigate(VIEW, q, 'entity'); }});
