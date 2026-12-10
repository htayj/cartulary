'use strict';
var d = Cart.dom, h = d.h, P = Cart.present, L = Cart.lib.layout, R = L.relations;

var VIEW = 'containment';
var HEAD_H = 24, PAD = 10, GAP = 10, TOP_GAP = 26;
var LEAF_H = 40, LEAF_MINW = 112, LEAF_MAXW = 220, CHAR_W = 6.7;
var FALLBACK_MIN_EDGES = 2, FALLBACK_MIN_SHARE = 0.05;
var UNNESTED_AUTO_HIDE = 40;
var ALL_ARROWS_MAX = 300, ALL_PILLS_MAX = 80;
var MODES = [['contain', 'Containment & Ownership'], ['taxonomy', 'Taxonomy (is-a)'], ['type', 'By Type / Meta-kind']];
var live = {instance: null};
var markerSeq = 0;

function shouldAutoHideUnnested(looseCount, nestedRoots) {
  return looseCount > UNNESTED_AUTO_HIDE && nestedRoots >= 1;
}

function nestingEdges(proj, mode) {
  var kinds = mode === 'taxonomy' ? {taxonomy: 1} : {contains: 1, owns: 1};
  return proj.edges.filter(function (e) { return kinds[e.kind] && e.from !== e.to; });
}

function buildForest(m, proj, mode, showLoose) {
  var nodes = new Map(), used = new Set();
  var include = function (e) { return e && !e.is_stub && !proj.hidden.has(e.qid); };
  m.entities.forEach(function (e) {
    if (include(e)) nodes.set(e.qid, {id: e.qid, qid: e.qid, label: e.canonical_name || e.slug, e: e, kind: L.kindOf(e), children: [], parent: null});
  });
  function group(id, label, kind) { return {id: id, qid: null, label: label, kind: kind || 'group', children: [], parent: null, synthetic: true}; }
  function ancestorOf(a, b) { for (var p = b; p; p = p.parent) if (p === a) return true; return false; }
  var roots = [];
  if (mode === 'type') {
    var byMeta = new Map();
    nodes.forEach(function (n) {
      var mk = n.e.meta_kind || 'entity';
      if (!byMeta.has(mk)) byMeta.set(mk, new Map());
      var t = n.e.type || mk;
      var bt = byMeta.get(mk);
      if (!bt.has(t)) bt.set(t, []);
      bt.get(t).push(n);
    });
    Array.from(byMeta.keys()).sort().forEach(function (mk) {
      var g = group('meta:' + mk, mk, 'meta k-' + L.kindOf({meta_kind: mk}));
      var types = byMeta.get(mk);
      var keys = Array.from(types.keys()).sort();
      if (keys.length === 1) types.get(keys[0]).forEach(function (n) { n.parent = g; g.children.push(n); });
      else keys.forEach(function (t) {
        var tg = group('type:' + mk + ':' + t, t, 'type');
        tg.parent = g;
        g.children.push(tg);
        types.get(t).forEach(function (n) { n.parent = tg; tg.children.push(n); });
      });
      roots.push(g);
    });
    return {roots: roots, nodes: nodes, used: used, looseCount: 0, nestedRoots: roots.length, showLoose: true};
  }
  var edges = nestingEdges(proj, mode).slice().sort(function (a, b) {
    return (R.KIND_RANK[a.kind] - R.KIND_RANK[b.kind]) || (a.id < b.id ? -1 : a.id > b.id ? 1 : 0);
  });
  edges.forEach(function (e) {
    var p = nodes.get(R.outerOf(e)), c = nodes.get(R.innerOf(e));
    if (!p || !c || c.parent || ancestorOf(c, p)) return;
    c.parent = p;
    p.children.push(c);
    c.via = e;
    used.add(e.id);
  });
  var looseList = [];
  nodes.forEach(function (n) {
    if (n.parent) return;
    if (n.children.length) { roots.push(n); return; }
    looseList.push(n);
  });
  var nestedRoots = roots.length;
  var looseCount = looseList.length;
  var actualShowLoose = (showLoose === null || showLoose === undefined)
    ? !shouldAutoHideUnnested(looseCount, nestedRoots)
    : !!showLoose;
  if (actualShowLoose && looseCount) {
    var byType = looseCount > UNNESTED_AUTO_HIDE;
    var loose = new Map();
    looseList.forEach(function (n) {
      var mk = n.e.meta_kind || 'entity';
      var t = byType && n.e.type ? n.e.type : null;
      var key = t ? ('type:' + t) : ('meta:' + mk);
      var entry = loose.get(key);
      if (!entry) {
        loose.set(key, entry = {
          id: 'loose:' + (t || mk),
          label: 'Unnested ' + (t || mk),
          kind: 'loose k-' + L.kindOf({meta_kind: mk}),
          items: []
        });
      }
      entry.items.push(n);
    });
    Array.from(loose.values()).sort(function (a, b) {
      return a.label < b.label ? -1 : a.label > b.label ? 1 : 0;
    }).forEach(function (entry) {
      var g = group(entry.id, entry.label, entry.kind);
      entry.items.forEach(function (n) { n.parent = g; g.children.push(n); });
      roots.push(g);
    });
  }
  return {roots: roots, nodes: nodes, used: used, looseCount: looseCount, nestedRoots: nestedRoots, showLoose: actualShowLoose};
}

function countLeaves(n) {
  if (n.leafCount !== undefined) return n.leafCount;
  var c = 0;
  n.children.forEach(function (k) { c += 1 + (k.children.length ? countLeaves(k) : 0) - (k.synthetic ? 1 : 0); });
  n.leafCount = c;
  return c;
}

function sortChildren(n) {
  n.children.sort(function (a, b) {
    var ca = a.children.length ? 1 : 0, cb = b.children.length ? 1 : 0;
    if (ca !== cb) return cb - ca;
    return a.label.toLowerCase() < b.label.toLowerCase() ? -1 : 1;
  });
  n.children.forEach(sortChildren);
}

function shelf(items, targetW, gap) {
  var x = 0, y = 0, rowH = 0, maxW = 0;
  items.forEach(function (it) {
    if (x > 0 && x + it.w > targetW) { y += rowH + gap; x = 0; rowH = 0; }
    it.rx = x; it.ry = y;
    x += it.w + gap;
    rowH = Math.max(rowH, it.h);
    maxW = Math.max(maxW, x - gap);
  });
  return {w: maxW, h: items.length ? y + rowH : 0};
}

function measure(n) {
  if (!n.children.length) {
    n.w = Math.max(LEAF_MINW, Math.min(LEAF_MAXW, n.label.length * CHAR_W + 22));
    n.h = LEAF_H;
    return;
  }
  n.children.forEach(measure);
  var headW = n.label.length * 7.2 + 64;
  var area = 0, widest = 0;
  n.children.forEach(function (c) { area += (c.w + GAP) * (c.h + GAP); widest = Math.max(widest, c.w); });
  var target = Math.max(headW - 2 * PAD, widest, Math.sqrt(area) * 1.35);
  var s = shelf(n.children, target, GAP);
  n.w = Math.max(headW, s.w + 2 * PAD);
  n.h = HEAD_H + PAD + s.h + PAD;
}

function place(n, x, y, depth) {
  n.x = x; n.y = y; n.depth = depth;
  n.children.forEach(function (c) { place(c, x + PAD + c.rx, y + HEAD_H + PAD + c.ry, depth + 1); });
}

function borderPoint(b, tx, ty) {
  var cx = b.x + b.w / 2, cy = b.y + b.h / 2, dx = tx - cx, dy = ty - cy;
  if (!dx && !dy) return {x: cx, y: cy};
  var sx = dx ? (b.w / 2) / Math.abs(dx) : Infinity, sy = dy ? (b.h / 2) / Math.abs(dy) : Infinity;
  var k = Math.min(sx, sy);
  return {x: cx + dx * k, y: cy + dy * k};
}

function mountContainment(el, ctx) {
  var m = ctx.model;
  var mid = 'ct-mk-' + (++markerSeq);
  var proj = R.project(m);
  var prefKey = L.storageKey(VIEW, ctx.cluster, 'prefs');
  var prefs = Object.assign({mode: null, arrows: 'selected', loose: null}, d.storeJson(prefKey) || {});
  var forest = null, selected = null, hovered = null, allCross = [], hits = [], hitIdx = -1, banner = null, lastBox = null;
  var boxEls = new Map();

  function autoMode() {
    var nest = nestingEdges(proj, 'contain');
    var inner = new Set(nest.map(function (e) { return R.innerOf(e); }));
    var total = 0;
    m.entities.forEach(function (e) { if (!e.is_stub && !proj.hidden.has(e.qid)) total++; });
    var share = total ? inner.size / total : 0;
    var hasLargeHierarchy = total > UNNESTED_AUTO_HIDE && inner.size >= FALLBACK_MIN_EDGES;
    if (nest.length < FALLBACK_MIN_EDGES || (share < FALLBACK_MIN_SHARE && !hasLargeHierarchy)) {
      banner = 'This cluster has ' + nest.length + ' containment/ownership edge' + (nest.length === 1 ? '' : 's') + ', nesting ' + inner.size +
        ' of ' + total + ' entities (' + Math.round(share * 100) + '%), so the boxes are grouped by type / meta-kind. ' +
        'Choose "Containment & Ownership" to nest them anyway.';
      return 'type';
    }
    return 'contain';
  }

  var mode = prefs.mode || autoMode();

  var svg = d.svg('svg', {'class': 'ctsvg', role: 'img', 'aria-label': 'Containment diagram of ' + m.id, preserveAspectRatio: 'xMidYMid meet'});
  var gBoxes = d.svg('g', {'class': 'ct-boxes'}), gArrows = d.svg('g', {'class': 'ct-arrows'}), gPills = d.svg('g', {'class': 'ct-pills'});
  d.add(svg, d.svg('defs', null, R.edgeMarkers(mid)), gBoxes, gArrows, gPills);
  var pz = L.panZoom(svg, {
    maxFitScale: 1.4,
    isBackground: function (t) { return !t.closest('.ct-leaf') && !t.closest('.ct-head') && !t.closest('.sem-pill'); },
    onBackgroundClick: function (ev) { if (!(ev.target.closest && ev.target.closest('.ct-box'))) select(null); }
  });
  var down = null;
  svg.addEventListener('pointerdown', function (ev) { down = {x: ev.clientX, y: ev.clientY}; }, true);
  svg.addEventListener('click', function (ev) {
    if (down && Math.abs(ev.clientX - down.x) + Math.abs(ev.clientY - down.y) > 4) { ev.stopPropagation(); ev.preventDefault(); }
  }, true);

  var info = h('div', {'class': 'ct-banner', role: 'status', hidden: true});
  var strip = h('div', {'class': 'ct-strip', hidden: true, 'aria-live': 'polite'});
  var badge = h('span', {'class': 'ct-badge mut'});
  var empty = h('div', {'class': 'ct-empty mut', hidden: true});

  function save() { d.storeJson(prefKey, prefs); }

  var modeSel = d.select(MODES, mode, {'aria-label': 'Grouping', onchange: function (ev) {
    mode = ev.target.value; prefs.mode = mode; banner = null; save(); rebuild(true);
  }});
  var arrowSel = d.select([['selected', 'Selected + hover'], ['all', 'All'], ['off', 'Off']], prefs.arrows, {'aria-label': 'Cross-cutting relations',
    onchange: function (ev) { prefs.arrows = ev.target.value; save(); drawArrows(); }});
  var looseCb = h('input', {type: 'checkbox', checked: prefs.loose !== false, onchange: function () { prefs.loose = looseCb.checked; save(); rebuild(true); }});
  var looseLabel = h('span', {'class': 'ct-loose-lbl'}, ' unnested');
  var search = h('input', {type: 'search', size: 18, placeholder: 'filter / highlight…', 'aria-label': 'Filter boxes'});
  search.addEventListener('input', d.debounce(function () { runSearch(); }, 150));
  search.addEventListener('keydown', function (ev) {
    if (ev.key !== 'Enter') return;
    ev.preventDefault();
    if (!hits.length) { Cart.toast('No match', search.value, 'warn'); return; }
    hitIdx = (hitIdx + 1) % hits.length;
    select(hits[hitIdx], {center: true});
  });

  var controls = h('div', {'class': 'bar ct-controls'},
    d.field('Group', modeSel), d.field('Relations', arrowSel),
    h('label', {'class': 'field', title: 'Show entities that are not nested in any container'}, looseCb, looseLabel),
    search,
    d.button('−', function () { pz.zoom(1.25); }, {'aria-label': 'Zoom out'}),
    d.button('+', function () { pz.zoom(0.8); }, {'aria-label': 'Zoom in'}),
    d.button('Fit', function () { fit(true); }),
    d.button('PNG', function () { L.exportPng(svg, m.id + '-containment.png', 2).catch(function (e) { Cart.toast('Export failed', d.fail(e), 'bad'); }); }),
    d.button('SVG', function () { L.exportSvg(svg, m.id + '-containment.svg'); }),
    badge);

  d.replace(el, h('div', {'class': 'containmentview'}, controls, info, h('div', {'class': 'ct-stage'}, svg, empty), strip));

  function boxEl(n) {
    var isLeaf = !n.children.length;
    var cls = 'ct-box ' + (isLeaf ? 'ct-leaf' : 'ct-cont') + ' depth-' + Math.min(n.depth, 5) + ' k-' + n.kind + (n.synthetic ? ' ct-syn' : '');
    var g = n.qid ? P(n.qid, 'entity', {svg: true, tag: 'g', 'class': cls}) : d.svg('g', {'class': cls});
    g.setAttribute('data-id', n.id);
    if (isLeaf) {
      var meta = n.e ? [n.e.meta_kind, n.e.type && n.e.type !== n.e.meta_kind ? n.e.type : ''].filter(Boolean).join(' · ') : '';
      d.add(g, d.svg('rect', {x: n.x, y: n.y, width: n.w, height: n.h, rx: 4, ry: 4, 'class': 'ct-rect'}),
        d.svg('rect', {x: n.x, y: n.y, width: 4, height: n.h, 'class': 'ct-band'}),
        d.svg('text', {x: n.x + 11, y: n.y + 17, 'class': 'ct-name'}, R.clip(n.label, Math.floor((n.w - 18) / CHAR_W))),
        d.svg('text', {x: n.x + 11, y: n.y + 31, 'class': 'ct-meta'}, R.clip(meta, Math.floor((n.w - 18) / 6))));
    } else {
      var count = String(countLeaves(n));
      var bw = count.length * 7 + 12;
      d.add(g, d.svg('rect', {x: n.x, y: n.y, width: n.w, height: n.h, rx: 6, ry: 6, 'class': 'ct-rect'}),
        d.svg('g', {'class': 'ct-head'},
          d.svg('rect', {x: n.x, y: n.y, width: n.w, height: HEAD_H, rx: 6, ry: 6, 'class': 'ct-hbar'}),
          d.svg('rect', {x: n.x, y: n.y + HEAD_H - 6, width: n.w, height: 6, 'class': 'ct-hbar ct-hfill'}),
          d.svg('text', {x: n.x + 10, y: n.y + 16, 'class': 'ct-hname'}, R.clip(n.label, Math.floor((n.w - bw - 24) / 7.2))),
          d.svg('rect', {x: n.x + n.w - bw - 6, y: n.y + 5, width: bw, height: 14, rx: 7, ry: 7, 'class': 'ct-count'}),
          d.svg('text', {x: n.x + n.w - 6 - bw / 2, y: n.y + 15.5, 'text-anchor': 'middle', 'class': 'ct-ctext'}, count)));
    }
    boxEls.set(n.id, g);
    return g;
  }

  function syncLooseToggle() {
    if (!forest) return;
    looseCb.checked = !!forest.showLoose;
    looseCb.disabled = mode === 'type';
    if (mode === 'type' || !forest.looseCount) {
      d.replace(looseLabel, ' unnested');
    } else if (!forest.showLoose) {
      d.replace(looseLabel, ' unnested (' + forest.looseCount.toLocaleString() + ' hidden)');
    } else {
      d.replace(looseLabel, ' unnested (' + forest.looseCount.toLocaleString() + ')');
    }
  }

  function rebuild(refit) {
    proj = R.project(m);
    forest = buildForest(m, proj, mode, prefs.loose);
    syncLooseToggle();
    d.clear(gBoxes); boxEls = new Map();
    info.hidden = !(banner && mode === 'type');
    d.replace(info, banner || '');
    var roots = forest.roots;
    if (!roots.length) {
      empty.hidden = false;
      d.replace(empty, m.entities.size ? 'Nothing to nest in this grouping. Turn on "unnested" or choose another grouping.' : 'This cluster has no entities yet.');
      d.clear(gArrows); d.clear(gPills);
      lastBox = null;
      updateBadge();
      return;
    }
    empty.hidden = true;
    roots.forEach(function (r) { sortChildren(r); measure(r); });
    roots.sort(function (a, b) {
      if (!!a.synthetic !== !!b.synthetic && mode === 'contain') return a.synthetic ? 1 : -1;
      return b.w * b.h - a.w * a.h;
    });
    var area = 0;
    roots.forEach(function (r) { area += (r.w + TOP_GAP) * (r.h + TOP_GAP); });
    var widest = Math.max.apply(null, roots.map(function (r) { return r.w; }));
    var s = shelf(roots, Math.max(widest, Math.sqrt(area) * 1.7), TOP_GAP);
    roots.forEach(function (r) { place(r, r.rx, r.ry, 0); });
    function emit(n) { gBoxes.appendChild(boxEl(n)); n.children.forEach(emit); }
    roots.forEach(emit);
    lastBox = {x: -10, y: -10, w: s.w + 20, h: s.h + 20};
    if (selected && !boxEls.has(selected)) selected = null;
    if (hovered && !boxEls.has(hovered)) hovered = null;
    allCross = crossEdges();
    applyClasses();
    drawArrows();
    updateBadge();
    if (refit) fit(false);
  }

  function updateBadge() {
    var nested = 0;
    if (forest) forest.nodes.forEach(function (n) { if (n.parent && !n.parent.synthetic) nested++; });
    var total = forest ? forest.nodes.size : 0;
    var hidden = forest && !forest.showLoose ? forest.looseCount : 0;
    var shown = total - hidden;
    d.replace(badge, (hidden ? shown + ' / ' + total : String(total)) + ' entities · ' +
      (mode === 'type' ? 'grouped by type' : nested + ' nested via ' + (forest ? forest.used.size : 0) + ' edges'));
  }

  function fit(user) { if (lastBox) pz.fit(lastBox, 20, user); }

  function crossEdges() {
    if (!forest) return [];
    return proj.edges.filter(function (e) {
      if (forest.used.has(e.id) || e.from === e.to) return false;
      var a = forest.nodes.get(e.from), b = forest.nodes.get(e.to);
      if (!a || !b || !boxEls.has(a.id) || !boxEls.has(b.id)) return false;
      for (var p = a.parent; p; p = p.parent) if (p === b) return false;
      for (var q = b.parent; q; q = q.parent) if (q === a) return false;
      return true;
    });
  }

  function drawArrows() {
    d.clear(gArrows); d.clear(gPills);
    if (!forest || prefs.arrows === 'off') return;
    var activeHover = hovered && hovered !== selected ? hovered : null;
    var list = allCross;
    if (prefs.arrows === 'selected') {
      if (!selected && !activeHover) return;
      list = list.filter(function (e) {
        return (selected && (e.from === selected || e.to === selected)) ||
          (activeHover && (e.from === activeHover || e.to === activeHover));
      });
    } else if (list.length > ALL_ARROWS_MAX) {
      list = list.slice(0, ALL_ARROWS_MAX);
    }
    var pills = prefs.arrows === 'selected' || list.length <= ALL_PILLS_MAX;
    var pairCount = new Map();
    // Draw selected-only edges first, then hovered edges on top so hover links read crisply.
    var ordered = activeHover ? list.slice().sort(function (a, b) {
      var ah = (a.from === activeHover || a.to === activeHover) ? 1 : 0;
      var bh = (b.from === activeHover || b.to === activeHover) ? 1 : 0;
      return ah - bh;
    }) : list;
    ordered.forEach(function (e) {
      var a = forest.nodes.get(e.from), b = forest.nodes.get(e.to);
      var key = R.pairKey(e.from, e.to), k = pairCount.get(key) || 0;
      pairCount.set(key, k + 1);
      var isSel = !!(selected && (e.from === selected || e.to === selected));
      var isHov = !!(activeHover && (e.from === activeHover || e.to === activeHover));
      var hovOnly = isHov && !isSel;
      var selMuted = activeHover && isSel && !isHov;
      var ac = {x: a.x + a.w / 2, y: a.y + a.h / 2}, bc = {x: b.x + b.w / 2, y: b.y + b.h / 2};
      var p0 = borderPoint(a, bc.x, bc.y), p1 = borderPoint(b, ac.x, ac.y);
      var dx = p1.x - p0.x, dy = p1.y - p0.y, len = Math.sqrt(dx * dx + dy * dy) || 1;
      var bend = (0.18 + 0.12 * k) * len * (e.from < e.to ? 1 : -1);
      var cx = (p0.x + p1.x) / 2 - dy / len * bend, cy = (p0.y + p1.y) / 2 + dx / len * bend;
      var aCls = 'ct-arrow sem-edge rk-' + e.kind + (isHov ? ' ct-hov' : '') + (hovOnly ? ' ct-hov-only' : '') + (selMuted ? ' ct-sel-muted' : '');
      var path = P(e, 'semantic-edge', {svg: true, tag: 'path', 'class': aCls});
      path.setAttribute('d', 'M' + p0.x.toFixed(1) + ',' + p0.y.toFixed(1) + 'Q' + cx.toFixed(1) + ',' + cy.toFixed(1) + ' ' + p1.x.toFixed(1) + ',' + p1.y.toFixed(1));
      R.markEdge(path, mid, e.kind);
      gArrows.appendChild(path);
      if (!pills && !isHov) return;
      var pCls = 'ct-pill' + (isHov ? ' ct-hov' : '') + (hovOnly ? ' ct-hov-only' : '') + (selMuted ? ' ct-sel-muted' : '');
      var pg = P(e, 'semantic-edge', {svg: true, tag: 'g', 'class': pCls});
      R.pill(R.clip(e.label, 30), e.kind, pg);
      var focusId = isHov ? activeHover : selected;
      var t = focusId ? (e.from === focusId ? 0.66 : 0.34) : 0.5, u = 1 - t;
      pg.setAttribute('transform', 'translate(' + (u * u * p0.x + 2 * u * t * cx + t * t * p1.x).toFixed(1) + ',' +
        (u * u * p0.y + 2 * u * t * cy + t * t * p1.y).toFixed(1) + ')');
      gPills.appendChild(pg);
    });
  }

  function applyClasses() {
    var hitSet = new Set(hits);
    var near = new Set(), hovNear = new Set();
    var activeHover = hovered && hovered !== selected ? hovered : null;
    if (selected || activeHover) {
      allCross.forEach(function (e) {
        if (selected) { if (e.from === selected) near.add(e.to); if (e.to === selected) near.add(e.from); }
        if (activeHover) { if (e.from === activeHover) hovNear.add(e.to); if (e.to === activeHover) hovNear.add(e.from); }
      });
    }
    var filtering = !!search.value.trim();
    boxEls.forEach(function (g, id) {
      var n = forest.nodes.get(id);
      g.classList.toggle('sel', id === selected);
      g.classList.toggle('hov', id === activeHover);
      g.classList.toggle('near', near.has(id));
      g.classList.toggle('hov-near', hovNear.has(id));
      g.classList.toggle('hit', hitSet.has(id));
      g.classList.toggle('miss', filtering && !!n && !n.children.length && !hitSet.has(id));
    });
  }

  function setHover(q) {
    var next = q && forest && forest.nodes.has(q) ? q : null;
    if (next === hovered) return;
    hovered = next;
    applyClasses();
    drawArrows();
  }

  gBoxes.addEventListener('pointerover', function (ev) {
    var box = ev.target && ev.target.closest ? ev.target.closest('.ct-box') : null;
    var id = box ? box.getAttribute('data-id') : null;
    setHover(id && forest && forest.nodes.has(id) ? id : null);
  });
  svg.addEventListener('pointerleave', function () { setHover(null); });
  svg.addEventListener('pointerover', function (ev) {
    if (ev.target === svg) setHover(null);
  });

  function runSearch() {
    var v = search.value.trim().toLowerCase();
    hits = []; hitIdx = -1;
    if (v && forest) forest.nodes.forEach(function (n) {
      if (boxEls.has(n.id) && (n.label.toLowerCase().indexOf(v) >= 0 || n.qid.toLowerCase().indexOf(v) >= 0)) hits.push(n.id);
    });
    applyClasses();
    d.replace(badge, v ? hits.length + ' match(es); Enter jumps' : '');
    if (!v) updateBadge();
  }

  function ancestors(n) {
    var out = [];
    for (var p = n.parent; p; p = p.parent) out.unshift(p);
    return out;
  }

  function renderStrip() {
    if (!selected || !forest.nodes.has(selected)) { strip.hidden = true; return; }
    var n = forest.nodes.get(selected);
    var rels = allCross.filter(function (e) { return e.from === selected || e.to === selected; });
    strip.hidden = false;
    d.replace(strip,
      h('div', {'class': 'ct-shead'},
        h('strong', null, P(selected, 'entity')), ' ', h('span', {'class': 'meta meta-' + n.kind}, n.e ? n.e.meta_kind || n.kind : n.kind),
        h('span', {'class': 'ct-path mut'}, ancestors(n).map(function (a) { return [a.qid ? P(a.qid, 'entity') : a.label, ' › ']; }), n.label),
        n.children.length ? h('span', {'class': 'mut'}, ' · contains ' + countLeaves(n)) : null,
        h('span', {'class': 'ct-sacts'}, L.navButtons(ctx, selected, 'entity', ['compass', 'inspector', 'graph'])),
        d.button('×', function () { select(null); }, {'class': 'act ct-x', 'aria-label': 'Clear selection'})),
      n.via ? h('div', {'class': 'ct-via mut'}, 'nested by ', P(n.via, 'semantic-edge', {label: m.label(n.via.from) + ' —' + n.via.label + '→ ' + m.label(n.via.to)})) : null,
      rels.length ? h('ul', {'class': 'plain ct-rels'}, rels.slice(0, 40).map(function (e) {
        return h('li', null, h('span', {'class': 'ct-rk rk-' + e.kind}, R.KIND_META[e.kind].glyph), ' ', P(e.from, 'entity'), ' ',
          P(e, 'semantic-edge', {label: '—' + e.label + '→', 'class': 'ct-verb'}), ' ', P(e.to, 'entity'));
      }), rels.length > 40 ? h('li', {'class': 'mut'}, '… ' + (rels.length - 40) + ' more') : null)
        : h('p', {'class': 'mut'}, 'No cross-boundary relations.'));
  }

  function select(q, opts) {
    opts = opts || {};
    selected = q && forest && forest.nodes.has(q) && boxEls.has(q) ? q : null;
    applyClasses();
    drawArrows();
    renderStrip();
    if (selected && opts.center) {
      var n = forest.nodes.get(selected);
      pz.centerOn(n.x + n.w / 2, n.y + n.h / 2, Math.min(pz.get().w, Math.max(900, n.w * 2.5)), true);
    }
    if (selected && !opts.silent) ctx.setFocus(selected, 'entity');
  }

  function selectEdge(e) {
    if (e.from === selected || e.to === selected) { renderStrip(); return; }
    select(e.from, {center: true});
  }

  rebuild(true);
  var fitRaf = requestAnimationFrame(function () { fitRaf = null; fit(false); });
  if (ctx.focus && Cart.presentation.isa(ctx.focus.type, 'entity') && boxEls.has(ctx.focus.obj)) select(ctx.focus.obj, {center: true, silent: true});

  var api = {
    has: function (q) { return !!(forest && forest.nodes.has(q) && boxEls.has(q)); },
    select: function (q) { select(q); },
    edge: selectEdge,
    selected: function () { return selected; }
  };
  live.instance = api;

  return {
    focus: function (obj, type) {
      if (Cart.presentation.isa(type, 'entity') && forest && forest.nodes.has(obj)) select(obj, {center: true, silent: true});
    },
    refresh: function (nm) { m = nm; rebuild(false); renderStrip(); },
    unmount: function () {
      if (fitRaf !== null && typeof cancelAnimationFrame === 'function') { cancelAnimationFrame(fitRaf); fitRaf = null; }
      pz.destroy();
      if (live.instance === api) live.instance = null;
    }
  };
}

L.containment = {
  UNNESTED_AUTO_HIDE: UNNESTED_AUTO_HIDE,
  shouldAutoHideUnnested: shouldAutoHideUnnested,
  buildForest: buildForest
};

L.registerView({
  id: VIEW, label: 'Containment', group: 'explore', order: 36, needs: ['jsonl'],
  mount: mountContainment
});

function inBoxes(ctx) { return ctx.view === VIEW && !!live.instance; }

Cart.translator({name: 'Select box', from: 'entity', gesture: 'left', view: VIEW, priority: 5,
  test: function (q, ctx) { return inBoxes(ctx) && live.instance.has(q) && live.instance.selected() !== q; },
  doc: function (q) { return 'Select ' + Cart.presentation.describe(q, 'entity') + ' and show its cross-boundary relations'; },
  run: function (q) { live.instance.select(q); }});
Cart.translator({name: 'Show relation', from: 'semantic-edge', gesture: 'left', view: VIEW, priority: 6,
  test: function (e, ctx) { return inBoxes(ctx); },
  run: function (e) { live.instance.edge(e); }});
Cart.translator({name: 'Show in Containment', from: 'entity', view: VIEW, priority: 0,
  test: function (q, ctx) { return ctx.view !== VIEW; },
  run: function (q, ctx) { ctx.navigate(VIEW, q, 'entity'); }});
