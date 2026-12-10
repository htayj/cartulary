'use strict';
var d = Cart.dom, h = d.h;

var types = new Map();
var translators = [];
var objects = new WeakMap();
var contexts = [];
var docEl = null;
var defaultDoc = '';
var menuEl = null;
var typeoutEl = null;

function defineType(name, spec) {
  spec = spec || {};
  types.set(name, {name: name, supertypes: spec.supertypes || [], describe: spec.describe || function (o) { return String(o); }});
}

function lineage(type) {
  var out = [], queue = [type];
  while (queue.length) {
    var t = queue.shift();
    if (out.indexOf(t) >= 0) continue;
    out.push(t);
    var spec = types.get(t);
    if (spec) queue = queue.concat(spec.supertypes);
  }
  return out;
}

function isa(type, ancestor) { return lineage(type).indexOf(ancestor) >= 0; }

function model() { return Cart.state && Cart.state.model; }

function describe(obj, type) {
  var spec = types.get(type);
  return spec ? spec.describe(obj) : String(obj);
}

function refineType(obj, type) {
  if (type === 'entity') {
    var m = model(), e = m && m.entity(obj);
    if (e && e.is_stub) return 'stub';
  }
  return type;
}

function present(obj, type, opts) {
  opts = opts || {};
  type = refineType(obj, type);
  var tag = opts.tag || 'span';
  var cls = 'pres pres-' + type + (opts['class'] ? ' ' + opts['class'] : '');
  var el = opts.svg ? d.svg(tag, {'class': cls, tabindex: '0', 'data-ptype': type})
    : h(tag, {'class': cls, tabindex: '0', 'data-ptype': type, title: opts.title || null});
  objects.set(el, {obj: obj, type: type, opts: opts, el: el});
  if (!opts.svg) d.add(el, opts.label !== undefined ? opts.label : describe(obj, type));
  else if (opts.label !== undefined) d.add(el, opts.label);
  if (contexts.length && accepts(contexts[contexts.length - 1], type)) el.classList.add('acceptable');
  return el;
}

function presentationOf(el) { return objects.get(el) || null; }

function translator(t) {
  if (!t || !t.name || !t.from) throw new Error('translator needs name and from');
  translators.push(Object.assign({gesture: 'menu', priority: 0, test: function () { return true; }}, t));
}

function viewEnabled(id) { return !id || !Cart.shell || Cart.shell.isEnabled(id); }

function applicable(p, gesture, ctx) {
  var lin = lineage(p.type);
  return translators.filter(function (t) {
    if (lin.indexOf(t.from) < 0) return false;
    if (gesture && t.gesture !== gesture) return false;
    if (!viewEnabled(t.view)) return false;
    try { return !!t.test(p.obj, ctx, p); } catch (e) { return false; }
  }).sort(function (a, b) {
    var da = lin.indexOf(a.from), db = lin.indexOf(b.from);
    return (b.priority - a.priority) || (da - db);
  });
}

function ctxFor(el) {
  var pane = el.closest ? el.closest('[data-view]') : null;
  var viewId = pane ? pane.getAttribute('data-view') : null;
  return Cart.shell && Cart.shell.ctxFor ? Cart.shell.ctxFor(viewId) : {view: viewId};
}

function docOf(t, p) {
  try { return typeof t.doc === 'function' ? t.doc(p.obj, p) : (t.doc || t.name); } catch (e) { return t.name; }
}

function runTranslator(t, p, ctx) {
  closeMenu();
  try {
    var r = t.run(p.obj, ctx, p);
    if (r && r.catch) r.catch(function (e) { if (!e.reported && Cart.toast) Cart.toast('Error: ' + t.name, d.fail(e), 'bad'); });
  } catch (e) {
    if (Cart.toast) Cart.toast('Error: ' + t.name, d.fail(e), 'bad');
  }
}

function accepts(c, type) { return c.accepting.some(function (a) { return isa(type, a); }); }

function setDoc(s) { if (docEl) d.replace(docEl, s || defaultDoc); }

function docFor(el) {
  var p = presentationOf(el);
  if (!p) return '';
  var top = contexts[contexts.length - 1];
  if (top && accepts(top, p.type)) return 'L: ' + (top.prompt || 'Accept') + ' ' + describe(p.obj, p.type) + '   Esc: cancel';
  var ctx = ctxFor(el);
  var parts = [];
  var l = applicable(p, 'left', ctx)[0], mid = applicable(p, 'middle', ctx)[0];
  var all = applicable(p, null, ctx);
  if (l) parts.push('L: ' + docOf(l, p));
  if (mid) parts.push('M: ' + docOf(mid, p));
  parts.push('R: menu (' + all.length + ')');
  var extra = p.opts && p.opts.precis ? p.opts.precis : '';
  if (!extra && isa(p.type, 'entity')) {
    var m = model(), e = m && m.entity(p.obj);
    if (e && e.summary) extra = e.summary;
  }
  var head = '[' + p.type + '] ' + describe(p.obj, p.type);
  return head + '   ' + parts.join('   ') + (extra ? '   — ' + extra : '');
}

function closeMenu() {
  if (menuEl && menuEl.parentNode) menuEl.parentNode.removeChild(menuEl);
  if (menuEl && menuEl.returnFocus && document.contains && document.contains(menuEl.returnFocus)) menuEl.returnFocus.focus();
  menuEl = null;
}

function onTypeoutKeydown(ev) {
  if (!typeoutEl) return;
  if (ev.key === 'Escape' || ev.key === ' ' || ev.code === 'Space') {
    ev.preventDefault();
    ev.stopPropagation();
    closeTypeout();
  }
}

function onTypeoutMousedown(ev) {
  if (typeoutEl && typeoutEl.contains && !typeoutEl.contains(ev.target)) {
    closeTypeout();
  }
}

function closeTypeout() {
  document.removeEventListener('keydown', onTypeoutKeydown, true);
  document.removeEventListener('mousedown', onTypeoutMousedown, true);
  if (typeoutEl && typeoutEl.parentNode) typeoutEl.parentNode.removeChild(typeoutEl);
  var ret = typeoutEl && typeoutEl.returnFocus;
  typeoutEl = null;
  if (ret && document.contains && document.contains(ret) && ret.focus) ret.focus();
}

function openTypeout(title, content, anchorEl) {
  closeTypeout();
  closeMenu();
  var prevFocus = document.activeElement;
  var box = h('div', {'class': 'typeout', role: 'dialog', 'aria-label': title, tabindex: '-1'},
    h('div', {'class': 'typeout-head'},
      h('strong', {'class': 'typeout-title'}, title),
      h('span', {'class': 'typeout-hint mut'}, 'Space / Esc to dismiss'),
      h('button', {type: 'button', 'class': 'toast-x typeout-x', 'aria-label': 'Dismiss typeout', onclick: closeTypeout}, '×')),
    h('div', {'class': 'typeout-body'}, content));
  box.returnFocus = prevFocus;
  typeoutEl = box;
  document.body.appendChild(box);
  if (anchorEl && anchorEl.getBoundingClientRect) {
    var r = anchorEl.getBoundingClientRect();
    var vw = typeof window !== 'undefined' && window.innerWidth ? window.innerWidth : 1024;
    var vh = typeof window !== 'undefined' && window.innerHeight ? window.innerHeight : 768;
    var bw = box.offsetWidth || 340;
    var bh = box.offsetHeight || 220;
    var left = Math.max(8, Math.min(r.left || 18, vw - bw - 12));
    var top = Math.max(8, Math.min((r.bottom || 70) + 6, vh - bh - 36));
    box.style.left = left + 'px';
    box.style.top = top + 'px';
  }
  document.addEventListener('keydown', onTypeoutKeydown, true);
  document.addEventListener('mousedown', onTypeoutMousedown, true);
  if (box.focus) box.focus();
  return box;
}

function describePredicateTypeout(slug, anchorEl) {
  var m = model();
  var def = m && m.predicateDef ? m.predicateDef(slug) : null;
  var usage = m && m.byPredicate ? (m.byPredicate.get(slug) || []).length : 0;
  var invs = (def && (def.inverse || def.inverse_slug))
    ? [def.inverse || def.inverse_slug]
    : (m && m.inversePredicates ? m.inversePredicates(slug) : []);
  var rows = [];
  function addRow(k, v) {
    rows.push(h('dt', {'class': 'k'}, k), h('dd', null, v));
  }
  if (!def) {
    addRow('schema', h('span', {'class': 'mut'}, 'Not declared in a predicate-def (inferred from usage)'));
    addRow('usage', usage + ' active fact(s)');
    if (invs.length) addRow('inverse', invs.join(', '));
  } else {
    addRow('cardinality', def.cardinality || '—');
    addRow('value_kind', def.value_kind || '—');
    addRow('literal_datatype', def.literal_datatype || '—');
    addRow('domain_types', def.domain_types && def.domain_types.length ? def.domain_types.join(', ') : '—');
    addRow('range_types', def.range_types && def.range_types.length ? def.range_types.join(', ') : '—');
    addRow('allowed_values', def.allowed_values && def.allowed_values.length ? def.allowed_values.join(', ') : '—');
    addRow('inverse', invs.length ? invs.join(', ') : '—');
    addRow('unique', def.unique === true ? 'true' : (def.unique === false ? 'false' : '—'));
    addRow('read_only', def.read_only === true ? 'true' : (def.read_only === false ? 'false' : '—'));
    addRow('description', def.description || '—');
    addRow('usage', usage + ' active fact(s)');
  }
  var body = h('dl', {'class': 'kv typeout-kv'}, rows);
  return openTypeout('Predicate: ' + slug, body, anchorEl);
}

function openMenu(el, x, y) {
  closeMenu();
  var p = presentationOf(el);
  if (!p) return;
  var ctx = ctxFor(el);
  var items = applicable(p, null, ctx);
  var list = h('div', {'class': 'cmenu', role: 'menu', 'aria-label': 'Operations on ' + describe(p.obj, p.type)});
  d.add(list, h('div', {'class': 'cmenu-title'}, p.type + ': ' + describe(p.obj, p.type)));
  if (!items.length) d.add(list, h('div', {'class': 'cmenu-empty mut'}, 'No operations.'));
  items.forEach(function (t) {
    var g = t.gesture === 'left' ? 'L' : t.gesture === 'middle' ? 'M' : '';
    d.add(list, h('button', {type: 'button', role: 'menuitem', 'class': 'cmenu-item',
      onclick: function () { runTranslator(t, p, ctx); },
      onfocus: function () { setDoc(docOf(t, p)); }},
      h('span', null, t.name), g ? h('span', {'class': 'cmenu-g'}, g) : null));
  });
  list.addEventListener('keydown', function (ev) {
    var btns = Array.prototype.slice.call(list.querySelectorAll('button'));
    var i = btns.indexOf(document.activeElement);
    if (ev.key === 'ArrowDown') { ev.preventDefault(); (btns[i + 1] || btns[0]).focus(); }
    else if (ev.key === 'ArrowUp') { ev.preventDefault(); (btns[i - 1] || btns[btns.length - 1]).focus(); }
    else if (ev.key === 'Escape') { ev.preventDefault(); closeMenu(); }
    else if (ev.key === 'Tab') { closeMenu(); }
  });
  list.returnFocus = el;
  menuEl = list;
  document.body.appendChild(list);
  var r = el.getBoundingClientRect();
  var left = x !== undefined ? x : r.left, top = y !== undefined ? y : r.bottom;
  list.style.left = Math.max(4, Math.min(left, window.innerWidth - list.offsetWidth - 8)) + 'px';
  list.style.top = Math.max(4, Math.min(top, window.innerHeight - list.offsetHeight - 8)) + 'px';
  var first = list.querySelector('button');
  if (first) first.focus();
}

function gesture(el, which) {
  var p = presentationOf(el);
  if (!p) return false;
  var top = contexts[contexts.length - 1];
  if (top && which === 'left') {
    if (accepts(top, p.type)) { popContext(top); top.resolve(p.obj, p.type); return true; }
  }
  var ctx = ctxFor(el);
  var t = applicable(p, which, ctx)[0];
  if (!t && which === 'middle') t = applicable(p, 'left', ctx)[0];
  if (!t) { openMenu(el); return true; }
  runTranslator(t, p, ctx);
  return true;
}

function presAt(target) {
  var el = target && target.closest ? target.closest('.pres') : null;
  return el && objects.has(el) ? el : null;
}

function refreshAcceptable() {
  var top = contexts[contexts.length - 1];
  var all = document.querySelectorAll('.pres');
  for (var i = 0; i < all.length; i++) {
    var p = objects.get(all[i]);
    all[i].classList.toggle('acceptable', !!(top && p && accepts(top, p.type)));
  }
  document.body.classList.toggle('accepting', !!top);
  if (Cart.shell && Cart.shell.renderAccept) Cart.shell.renderAccept(top || null);
}

function pushContext(c) {
  var ctx = Object.assign({prompt: 'Accept'}, c);
  ctx.accepting = [].concat(c.accepting);
  contexts.push(ctx);
  refreshAcceptable();
  setDoc('Accepting ' + ctx.accepting.join('|') + ': click a highlighted presentation. Esc cancels.');
  return ctx;
}

function popContext(c) {
  var target = c || contexts[contexts.length - 1];
  var i = contexts.indexOf(target);
  if (i < 0) return;
  contexts.splice(i, 1);
  refreshAcceptable();
  setDoc('');
  if (!c && target.cancel) target.cancel();
}

function install(docLine, initialDoc) {
  docEl = docLine;
  defaultDoc = initialDoc || '';
  setDoc('');
  document.addEventListener('mousedown', function (ev) {
    if (ev.button === 1 && presAt(ev.target)) ev.preventDefault();
    if (menuEl && !menuEl.contains(ev.target)) closeMenu();
  });
  document.addEventListener('click', function (ev) {
    var el = presAt(ev.target);
    if (!el || ev.button !== 0) return;
    ev.preventDefault();
    gesture(el, ev.shiftKey ? 'middle' : 'left');
  });
  document.addEventListener('auxclick', function (ev) {
    var el = presAt(ev.target);
    if (!el || ev.button !== 1) return;
    ev.preventDefault();
    gesture(el, 'middle');
  });
  document.addEventListener('contextmenu', function (ev) {
    var el = presAt(ev.target);
    if (!el) return;
    ev.preventDefault();
    openMenu(el, ev.clientX, ev.clientY);
  });
  document.addEventListener('keydown', function (ev) {
    if (ev.key === 'Escape') {
      if (menuEl) { closeMenu(); return; }
      if (contexts.length) { popContext(); return; }
    }
    var el = presAt(ev.target);
    if (!el || ev.target !== el) return;
    if (ev.key === 'Enter') { ev.preventDefault(); gesture(el, ev.shiftKey ? 'middle' : 'left'); }
    else if (ev.key === '.' || ev.key === 'ContextMenu' || (ev.key === 'F10' && ev.shiftKey)) { ev.preventDefault(); openMenu(el); }
  });
  document.addEventListener('pointerover', function (ev) {
    var el = presAt(ev.target);
    setDoc(el ? docFor(el) : '');
  });
  document.addEventListener('focusin', function (ev) {
    var el = presAt(ev.target);
    if (el) setDoc(docFor(el));
  });
}

defineType('cluster', {describe: function (id) { return String(id); }});
defineType('entity', {describe: function (qid) { var m = model(); return m ? m.label(qid) : String(qid); }});
defineType('stub', {supertypes: ['entity'], describe: function (qid) { var m = model(); return (m ? m.label(qid) : String(qid)) + ' (stub)'; }});
defineType('fact', {describe: function (f) {
  var m = model();
  var obj = Cart.store && Cart.store.isAbsentFact(f) ? 'none (verified)'
    : (f.object && typeof f.object.entity === 'string' ? (m ? m.label(f.object.entity) : f.object.entity) : d.literalText(f.object && f.object.literal));
  return (m ? m.label(f.subject) : f.subject) + ' ' + f.predicate + ' ' + obj;
}});
defineType('literal', {describe: function (v) { return d.literalText(v); }});
defineType('predicate', {describe: function (s) { return String(s); }});
defineType('type', {describe: function (s) { return String(s); }});
defineType('anchor', {describe: function (a) { return a.title || a.anchor_key; }});
defineType('justification', {describe: function (j) { return 'justification ' + d.shortId(j.id) + ' (' + j.support + (j.rule_name ? ' ' + j.rule_name : '') + ')'; }});
defineType('alignment', {describe: function (a) { var m = model(); return (m ? m.label(a.left) : a.left) + ' ' + a.alignment_rel + ' ' + (m ? m.label(a.right) : a.right); }});
defineType('derivation', {describe: function (dv) { return dv.operator + ' ' + (dv.source_entities || []).join(', '); }});
defineType('finding', {describe: function (f) { return f.kind + ((f.subjects || []).length ? ': ' + f.subjects.join(', ') : ''); }});
defineType('cq', {describe: function (c) { return c.cq_code + ' (' + c.status + ')'; }});
defineType('profile', {describe: function (p) { return p.name + (p.active ? ' (active)' : ''); }});
defineType('view', {describe: function (v) { return String(v); }});

translator({
  name: 'Describe Predicate',
  from: 'predicate',
  gesture: 'middle',
  priority: 10,
  doc: function (slug) { return 'Describe predicate ' + slug + ' (transient typeout)'; },
  run: function (slug, _ctx, p) { return describePredicateTypeout(slug, p && p.el); }
});

Cart.present = present;
Cart.defineType = defineType;
Cart.translator = translator;
Cart.presentation = {
  of: presentationOf, applicable: applicable, isa: isa, lineage: lineage, describe: describe,
  install: install, setDoc: setDoc, openMenu: openMenu, closeMenu: closeMenu, gesture: gesture,
  openTypeout: openTypeout, closeTypeout: closeTypeout, describePredicate: describePredicateTypeout,
  isTypeoutOpen: function () { return !!typeoutEl; },
  setDefaultDoc: function (s) { defaultDoc = s || ''; setDoc(''); }
};
Cart.context = {
  push: pushContext, pop: popContext,
  top: function () { return contexts[contexts.length - 1] || null; },
  accept: function (accepting, prompt) {
    return new Promise(function (resolve, reject) {
      pushContext({accepting: accepting, prompt: prompt, resolve: function (obj, type) { resolve({obj: obj, type: type}); },
        cancel: function () { reject(new Error('cancelled')); }});
    });
  }
};

var PHRASES = {
  'supertype': 'is a kind of', 'root': 'is a root concept', 'identity-basis': 'Identity:', 'lifetime-owner': 'Owned by:',
  'structural-relations': 'Relates to:', 'state-facets': 'Holds state:', 'domain': 'From:', 'range': 'To:',
  'cardinality': 'Cardinality:', 'mutability': 'Mutability:', 'inverse-slug': 'Inverse:', 'applies-to': 'Applies to:',
  'invariant-family': 'Family:', 'statement': 'Statement:', 'typed-inputs': 'Takes:', 'mutates': 'Mutates:',
  'preserves-invariants': 'Preserves:', 'failure-or-edge-cases': 'Fails when:'
};

function factValueNode(f, opts) {
  opts = opts || {};
  if (Cart.store && Cart.store.isAbsentFact(f)) {
    var tip = 'Verified absent' + (f.source_ref ? ' — source: ' + f.source_ref : '');
    var absNode = present(f, 'fact', {label: 'none (verified)', 'class': 'attr-absent', title: tip});
    var absCite = opts.cite ? opts.cite(f) : null;
    return absCite ? h('span', null, absNode, absCite) : absNode;
  }
  var q = f.object && typeof f.object.entity === 'string' ? f.object.entity : null;
  var node = q ? h('strong', null, present(q, 'entity')) : present(f, 'fact', {label: String(f.object.literal), 'class': 'lit'});
  var cite = opts.cite ? opts.cite(f) : null;
  return cite ? h('span', null, node, cite) : node;
}

function stop(facts) {
  var last = facts[facts.length - 1];
  if (!last || !last.object || last.object.absent === true || typeof last.object.entity === 'string') return '.';
  var lit = last.object.literal !== undefined && last.object.literal !== null ? String(last.object.literal) : '';
  return /[.!?]$/.test(lit) ? '' : '.';
}

function joinNodes(nodes) {
  var out = [];
  nodes.forEach(function (n, i) { if (i) out.push(i === nodes.length - 1 ? ' and ' : ', '); out.push(n); });
  return out;
}

function proseFacets(m, qid, opts) {
  opts = opts || {};
  var e = m.entity(qid);
  var out = [];
  var covered = {'anchored-in': 1};
  m.facetStatus(qid).forEach(function (s) {
    s.alternatives.forEach(function (p) { covered[p] = 1; });
    if (s.source === 'schema' && s.duplicatesPillar) return;
    if (!s.satisfied) {
      if (!s.reported) return;
      out.push({facet: s.facet, missing: true, node: present({qid: qid, predicate: s.alternatives[0], cluster: opts.cluster}, 'missing-facet',
        {label: '— ' + s.alternatives.join(' or ').replace(/-/g, ' ') + ' missing —', 'class': 'missing'})});
      return;
    }
    var facts = s.facts.filter(function (f) { return f.predicate === s.via; });
    var node;
    if (s.via === 'root') node = [h('em', null, e ? e.canonical_name || e.slug : qid), ' ' + PHRASES.root + '.'];
    else if (s.via === 'taxonomy-root') node = [h('em', null, e ? e.canonical_name || e.slug : qid), ' is a taxonomy root.'];
    else if (s.via === 'supertype') node = s.verifiedNone
      ? [present(s.via, 'predicate'), ': ', joinNodes(facts.map(function (f) { return factValueNode(f, opts); })), '.']
      : [h('em', null, e ? e.canonical_name || e.slug : qid), ' ' + PHRASES.supertype + ' ', joinNodes(facts.map(function (f) { return factValueNode(f, opts); })), stop(facts)];
    else if (s.via === 'relation-entity') node = [PHRASES['structural-relations'] + ' ', joinNodes(s.relations.map(function (r) {
      var other = r.domain === qid ? r.range : r.domain;
      return h('span', null, typeof other === 'string' ? h('strong', null, present(other, 'entity')) : '?', ' via ', present(r.qid, 'entity'));
    })), '.'];
    else node = [(PHRASES[s.via] || s.via + ':') + ' ', joinNodes(facts.map(function (f) { return factValueNode(f, opts); })), stop(facts)];
    if (s.via === 'structural-relations' && s.relations.length) node.push(' Also via ', joinNodes(s.relations.map(function (r) { return present(r.qid, 'entity'); })), '.');
    out.push({facet: s.facet, missing: false, node: h('span', null, node)});
  });
  var others = new Map();
  m.factsAbout(qid).forEach(function (f) {
    if (covered[f.predicate]) return;
    if (!others.has(f.predicate)) others.set(f.predicate, []);
    others.get(f.predicate).push(f);
  });
  Array.from(others.keys()).sort().forEach(function (p) {
    out.push({facet: p, missing: false, other: true, node: h('span', null, present(p, 'predicate'), ': ',
      joinNodes(others.get(p).map(function (f) { return factValueNode(f, opts); })), stop(others.get(p)))});
  });
  return out;
}

function inferredInverses(m, qid, opts) {
  opts = opts || {};
  var inferred = opts.inferred || (m && m.inferredInverseFacts ? m.inferredInverseFacts(qid) : []);
  if (!inferred.length) return null;
  var limit = opts.limit || 12;
  var groups = new Map();
  inferred.forEach(function (it) {
    var list = groups.get(it.predicate);
    if (!list) groups.set(it.predicate, list = []);
    list.push(it);
  });
  var queryAvail = opts.queryEnabled !== undefined
    ? !!opts.queryEnabled
    : (!Cart.shell || !Cart.shell.isEnabled || Cart.shell.isEnabled('query'));
  var nav = opts.navigate || (Cart.shell && Cart.shell.navigate);
  var e = m.entity(qid);
  var targetVal = (e && e.slug && String(qid).indexOf(m.id + '#') === 0) ? e.slug : qid;
  var cluster = opts.cluster || m.id;
  function openQuery(srcPred) {
    if (!nav || !srcPred) return;
    var qs = 'w=' + encodeURIComponent(srcPred) + ':equals:' + encodeURIComponent(targetVal);
    nav('query', null, null, {cluster: cluster, clearFocus: true, query: qs});
  }
  var preds = Array.from(groups.keys()).sort();
  var isTable = opts.layout === 'table';
  var entries = preds.map(function (pred) {
    var items = groups.get(pred);
    var srcPreds = [];
    items.forEach(function (it) { if (it.sourcePredicate && srcPreds.indexOf(it.sourcePredicate) < 0) srcPreds.push(it.sourcePredicate); });
    var shown = items.slice(0, limit);
    var vals = [];
    shown.forEach(function (it, i) {
      if (i) vals.push(isTable ? h('span', {'class': 'sep'}, ', ') : ', ');
      if (opts.showHandles) {
        vals.push(h('span', {'class': 'val inferred-val'},
          present(it.target, 'entity'), ' ',
          present(it.sourceFact, 'fact', {label: '•', 'class': 'fact-handle',
            title: 'inferred from ' + m.label(it.target) + ' ' + it.sourcePredicate + ' ' + m.label(qid)})));
      } else {
        vals.push(present(it.target, 'entity'));
      }
    });
    if (items.length > limit) {
      var extra = items.length - limit;
      vals.push(h('span', {'class': isTable ? 'mut inv-more' : 'mut'}, ' … +' + extra + ' more '));
      if (queryAvail && srcPreds.length) {
        vals.push(h('button', {
          type: 'button',
          'class': isTable ? 'linkish inv-query-link' : 'inv-qbtn',
          title: 'Open all ' + items.length + ' entities with ' + srcPreds[0] + ' = ' + m.label(qid) + ' in Query',
          onclick: function () { openQuery(srcPreds[0]); }
        }, '→ open in Query'));
      }
    }
    var badge = h('span', {'class': 'inv-badge mut', title: srcPreds.length ? 'Inferred inverse of ' + srcPreds.join(', ') : 'Inferred inverse'}, '(inverse)');
    if (isTable) {
      return h('tr', {'class': 'inferred-row'},
        h('td', null, present(pred, 'predicate'), ' ', badge),
        h('td', null, h('span', {'class': 'fold'}, vals)));
    }
    return h('div', {'class': 'inv-line'}, present(pred, 'predicate'), ' ', badge, ': ', vals);
  });
  var node = isTable
    ? h('table', {'class': 'grid facts inferred-table'}, h('tbody', null, entries))
    : h('div', {'class': 'ecard-inferred'}, h('div', {'class': 'rp-gh'}, 'Inferred inverses'), entries);
  return {count: inferred.length, node: node};
}

Cart.prose = {facets: proseFacets, value: factValueNode, join: joinNodes, inferredInverses: inferredInverses, PHRASES: PHRASES};
