'use strict';
var d = Cart.dom, h = d.h, P = Cart.present, S = Cart.store;

var MAX_PINNED = 4;
var PAGE = 60;
var live = {instance: null};

function metaBadge(kind) { return h('span', {'class': 'meta meta-' + kind}, kind); }

function predicateChoices(m, e) {
  var seen = {}, out = [];
  function addP(p, group) { if (p && !seen[p]) { seen[p] = 1; out.push({value: p, label: p + (group ? '  · ' + group : '')}); } }
  m.facetStatus(e.qid).forEach(function (s) { s.alternatives.forEach(function (p) { addP(p, s.satisfied ? '' : 'missing'); }); });
  m.expectedPredicates(e.type).forEach(function (p) { addP(p, 'schema'); });
  Array.from(m.preds.keys()).sort().forEach(function (p) { addP(p, ''); });
  return out;
}

function quickAssertBar(m, e, ctx) {
  var choices = predicateChoices(m, e);
  var pred = d.select(choices, choices[0] ? choices[0].value : null, {'aria-label': 'Predicate for ' + m.label(e.qid)});
  var value = h('input', {size: 20, 'aria-label': 'Value', placeholder: 'value'});
  var kindLabel = h('span', {'class': 'mut qa-kind'});
  var accepting = null;
  function kind() {
    var def = m.predicateDef(pred.value);
    return def ? def.value_kind : 'literal';
  }
  function sync() {
    var k = kind();
    d.replace(kindLabel, k);
    value.placeholder = k === 'entity' ? 'click an entity or type a qid' : 'literal value';
  }
  var pick = d.button('pick', function () {
    if (accepting) { Cart.context.pop(accepting); accepting = null; }
    accepting = Cart.context.push({accepting: 'entity', prompt: 'Use as ' + pred.value + ' of ' + m.label(e.qid),
      resolve: function (q) { accepting = null; value.value = q; value.focus(); }, cancel: function () { accepting = null; }});
  }, {title: 'Enter entity accept mode: click any entity presentation'});
  function submit() {
    var v = value.value.trim();
    if (!v) { value.focus(); return; }
    var fact = {subject: e.qid, predicate: pred.value, object: Cart.cmd.objectFor(kind(), v)};
    Cart.cmd.tell(ctx.cluster, [fact], {view: 'cards', label: 'tell ' + pred.value + ' on ' + m.label(e.qid)}).then(function () { value.value = ''; }, function () {});
  }
  value.addEventListener('keydown', function (ev) { if (ev.key === 'Enter') submit(); });
  pred.addEventListener('change', sync);
  sync();
  var bar = h('div', {'class': 'qa'}, pred, ' ', value, ' ', kindLabel, ' ', pick, ' ', d.button('Tell', submit, {'class': 'act primary'}));
  bar.setPredicate = function (p) { pred.value = p; sync(); value.focus(); };
  return bar;
}

function renderCard(m, e, ctx, opts) {
  opts = opts || {};
  var qid = e.qid;
  var findings = m.findingsBySubject.get(qid) || [];
  var disputes = m.disputesOf(qid);
  var incoming = m.byObject.get(qid) || [];
  var anchors = m.anchorsOfEntity(qid);
  var pending = Cart.cmd.pendingFacts(ctx.cluster, qid);
  var prose = Cart.prose.facets(m, qid, {cluster: ctx.cluster});
  var pinned = ctx.selection.has(qid);
  var qa = opts.compact ? null : quickAssertBar(m, e, ctx);
  var card = h('article', {'class': 'ecard' + (e.is_stub ? ' stub' : '') + (findings.length ? ' has-findings' : '') + (pinned ? ' pinned' : ''),
    'data-qid': qid, 'aria-label': 'Card ' + m.label(qid)},
    h('header', {'class': 'ecard-h'},
      h('span', {'class': 'ecard-title'}, P(qid, 'entity')), ' ', metaBadge(e.is_stub ? 'stub' : e.meta_kind),
      e.type ? [' ', P(e.type, 'type', {'class': 'mut'})] : null,
      opts.compact ? null : h('button', {type: 'button', 'class': 'pin', 'aria-pressed': String(pinned), title: pinned ? 'Unpin' : 'Pin to compare',
        onclick: function () { ctx.select(qid, !ctx.selection.has(qid)); }}, pinned ? '◆' : '◇')),
    e.summary ? h('p', {'class': 'ecard-sum'}, e.summary) : null,
    (e.aliases || []).length ? h('p', {'class': 'mut ecard-alias'}, 'aka ' + e.aliases.join(', ')) : null,
    h('div', {'class': 'ecard-prose'}, prose.map(function (s) {
      return h('div', {'class': 'pline' + (s.missing ? ' missing' : '') + (s.other ? ' other' : ''), 'data-facet': s.facet}, s.node);
    })),
    pending.length ? h('div', {'class': 'pline pending'}, 'pending: ', pending.map(function (f, i) {
      return [i ? '; ' : '', f.predicate, ' ', f.object.entity ? P(f.object.entity, 'entity') : d.literalText(f.object.literal)];
    })) : null,
    disputes.length ? h('div', {'class': 'disputes'}, disputes.map(function (dp) {
      return h('div', {'class': 'disputed'}, '⚠ ', dp.predicate, ': ', dp.facts.map(function (f, i) {
        return [i ? ' vs ' : '', Cart.prose.value(f, {}), h('span', {'class': 'mut'}, ' (' + f.status + ')')];
      }));
    })) : null,
    incoming.length && !opts.compact ? h('div', {'class': 'pline links'}, h('span', {'class': 'mut'}, 'Referenced by: '),
      Cart.prose.join(dedupe(incoming.map(function (f) { return f.subject; })).slice(0, 6).map(function (q) { return P(q, 'entity'); })),
      incoming.length > 6 ? h('span', {'class': 'mut'}, ' … ' + (dedupe(incoming.map(function (f) { return f.subject; })).length - 6) + ' more') : null) : null,
    anchors.length ? h('div', {'class': 'pline anchors'}, h('span', {'class': 'mut'}, 'Anchored in: '),
      Cart.prose.join(anchors.map(function (a) { return a.missing ? a.anchor_key : P(a, 'anchor', {label: a.anchor_key}); }))) : null,
    findings.length ? h('div', {'class': 'pline'}, findings.map(function (f) { return [P(f, 'finding', {label: f.kind, 'class': 'pill ' + f.severity}), ' ']; })) : null,
    qa);
  card.qa = qa;
  return card;
}

function dedupe(xs) { var seen = {}; return xs.filter(function (x) { if (seen[x]) return false; seen[x] = 1; return true; }); }

function compareStrip(m, ctx) {
  var pinned = Array.from(ctx.selection).filter(function (q) { return m.entities.has(q); }).slice(0, MAX_PINNED);
  if (!pinned.length) return h('p', {'class': 'mut'}, 'Pin up to ' + MAX_PINNED + ' cards (middle-click, Shift+Enter, or ◇) to compare them facet by facet.');
  var rows = [], seen = {};
  var proses = pinned.map(function (q) { return Cart.prose.facets(m, q, {cluster: ctx.cluster}); });
  proses.forEach(function (list) { list.forEach(function (s) { if (!seen[s.facet]) { seen[s.facet] = 1; rows.push(s.facet); } }); });
  return h('table', {'class': 'compare grid'},
    h('thead', null, h('tr', null, h('th', null, 'facet'), pinned.map(function (q) {
      return h('th', null, P(q, 'entity'), ' ', d.button('×', function () { ctx.select(q, false); }, {'aria-label': 'Unpin ' + m.label(q)}));
    }))),
    h('tbody', null, rows.map(function (facet) {
      var cells = proses.map(function (list) { return list.filter(function (s) { return s.facet === facet; })[0]; });
      var differs = dedupe(cells.map(function (c) { return c ? c.node.textContent : ''; })).length > 1;
      return h('tr', {'class': differs ? 'differs' : null}, h('td', null, facet), cells.map(function (c) {
        return h('td', {'class': c && c.missing ? 'missing' : null}, c ? c.node : h('span', {'class': 'mut'}, 'n/a'));
      }));
    })));
}

Cart.registerView({
  id: 'cards', label: 'Cards', order: 70, needs: ['jsonl'],
  mount: function (el, ctx) {
    var m = ctx.model;
    var saved = d.storeJson('cart.cards.filters') || {};
    var metaSel, typeSel, stubSel, findChk, search, layoutSel;
    var listEl = h('div', {'class': 'cards-list'});
    var stripEl = h('aside', {'class': 'cards-strip', 'aria-label': 'Compare pinned cards'});
    var countEl = h('span', {'class': 'mut'});
    var focusQid = null;

    function buildFilters() {
      var metas = {}, typesSeen = {};
      m.entities.forEach(function (e) { metas[e.meta_kind] = 1; if (e.type) typesSeen[e.type] = 1; });
      metaSel = d.select([['', 'all meta kinds']].concat(Object.keys(metas).sort().map(function (k) { return [k, k]; })), saved.meta || '', {'aria-label': 'Meta kind'});
      typeSel = d.select([['', 'all types']].concat(Object.keys(typesSeen).sort().map(function (k) { return [k, k]; })), saved.type || '', {'aria-label': 'Type'});
      stubSel = d.select([['', 'stubs + defined'], ['defined', 'defined only'], ['stub', 'stubs only']], saved.stub || '', {'aria-label': 'Stub filter'});
      findChk = h('input', {type: 'checkbox', checked: !!saved.findings, 'aria-label': 'Has findings'});
      search = h('input', {type: 'search', placeholder: 'search name, alias, summary, facts', size: 28, value: saved.q || '', 'aria-label': 'Search cards'});
      layoutSel = d.select([['river', 'river'], ['grid', 'grid']], saved.layout || 'grid', {'aria-label': 'Layout'});
      [metaSel, typeSel, stubSel, findChk, layoutSel].forEach(function (c) { c.addEventListener('change', renderList); });
      search.addEventListener('input', d.debounce(renderList, 150));
    }

    function matches(e) {
      if (metaSel.value && e.meta_kind !== metaSel.value) return false;
      if (typeSel.value && e.type !== typeSel.value) return false;
      if (stubSel.value === 'stub' && !e.is_stub) return false;
      if (stubSel.value === 'defined' && e.is_stub) return false;
      if (findChk.checked && !(m.findingsBySubject.get(e.qid) || []).length) return false;
      var q = search.value.trim().toLowerCase();
      if (!q) return true;
      var hay = [e.qid, e.canonical_name, e.summary].concat(e.aliases || []).concat(m.factsAbout(e.qid).map(function (f) {
        return f.object && f.object.literal !== undefined ? String(f.object.literal) : '';
      })).join(' ').toLowerCase();
      return hay.indexOf(q) >= 0;
    }

    function renderList() {
      d.storeJson('cart.cards.filters', {meta: metaSel.value, type: typeSel.value, stub: stubSel.value, findings: findChk.checked, q: search.value, layout: layoutSel.value});
      listEl.className = 'cards-list ' + layoutSel.value;
      var list = m.sortedEntities().filter(matches);
      d.replace(countEl, list.length + ' of ' + m.entities.size + ' cards');
      d.clear(listEl);
      if (!list.length) { d.add(listEl, h('p', {'class': 'mut'}, 'No cards match.')); return; }
      d.more(list, PAGE, function (e) { return renderCard(m, e, ctx); }, listEl);
      if (focusQid) highlight(focusQid, false);
    }

    function renderStrip() {
      d.replace(stripEl, h('div', {'class': 'strip-h'}, 'Compare (' + Math.min(ctx.selection.size, MAX_PINNED) + '/' + MAX_PINNED + ')'), compareStrip(m, ctx));
    }

    function cardEl(qid) {
      var all = listEl.querySelectorAll('.ecard');
      for (var i = 0; i < all.length; i++) if (all[i].getAttribute('data-qid') === qid) return all[i];
      return null;
    }

    function highlight(qid, scroll) {
      var prev = listEl.querySelectorAll('.ecard.focused');
      for (var i = 0; i < prev.length; i++) prev[i].classList.remove('focused');
      var c = cardEl(qid);
      if (!c && m.entities.has(qid)) {
        metaSel.value = ''; typeSel.value = ''; stubSel.value = ''; findChk.checked = false; search.value = '';
        renderList();
        c = cardEl(qid);
        if (!c) {
          c = renderCard(m, m.entities.get(qid), ctx);
          listEl.insertBefore(c, listEl.firstChild);
        }
      }
      if (c) {
        c.classList.add('focused');
        if (scroll !== false) c.scrollIntoView({block: 'nearest', behavior: 'smooth'});
      }
      return c;
    }

    function focus(obj, type) {
      var qid = type === 'missing-facet' ? obj.qid : (Cart.presentation.isa(type, 'entity') ? obj : null);
      if (!qid && type === 'fact') qid = obj.subject;
      if (!qid) return;
      focusQid = qid;
      var c = highlight(qid);
      if (c && type === 'missing-facet' && c.qa) c.qa.setPredicate(obj.predicate);
    }

    buildFilters();
    d.replace(el, h('div', {'class': 'cards'},
      h('div', {'class': 'bar'}, metaSel, typeSel, stubSel, d.field('has findings', findChk), search, layoutSel, countEl),
      h('div', {'class': 'cards-body'}, listEl, stripEl)));
    renderList();
    renderStrip();
    ctx.onSelection(function () {
      renderStrip();
      var all = listEl.querySelectorAll('.ecard');
      for (var i = 0; i < all.length; i++) {
        var on = ctx.selection.has(all[i].getAttribute('data-qid'));
        all[i].classList.toggle('pinned', on);
        var b = all[i].querySelector('.pin');
        if (b) { b.setAttribute('aria-pressed', String(on)); d.replace(b, on ? '◆' : '◇'); }
      }
    });
    live.instance = {focus: focus};
    if (ctx.focus) focus(ctx.focus.obj, ctx.focus.type);
    return {
      focus: focus,
      refresh: function (nm, nctx) {
        m = nm;
        ctx.model = nm;
        if (nctx) ctx.info = nctx.info;
        renderList(); renderStrip();
        if (focusQid) highlight(focusQid, false);
      },
      unmount: function () { live.instance = null; }
    };
  }
});

Cart.translator({name: 'Show card', from: 'entity', gesture: 'left', view: 'cards', priority: 5,
  test: function (q, ctx) { return ctx.view === 'cards' && !!ctx.model && ctx.model.entities.has(q); },
  doc: function (q) { return 'Go to the card for ' + Cart.presentation.describe(q, 'entity'); },
  run: function (q, ctx) { ctx.setFocus(q, 'entity'); if (live.instance) live.instance.focus(q, 'entity'); }});
Cart.translator({name: 'Open card', from: 'entity', view: 'cards', priority: 0,
  test: function (q, ctx) { return ctx.view !== 'cards' && !!ctx.model && ctx.model.entities.has(q); },
  run: function (q, ctx) { ctx.navigate('cards', q, 'entity'); }});
Cart.translator({name: 'Pin card', from: 'entity', gesture: 'middle', view: 'cards',
  priority: 4, test: function (q, ctx) { return ctx.view === 'cards' && !ctx.selection.has(q); },
  doc: 'Pin to the compare strip',
  run: function (q, ctx) { ctx.select(q, true); }});
Cart.translator({name: 'Unpin card', from: 'entity', gesture: 'middle', view: 'cards',
  priority: 4, test: function (q, ctx) { return ctx.view === 'cards' && ctx.selection.has(q); },
  doc: 'Remove from the compare strip',
  run: function (q, ctx) { ctx.select(q, false); }});
Cart.translator({name: 'Fill on card', from: 'missing-facet', gesture: 'left', view: 'cards', priority: 3,
  test: function (o, ctx) { return ctx.view === 'cards' && !!live.instance; },
  doc: function (o) { return 'Quick-Assert ' + o.predicate + ' on this card'; },
  run: function (o) { live.instance.focus(o, 'missing-facet'); }});
