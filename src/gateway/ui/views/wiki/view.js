'use strict';
var d = Cart.dom, h = d.h, P = Cart.present, S = Cart.store;

var CHAPTER_PAGE = 25;
var CHAPTERS = [['concept', 'Concepts'], ['relation', 'Relations'], ['invariant', 'Invariants'], ['operation', 'Operations']];
var live = {instance: null};

Cart.defineType('citation', {describe: function (c) { return '[' + c.tag + '] ' + c.title; }});

function bookmarksAll() { return d.storeJson('cart.wiki.bookmarks') || {}; }
function bookmarksFor(cluster) {
  var all = bookmarksAll();
  var b = all[cluster] || {current: [], docs: {}};
  b.current = b.current || []; b.docs = b.docs || {};
  return b;
}
function saveBookmarks(cluster, b) {
  var all = bookmarksAll();
  all[cluster] = b;
  d.storeJson('cart.wiki.bookmarks', all);
}

function byLabel(m) {
  return function (a, b) {
    var la = m.label(a.qid).toLowerCase(), lb = m.label(b.qid).toLowerCase();
    return la < lb ? -1 : la > lb ? 1 : 0;
  };
}

function Bibliography(m) {
  this.m = m;
  this.entries = [];
  this.byKey = new Map();
}
Bibliography.prototype.cite = function (fact) {
  var bib = this;
  var anchors = bib.m.anchorsOfFact(fact);
  var keys = anchors.length ? anchors.map(function (a) { return {key: 'a:' + a.id, anchor: a}; })
    : (fact.source_ref ? [{key: 's:' + fact.source_ref, source: fact.source_ref}] : []);
  if (!keys.length) return null;
  var tags = keys.map(function (k) {
    var entry = bib.byKey.get(k.key);
    if (!entry) {
      var n = bib.entries.filter(function (e) { return !!e.anchor === !!k.anchor; }).length + 1;
      entry = {key: k.key, tag: (k.anchor ? 'a' : 's') + n, anchor: k.anchor || null, source: k.source || null, facts: [],
        title: k.anchor ? (k.anchor.title || k.anchor.anchor_key) : k.source};
      bib.byKey.set(k.key, entry);
      bib.entries.push(entry);
    }
    entry.facts.push(fact);
    return entry;
  });
  return h('sup', {'class': 'cite'}, tags.map(function (entry) {
    return P({tag: entry.tag, title: entry.title, fact: fact, entryKey: entry.key, anchor: entry.anchor}, 'citation', {label: '[' + entry.tag + ']'});
  }));
};

function article(m, e, ctx, bib, b) {
  var qid = e.qid;
  var rp = Cart.relprose;
  var rel = rp ? rp.prose(m, qid) : null;
  var prose = Cart.prose.facets(m, qid, {cluster: ctx.cluster, cite: function (f) { return bib.cite(f); }});
  if (rel) prose = rp.prune(m, qid, prose, rel);
  var marked = b.current.indexOf(qid) >= 0;
  var findings = m.findingsBySubject.get(qid) || [];
  return h('article', {'class': 'warticle', 'data-qid': qid},
    h('h3', null, P(qid, 'entity', {'class': 'xref'}), ' ', h('span', {'class': 'meta meta-' + (e.is_stub ? 'stub' : e.meta_kind)}, e.type || e.meta_kind),
      h('button', {type: 'button', 'class': 'bm', 'aria-pressed': String(marked), title: marked ? 'Remove bookmark' : 'Bookmark',
        onclick: function () { if (live.instance) live.instance.toggleBookmark(qid); }}, marked ? '★' : '☆')),
    e.summary ? h('p', {'class': 'lede'}, e.summary) : null,
    (e.aliases || []).length ? h('p', {'class': 'aka'}, 'Also called ', e.aliases.join(', '), '.') : null,
    h('p', {'class': 'body'}, prose.map(function (s) { return [s.node, ' ']; })),
    rel && rel.node ? h('div', {'class': 'wrel'}, rel.node) : null,
    findings.length ? h('p', {'class': 'wnote'}, 'Open findings: ', findings.map(function (f, i) { return [i ? ', ' : '', P(f, 'finding', {label: f.kind})]; }), '.') : null);
}

function chapter(id, title, items, render) {
  var sec = h('section', {'class': 'wchapter', 'data-chapter': id}, h('h2', null, title, h('span', {'class': 'mut'}, ' (' + items.length + ')')));
  if (!items.length) d.add(sec, h('p', {'class': 'mut'}, 'None.'));
  else d.more(items, CHAPTER_PAGE, render, sec);
  return sec;
}

function buildBook(m, ctx, b) {
  var bib = new Bibliography(m);
  var ents = m.sortedEntities();
  var defined = ents.filter(function (e) { return !e.is_stub; });
  var chapters = [];
  CHAPTERS.forEach(function (c) {
    var items = defined.filter(function (e) { return e.meta_kind === c[0]; }).sort(byLabel(m));
    chapters.push(chapter(c[0], c[1], items, function (e) { return article(m, e, ctx, bib, b); }));
  });
  var pillar = {concept: 1, relation: 1, invariant: 1, operation: 1};
  var other = defined.filter(function (e) { return !pillar[e.meta_kind]; }).sort(byLabel(m));
  chapters.push(chapter('other', 'Other', other, function (e) { return article(m, e, ctx, bib, b); }));
  var cqs = Array.from(m.cqs.values()).sort(function (a, c) { return a.cq_code < c.cq_code ? -1 : 1; });
  chapters.push(chapter('cq', 'Competency questions', cqs, function (c) {
    var facts = (c.supporting_fact_ids || []).map(function (id) { return m.facts.get(id); }).filter(Boolean);
    return h('div', {'class': 'wcq'}, h('h4', null, P(c, 'cq', {label: c.cq_code}), ' ', d.pill(c.status, c.status === 'answered' ? 'ok' : c.status === 'unanswered' ? 'advisory' : '')),
      c.rationale ? h('p', null, c.rationale) : null,
      facts.length ? h('ul', {'class': 'plain'}, facts.map(function (f) { return h('li', null, P(f, 'fact'), bib.cite(f)); })) : null,
      (c.source_anchor_keys || []).length ? h('p', {'class': 'mut'}, 'Anchors: ' + c.source_anchor_keys.join(', ')) : null);
  }));
  var stubs = ents.filter(function (e) { return e.is_stub; }).sort(byLabel(m));
  chapters.push(chapter('frontier', 'Frontier', stubs, function (e) {
    var refs = m.byObject.get(e.qid) || [];
    return h('p', {'class': 'wstub'}, P(e.qid, 'entity'), ' — referenced by ',
      Cart.prose.join(refs.slice(0, 5).map(function (f) { return h('span', null, P(f.subject, 'entity'), ' (', f.predicate, ')'); })),
      refs.length > 5 ? ' and ' + (refs.length - 5) + ' more' : '', '.');
  }));
  var orphans = defined.filter(function (e) { return !(m.byObject.get(e.qid) || []).length; }).sort(byLabel(m));
  chapters.push(chapter('orphans', 'Orphans', orphans, function (e) {
    return h('p', {'class': 'worphan'}, P(e.qid, 'entity'), ' ', h('span', {'class': 'mut'}, e.meta_kind), e.summary ? ' — ' + e.summary : '');
  }));
  var bibSec = h('section', {'class': 'wchapter', 'data-chapter': 'bibliography'}, h('h2', null, 'Bibliography'));
  function renderBib() {
    d.clear(bibSec);
    d.add(bibSec, h('h2', null, 'Bibliography', h('span', {'class': 'mut'}, ' (' + bib.entries.length + ' cited so far)')));
    d.add(bibSec, h('ol', {'class': 'bib'}, bib.entries.map(function (entry) {
      var a = entry.anchor;
      return h('li', {'data-entry': entry.key, id: null}, h('strong', null, '[' + entry.tag + '] '),
        a ? [P(a, 'anchor', {label: a.title || a.anchor_key}), ' ', h('span', {'class': 'mut'}, a.kind + ' · ' + a.locator + ' · ' + a.coverage_status)]
          : h('span', null, 'source_ref ', h('code', null, entry.source)),
        h('span', {'class': 'mut'}, ' — ' + entry.facts.length + ' claim(s)'));
    })));
  }
  renderBib();
  var toc = h('nav', {'class': 'wtoc', 'aria-label': 'Contents'}, h('strong', null, 'Contents: '),
    chapters.concat([bibSec]).map(function (sec, i) {
      var title = sec.querySelector('h2').firstChild.textContent;
      return [i ? ' · ' : '', h('button', {type: 'button', 'class': 'linkish', onclick: function () {
        if (sec === bibSec) renderBib();
        sec.scrollIntoView({behavior: 'smooth', block: 'start'});
      }}, title)];
    }));
  var info = m.cluster;
  return {
    node: h('div', {'class': 'wbook'},
      h('header', {'class': 'wtitle'}, h('h1', null, info.description || info.id), h('p', {'class': 'mut'}, P(info.id, 'cluster'), ' · ' + info.layer_kind + ' · v' + info.version + ' · gate ' + info.gate_status)),
      toc, chapters, bibSec),
    bib: bib, renderBib: renderBib, bibSec: bibSec
  };
}

function matcher(mode, q) {
  q = q.toLowerCase();
  return function (text) {
    var t = String(text || '').toLowerCase();
    if (!q) return true;
    if (mode === 'exact') return t === q;
    if (mode === 'initial') return t.indexOf(q) === 0 || t.split(/[\s\-_]+/).some(function (w) { return w.indexOf(q) === 0; });
    return t.indexOf(q) >= 0;
  };
}

Cart.registerView({
  id: 'wiki', label: 'Wiki', order: 80, needs: ['jsonl'],
  mount: function (el, ctx) {
    var m = ctx.model;
    var b = bookmarksFor(ctx.cluster);
    var viewer = h('div', {'class': 'wviewer', tabindex: '-1'});
    var search = h('input', {type: 'search', placeholder: 'search names, aliases, summaries', size: 22, 'aria-label': 'Candidate search'});
    var mode = d.select([['substring', 'substring'], ['initial', 'initial'], ['exact', 'exact']], d.store('cart.wiki.mode') || 'substring', {'aria-label': 'Match mode'});
    var candEl = h('div', {'class': 'wcands', role: 'list'});
    var bmEl = h('div', {'class': 'wbms'});
    var book = null;

    function renderCandidates() {
      d.store('cart.wiki.mode', mode.value);
      var test = matcher(mode.value, search.value.trim());
      var hits = m.sortedEntities().filter(function (e) {
        if (!search.value.trim()) return !e.is_stub;
        return [e.canonical_name, e.slug, e.summary].concat(e.aliases || []).some(test);
      }).sort(byLabel(m));
      d.replace(candEl, hits.length ? d.more(hits, 40, function (e) {
        return h('div', {'class': 'wcand', role: 'listitem'}, P(e.qid, 'entity'), ' ', h('span', {'class': 'mut'}, e.meta_kind));
      }, h('div', null)) : h('p', {'class': 'mut'}, 'No candidates.'));
    }

    function renderBookmarks() {
      var names = Object.keys(b.docs).sort();
      var loadSel = d.select([['', names.length ? 'load private document…' : 'no saved documents']].concat(names.map(function (n) { return [n, n + ' (' + b.docs[n].length + ')']; })), '', {'aria-label': 'Saved bookmark documents'});
      loadSel.addEventListener('change', function () {
        if (!loadSel.value) return;
        b.current = b.docs[loadSel.value].slice();
        saveBookmarks(ctx.cluster, b);
        renderBookmarks(); renderBook();
      });
      d.replace(bmEl,
        b.current.length ? h('ul', {'class': 'plain'}, b.current.map(function (q) {
          return h('li', null, P(q, 'entity'), ' ', h('button', {type: 'button', 'class': 'linkish', 'aria-label': 'Remove bookmark ' + m.label(q),
            onclick: function () { toggleBookmark(q); }}, '×'));
        })) : h('p', {'class': 'mut'}, 'No bookmarks. Use ☆ or the menu.'),
        h('div', {'class': 'bar'},
          d.button('Save', function () {
            Cart.ui.form('Save bookmarks as a private document', [{name: 'name', label: 'Name', required: true}], {ok: 'Save'}).then(function (v) {
              if (!v) return;
              b.docs[v.name.trim()] = b.current.slice();
              saveBookmarks(ctx.cluster, b);
              renderBookmarks();
            });
          }, {disabled: !b.current.length}),
          loadSel));
    }

    function toggleBookmark(q) {
      var i = b.current.indexOf(q);
      if (i >= 0) b.current.splice(i, 1); else b.current.push(q);
      saveBookmarks(ctx.cluster, b);
      renderBookmarks();
      var a = articleEl(q);
      if (a) {
        var btn = a.querySelector('.bm');
        if (btn) { btn.setAttribute('aria-pressed', String(i < 0)); d.replace(btn, i < 0 ? '★' : '☆'); }
      }
    }

    function renderBook() {
      var top = viewer.scrollTop;
      book = buildBook(m, ctx, b);
      d.replace(viewer, book.node);
      viewer.scrollTop = top;
    }

    function articleEl(q) {
      var all = viewer.querySelectorAll('.warticle');
      for (var i = 0; i < all.length; i++) if (all[i].getAttribute('data-qid') === q) return all[i];
      return null;
    }

    function expandChapterFor(q) {
      var guard = 0;
      while (!articleEl(q) && guard++ < 50) {
        var e = m.entities.get(q);
        if (!e) return null;
        var secs = viewer.querySelectorAll('.wchapter');
        var btn = null;
        for (var i = 0; i < secs.length && !btn; i++) {
          var id = secs[i].getAttribute('data-chapter');
          if (id === e.meta_kind || (id === 'other' && ['concept', 'relation', 'invariant', 'operation'].indexOf(e.meta_kind) < 0)) btn = secs[i].querySelector('button.more');
        }
        if (!btn) return null;
        btn.click();
      }
      return articleEl(q);
    }

    function jump(q) {
      var a = articleEl(q) || expandChapterFor(q);
      var prev = viewer.querySelectorAll('.warticle.current');
      for (var i = 0; i < prev.length; i++) prev[i].classList.remove('current');
      if (a) {
        a.classList.add('current');
        a.scrollIntoView({block: 'start', behavior: 'smooth'});
        var t = a.querySelector('h3 .pres');
        if (t) t.focus({preventScroll: true});
        return true;
      }
      var stub = m.entity(q);
      if (stub && stub.is_stub) {
        var f = viewer.querySelector('[data-chapter="frontier"]');
        if (f) f.scrollIntoView({block: 'start', behavior: 'smooth'});
        return true;
      }
      return false;
    }

    function showEntry(key) {
      book.renderBib();
      var lis = book.bibSec.querySelectorAll('li');
      for (var i = 0; i < lis.length; i++) {
        lis[i].classList.toggle('current', lis[i].getAttribute('data-entry') === key);
        if (lis[i].getAttribute('data-entry') === key) lis[i].scrollIntoView({block: 'center', behavior: 'smooth'});
      }
    }

    function focus(obj, type) {
      if (Cart.presentation.isa(type, 'entity')) jump(obj);
      else if (type === 'fact') jump(obj.subject);
      else if (type === 'missing-facet') jump(obj.qid);
    }

    search.addEventListener('input', d.debounce(renderCandidates, 120));
    mode.addEventListener('change', renderCandidates);
    d.replace(el, h('div', {'class': 'wiki'},
      h('aside', {'class': 'wside'},
        h('div', {'class': 'wpane'}, h('div', {'class': 'wpane-h'}, 'Candidates'), h('div', {'class': 'bar'}, search, mode), candEl),
        h('div', {'class': 'wpane'}, h('div', {'class': 'wpane-h'}, 'Bookmarks'), bmEl)),
      viewer));
    renderCandidates();
    renderBookmarks();
    renderBook();
    live.instance = {jump: jump, toggleBookmark: toggleBookmark, showEntry: showEntry,
      isBookmarked: function (q) { return b.current.indexOf(q) >= 0; }};
    var focusTimer = ctx.focus ? setTimeout(function () { focusTimer = null; focus(ctx.focus.obj, ctx.focus.type); }, 0) : null;
    return {
      focus: focus,
      refresh: function (nm) { m = nm; ctx.model = nm; renderCandidates(); renderBookmarks(); renderBook(); },
      unmount: function () {
        if (focusTimer !== null) { clearTimeout(focusTimer); focusTimer = null; }
        live.instance = null;
      }
    };
  }
});

function inWiki(ctx) { return ctx.view === 'wiki' && !!live.instance; }

Cart.translator({name: 'Crossreference', from: 'entity', gesture: 'left', view: 'wiki', priority: 6,
  test: function (q, ctx) { return inWiki(ctx); },
  doc: function (q) { return 'Jump to the article on ' + Cart.presentation.describe(q, 'entity'); },
  run: function (q, ctx) {
    var hash = String(q).indexOf('#');
    var home = hash > 0 ? q.slice(0, hash) : null;
    if (ctx.model && !ctx.model.entities.has(q) && home && home !== ctx.cluster) {
      ctx.navigate('wiki', null, null, {cluster: home});
      return;
    }
    ctx.setFocus(q, 'entity');
    live.instance.jump(q);
  }});
Cart.translator({name: 'Read in wiki', from: 'entity', view: 'wiki',
  test: function (q, ctx) { return ctx.view !== 'wiki' && !!ctx.model && ctx.model.entities.has(q); },
  run: function (q, ctx) { ctx.navigate('wiki', q, 'entity'); }});
Cart.translator({name: 'Expand precis', from: 'entity', gesture: 'middle', view: 'wiki', priority: 6,
  test: function (q, ctx) { return inWiki(ctx); },
  doc: 'Show the summary inline (Precis)',
  run: function (q, ctx, p) {
    var el = p && p.el;
    if (!el || !el.parentNode) return;
    var next = el.nextSibling;
    if (next && next.classList && next.classList.contains('precis')) { next.parentNode.removeChild(next); return; }
    var e = ctx.model.entity(q);
    var text = e ? (e.summary || 'No summary.') : 'Unknown entity.';
    el.parentNode.insertBefore(h('span', {'class': 'precis'}, ' (', text, ') '), el.nextSibling);
  }});
Cart.translator({name: 'Bookmark', from: 'entity', view: 'wiki',
  test: function (q, ctx) { return inWiki(ctx) && !live.instance.isBookmarked(q); },
  run: function (q) { live.instance.toggleBookmark(q); }});
Cart.translator({name: 'Remove bookmark', from: 'entity', view: 'wiki',
  test: function (q, ctx) { return inWiki(ctx) && live.instance.isBookmarked(q); },
  run: function (q) { live.instance.toggleBookmark(q); }});
Cart.translator({name: 'Show in bibliography', from: 'citation', gesture: 'left', view: 'wiki', priority: 2,
  test: function (c, ctx) { return inWiki(ctx); },
  doc: function (c) { return c.title; },
  run: function (c) { live.instance.showEntry(c.entryKey); }});
Cart.translator({name: 'Inspect claim', from: 'citation', gesture: 'middle', view: 'inspector',
  run: function (c, ctx) { ctx.navigate('inspector', c.fact, 'fact'); }});
Cart.translator({name: 'Inspect anchor', from: 'citation', view: 'inspector',
  test: function (c) { return !!c.anchor; },
  run: function (c, ctx) { ctx.navigate('inspector', c.anchor, 'anchor'); }});
Cart.translator({name: 'Retract this claim…', from: 'citation',
  test: function (c) { return !!c.fact && S.isLive(c.fact); },
  doc: 'untell the cited fact with a reason',
  run: function (c, ctx) { return Cart.cmd.retractFact(ctx.cluster, c.fact); }});
