'use strict';
var d = Cart.dom, h = d.h, A = Cart.api, S = Cart.store, SH = Cart.shell;

var ENTITY_FOCUS_VIEWS = {inspector: 1, cards: 1, compass: 1, wiki: 1, frame: 1, lisp: 1};
var THEME_CYCLE = ['neutral', 'genera', 'genera-inverted'];
var activePalette = null;

function fuzzySubseqScore(needle, hay) {
  if (!needle || !hay || needle.length > hay.length) return 0;
  var ni = 0, bonus = 0, run = 0, first = -1, last = -1;
  for (var i = 0; i < hay.length && ni < needle.length; i++) {
    if (hay.charAt(i) === needle.charAt(ni)) {
      if (first < 0) first = i;
      last = i;
      run++;
      bonus += run > 1 ? 6 : 0;
      if (i === 0 || /[\s\-_/#:]/.test(hay.charAt(i - 1))) bonus += 10;
      ni++;
    } else {
      run = 0;
    }
  }
  if (ni < needle.length) return 0;
  var span = last - first + 1;
  return 200 + bonus + Math.max(0, 40 - (span - needle.length) * 2);
}

function scoreField(q, text, exactBase, prefixBase, boundaryBase, substrBase) {
  if (!text) return 0;
  if (text === q) return exactBase;
  if (text.indexOf(q) === 0) return prefixBase;
  var idx = text.indexOf(q);
  if (idx > 0) {
    var prev = text.charAt(idx - 1);
    if (/[\s\-_/#:]/.test(prev)) return boundaryBase;
    return substrBase;
  }
  return 0;
}

function closePalette(id, restoreFocus) {
  if (!activePalette) return;
  if (id && activePalette.id !== id) return;
  var el = activePalette.el;
  var prev = activePalette.prevFocus;
  activePalette = null;
  if (el && el.parentNode) el.parentNode.removeChild(el);
  if (restoreFocus && prev && document.contains && document.contains(prev) && prev.focus) prev.focus();
}

function openSearchPalette(opts) {
  if (SH.closePopover) SH.closePopover();
  if (activePalette && activePalette.id === opts.id) {
    var existing = activePalette.el.querySelector('input');
    if (existing) { existing.focus(); if (existing.select) existing.select(); }
    return activePalette.el;
  }
  closePalette(null, false);
  var prevFocus = document.activeElement;
  var currentHits = [];
  var activeIdx = 0;

  var input = h('input', {
    type: 'search',
    'class': opts.inputClass || 'qj-input',
    placeholder: opts.placeholder || '',
    'aria-label': opts.inputAriaLabel || opts.ariaLabel || 'Search',
    autocomplete: 'off',
    spellcheck: 'false'
  });
  var listEl = h('div', {
    'class': opts.listClass || 'qj-list',
    role: 'listbox',
    'aria-label': opts.listAriaLabel || 'Results'
  });
  var itemSel = opts.itemSelector || '.qj-item';

  function syncActive() {
    var items = listEl.querySelectorAll(itemSel);
    for (var i = 0; i < items.length; i++) {
      var on = i === activeIdx;
      items[i].classList.toggle('active', on);
      items[i].setAttribute('aria-selected', String(on));
      if (on && items[i].scrollIntoView) items[i].scrollIntoView({block: 'nearest'});
    }
  }

  function invoke(item, ev) {
    if (!item) return;
    closePalette(opts.id, false);
    opts.onSelect(item, ev);
  }

  function renderHits() {
    var res = opts.getItems(input.value);
    if (res && res.emptyMessage) {
      currentHits = [];
      d.replace(listEl, h('div', {'class': 'qj-empty mut'}, res.emptyMessage));
      return;
    }
    currentHits = Array.isArray(res) ? res : [];
    activeIdx = 0;
    if (!currentHits.length) {
      var emptyMsg = typeof opts.emptyText === 'function' ? opts.emptyText(input.value.trim()) : (opts.emptyText || 'No matches.');
      d.replace(listEl, h('div', {'class': 'qj-empty mut'}, emptyMsg));
      return;
    }
    d.replace(listEl, currentHits.map(function (item, i) {
      return opts.renderItem(item, i, i === activeIdx, function (ev) { invoke(item, ev); }, function () { activeIdx = i; syncActive(); });
    }));
  }

  input.addEventListener('input', renderHits);
  input.addEventListener('keydown', function (ev) {
    if (ev.key === 'Escape') { ev.preventDefault(); ev.stopPropagation(); closePalette(opts.id, true); return; }
    if (ev.key === 'ArrowDown' || (ev.ctrlKey && String(ev.key || '').toLowerCase() === 'n')) {
      ev.preventDefault();
      ev.stopPropagation();
      if (currentHits.length) { activeIdx = (activeIdx + 1) % currentHits.length; syncActive(); }
      return;
    }
    if (ev.key === 'ArrowUp' || (ev.ctrlKey && String(ev.key || '').toLowerCase() === 'p')) {
      ev.preventDefault();
      ev.stopPropagation();
      if (currentHits.length) { activeIdx = (activeIdx - 1 + currentHits.length) % currentHits.length; syncActive(); }
      return;
    }
    if (ev.key === 'Enter') {
      ev.preventDefault();
      if (currentHits[activeIdx]) invoke(currentHits[activeIdx], ev);
    }
  });

  var box = h('div', {'class': opts.boxClass || 'qj-box', role: 'dialog', 'aria-modal': 'true', 'aria-label': opts.ariaLabel || 'Palette'},
    h('div', {'class': opts.headClass || 'qj-head'}, opts.prefix || null, input),
    listEl,
    h('div', {'class': 'qj-foot mut'}, opts.footerText || ''));
  var backdrop = h('div', {'class': opts.backdropClass || 'qj-backdrop', onmousedown: function (ev) {
    if (ev.target === backdrop) closePalette(opts.id, true);
  }}, box);
  activePalette = {id: opts.id, el: backdrop, prevFocus: prevFocus};
  document.body.appendChild(backdrop);
  renderHits();
  input.focus();
  return backdrop;
}

function filterQuickJump(model, query, limit) {
  limit = limit || 25;
  if (!model || !model.entities) return [];
  var q = String(query || '').trim().toLowerCase();
  var tokens = q ? q.split(/\s+/).filter(Boolean) : [];
  var hits = [];
  model.entities.forEach(function (e) {
    var name = e.canonical_name || e.slug || e.qid;
    var nameLow = name.toLowerCase();
    var slug = e.slug || '';
    var slugLow = slug.toLowerCase();
    var type = e.type || e.meta_kind || '';
    var typeLow = type.toLowerCase();
    var aliases = e.aliases || [];
    var score = 0;
    if (!q) {
      score = e.is_stub ? 1 : 10;
    } else {
      score = Math.max(
        scoreField(q, nameLow, 1000, 820, 680, 560),
        scoreField(q, slugLow, 980, 800, 660, 540),
        scoreField(q, typeLow, 420, 380, 320, 280)
      );
      for (var ai = 0; ai < aliases.length; ai++) {
        var al = String(aliases[ai]).toLowerCase();
        var as = scoreField(q, al, 950, 760, 620, 500);
        if (as > score) score = as;
      }
      if (!score && tokens.length > 1) {
        var hay = [nameLow, slugLow, typeLow].concat(aliases.map(function (a) { return String(a).toLowerCase(); })).join(' ');
        var allMatch = tokens.every(function (tok) { return hay.indexOf(tok) >= 0; });
        if (allMatch) {
          var nameMatches = tokens.filter(function (tok) { return nameLow.indexOf(tok) >= 0 || slugLow.indexOf(tok) >= 0; }).length;
          score = 440 + nameMatches * 25;
        }
      }
      if (!score) {
        var compactQ = q.replace(/\s+/g, '');
        var fn = fuzzySubseqScore(compactQ, nameLow);
        var fs = fuzzySubseqScore(compactQ, slugLow);
        score = Math.max(fn, fs);
        if (!score) {
          for (var aj = 0; aj < aliases.length; aj++) {
            var fa = fuzzySubseqScore(compactQ, String(aliases[aj]).toLowerCase());
            if (fa > score) score = fa - 10;
          }
        }
      }
      if (!score) return;
      if (e.is_stub) score -= 15;
      score -= Math.min(20, Math.floor(nameLow.length / 8));
    }
    var sum = e.summary ? String(e.summary).trim() : '';
    var snippet = sum
      ? (sum.length > 96 ? sum.slice(0, 95) + '…' : sum)
      : (aliases.length ? 'aka ' + aliases.slice(0, 3).join(', ') : e.qid);
    hits.push({
      entity: e,
      qid: e.qid,
      name: name,
      nameLower: nameLow,
      slug: slug,
      type: type,
      isStub: !!e.is_stub,
      snippet: snippet,
      score: score
    });
  });
  hits.sort(function (a, b) {
    if (b.score !== a.score) return b.score - a.score;
    if (a.nameLower !== b.nameLower) return a.nameLower < b.nameLower ? -1 : 1;
    return a.qid < b.qid ? -1 : a.qid > b.qid ? 1 : 0;
  });
  return hits.slice(0, limit);
}

function jumpTargetView(shiftKey) {
  var st = Cart.state || {};
  if (shiftKey && SH.isEnabled('compass')) return 'compass';
  if (st.view && ENTITY_FOCUS_VIEWS[st.view]) return st.view;
  if (st.split && st.split.some(function (v) { return ENTITY_FOCUS_VIEWS[v]; })) return null;
  return SH.isEnabled('inspector') ? 'inspector' : (st.view || 'inspector');
}

function closeQuickJump(restoreFocus) { closePalette('quick-jump', restoreFocus); }

function openQuickJump() {
  return openSearchPalette({
    id: 'quick-jump',
    ariaLabel: 'Quick-Jump to entity',
    inputAriaLabel: 'Quick-Jump entity search',
    listAriaLabel: 'Matching entities',
    placeholder: 'Jump to entity by name, slug, alias, or type…',
    footerText: '↑↓ / C-n C-p move · Enter jump (' + (jumpTargetView(false) || 'current') + ') · Shift+Enter Compass · Esc close',
    getItems: function (q) {
      if (!Cart.state || !Cart.state.model) return {emptyMessage: 'No cluster loaded yet.'};
      return filterQuickJump(Cart.state.model, q, 25);
    },
    emptyText: function (q) { return 'No entities match "' + q + '".'; },
    renderItem: function (hit, _i, isActive, onSelect, onHover) {
      return h('button', {
        type: 'button', role: 'option',
        'class': 'qj-item' + (isActive ? ' active' : ''),
        'aria-selected': String(isActive),
        onmouseenter: onHover,
        onclick: onSelect
      },
      h('div', {'class': 'qj-row'},
        h('span', {'class': 'qj-name'}, hit.name),
        hit.type ? h('span', {'class': 'qj-type'}, hit.type) : null,
        hit.isStub ? d.metaBadge('stub') : null,
        hit.slug && hit.slug.toLowerCase() !== hit.nameLower ? h('span', {'class': 'qj-slug mut'}, hit.slug) : null),
      hit.snippet ? h('div', {'class': 'qj-snip mut'}, hit.snippet) : null);
    },
    onSelect: function (hit, ev) {
      SH.navigate(jumpTargetView(!!(ev && ev.shiftKey)), hit.qid, 'entity');
    }
  });
}

function toggleQuickJump() {
  if (activePalette && activePalette.id === 'quick-jump') closeQuickJump(true);
  else openQuickJump();
}

function nextTheme() {
  var cur = d.store('cart.theme') || 'neutral';
  var i = THEME_CYCLE.indexOf(cur);
  return THEME_CYCLE[(i + 1) % THEME_CYCLE.length];
}

function buildCommands() {
  var st = Cart.state || {};
  var q = Cart.cmd && Cart.cmd.queue;
  var editing = !!(q && q.isOpen());
  var cid = st.clusterId;
  var cmds = [
    {
      id: 'begin-edits', name: 'Begin Edits', category: 'Edit',
      keywords: 'queue batch transaction start edit mode',
      hint: editing ? 'already editing (' + q.size() + ' queued)' : 'queue writes until End Edits',
      run: function () { if (q) q.begin(); }
    },
    {
      id: 'end-edits', name: 'End Edits', category: 'Edit',
      keywords: 'commit flush save merge 3-way',
      hint: editing ? 'commit ' + q.size() + ' queued write(s)' : 'not in edit mode',
      run: function () { if (q) return q.end().catch(function () {}); }
    },
    {
      id: 'abort-edits', name: 'Abort Edits', category: 'Edit',
      keywords: 'cancel discard rollback drop queue',
      hint: editing ? 'discard ' + q.size() + ' queued write(s)' : 'not in edit mode',
      run: function () { if (q) q.abort(); }
    },
    {
      id: 'refresh', name: 'Refresh', category: 'Cluster',
      keywords: 'decache reload invalidate sync',
      hint: cid ? 'reload ' + cid : 'reload cluster',
      run: function () { S.invalidate(Cart.state && Cart.state.clusterId); }
    },
    {
      id: 'export-jsonl', name: 'Export JSONL', category: 'Export',
      keywords: 'download snapshot jsonl',
      hint: cid ? cid + ' (.jsonl)' : 'no cluster selected',
      run: function () { if (Cart.state && Cart.state.clusterId) SH.download(A.exportUrl(Cart.state.clusterId, 'jsonl')); }
    },
    {
      id: 'export-trig', name: 'Export TriG', category: 'Export',
      keywords: 'download rdf trig quads',
      hint: cid ? cid + ' (.trig)' : 'no cluster selected',
      run: function () { if (Cart.state && Cart.state.clusterId) SH.download(A.exportUrl(Cart.state.clusterId, 'trig')); }
    },
    {
      id: 'export-lisp', name: 'Export Lisp', category: 'Export',
      keywords: 'download lisp snapshot sexp common-lisp',
      hint: cid ? cid + ' (.lisp)' : 'no cluster selected',
      run: function () { if (Cart.state && Cart.state.clusterId) SH.download(A.exportUrl(Cart.state.clusterId, 'lisp')); }
    },
    {
      id: 'export-statice', name: 'Export Statice', category: 'Export',
      keywords: 'download lisp statice schema',
      hint: cid ? cid + ' (Statice Lisp)' : 'no cluster selected',
      run: function () { if (Cart.state && Cart.state.clusterId) SH.download(A.exportUrl(Cart.state.clusterId, 'statice')); }
    },
    {
      id: 'export-joshua', name: 'Export Joshua', category: 'Export',
      keywords: 'download lisp joshua rules jtms',
      hint: cid ? cid + ' (Joshua Lisp)' : 'no cluster selected',
      run: function () { if (Cart.state && Cart.state.clusterId) SH.download(A.exportUrl(Cart.state.clusterId, 'joshua')); }
    },
    {
      id: 'toggle-theme', name: 'Toggle Theme', category: 'UI',
      keywords: 'neutral genera inverted dark light appearance',
      hint: (d.store('cart.theme') || 'neutral') + ' → ' + nextTheme(),
      run: function () { SH.setTheme(nextTheme()); }
    }
  ];
  (SH.enabledViews ? SH.enabledViews() : SH.views()).forEach(function (v) {
    cmds.push({
      id: 'view:' + v.id,
      name: 'Switch View: ' + v.label,
      category: 'View',
      keywords: 'view open tab ' + v.id + ' ' + v.label,
      hint: v.id,
      run: function () { SH.navigate(v.id); }
    });
  });
  return cmds;
}

function filterCommands(commands, query) {
  var q = String(query || '').trim().toLowerCase();
  if (!q) return commands.slice();
  var tokens = q.split(/\s+/).filter(Boolean);
  var scored = [];
  commands.forEach(function (cmd, idx) {
    var nameLow = String(cmd.name || '').toLowerCase();
    var catLow = String(cmd.category || '').toLowerCase();
    var kwLow = String(cmd.keywords || '').toLowerCase();
    var score = Math.max(
      scoreField(q, nameLow, 1000, 820, 680, 560),
      scoreField(q, catLow, 420, 380, 320, 280),
      scoreField(q, kwLow, 360, 320, 280, 220)
    );
    if (!score && tokens.length > 1) {
      var hay = nameLow + ' ' + catLow + ' ' + kwLow;
      if (tokens.every(function (t) { return hay.indexOf(t) >= 0; })) score = 440;
    }
    if (!score) {
      var compact = q.replace(/\s+/g, '');
      score = Math.max(fuzzySubseqScore(compact, nameLow), fuzzySubseqScore(compact, kwLow) - 30);
    }
    if (score > 0) scored.push({cmd: cmd, score: score, idx: idx});
  });
  scored.sort(function (a, b) { return (b.score - a.score) || (a.idx - b.idx); });
  return scored.map(function (s) { return s.cmd; });
}

function closeCommandPalette(restoreFocus) { closePalette('command-palette', restoreFocus); }

function openCommandPalette() {
  var allCmds = buildCommands();
  return openSearchPalette({
    id: 'command-palette',
    backdropClass: 'qj-backdrop cp-backdrop',
    boxClass: 'qj-box cp-box',
    headClass: 'qj-head cp-head',
    inputClass: 'qj-input cp-input',
    listClass: 'qj-list cp-list',
    itemSelector: '.cp-item',
    prefix: h('span', {'class': 'cp-prompt'}, ':'),
    ariaLabel: 'Command Palette',
    inputAriaLabel: 'Command palette filter',
    listAriaLabel: 'Commands',
    placeholder: 'Type a command (Begin Edits, Switch View, Export Statice, Toggle Theme)…',
    footerText: '↑↓ / C-n C-p move · Enter invoke · Esc close',
    getItems: function (q) { return filterCommands(allCmds, q); },
    emptyText: function (q) { return 'No commands match "' + q + '".'; },
    renderItem: function (cmd, _i, isActive, onSelect, onHover) {
      return h('button', {
        type: 'button', role: 'option',
        'class': 'qj-item cp-item' + (isActive ? ' active' : ''),
        'data-cmd-id': cmd.id,
        'aria-selected': String(isActive),
        onmouseenter: onHover,
        onclick: onSelect
      },
      h('div', {'class': 'qj-row'},
        h('span', {'class': 'qj-name'}, cmd.name),
        h('span', {'class': 'qj-type'}, cmd.category),
        cmd.hint ? h('span', {'class': 'qj-slug mut'}, cmd.hint) : null));
    },
    onSelect: function (cmd) {
      try { cmd.run(); } catch (e) { if (Cart.toast) Cart.toast('Command failed: ' + cmd.name, d.fail(e), 'bad'); }
    }
  });
}

function toggleCommandPalette() {
  if (activePalette && activePalette.id === 'command-palette') closeCommandPalette(true);
  else openCommandPalette();
}

function isPaletteOpen(id) {
  return !!activePalette && (!id || activePalette.id === id);
}

SH.openSearchPalette = openSearchPalette;
SH.isPaletteOpen = isPaletteOpen;
SH.filterQuickJump = filterQuickJump;
SH.jumpTargetView = jumpTargetView;
SH.openQuickJump = openQuickJump;
SH.closeQuickJump = closeQuickJump;
SH.toggleQuickJump = toggleQuickJump;
SH.buildCommands = buildCommands;
SH.filterCommands = filterCommands;
SH.openCommandPalette = openCommandPalette;
SH.closeCommandPalette = closeCommandPalette;
SH.toggleCommandPalette = toggleCommandPalette;
