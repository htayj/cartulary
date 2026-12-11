'use strict';
var d = Cart.dom, h = d.h, P = Cart.present;

var VIEW = 'lisp';
var PREVIEW_LINE_LIMIT = 1500;
var pickerSeq = 0;

var SCOPES = [
  ['entity', 'Entity (0-hop)'],
  ['neighborhood', 'Neighborhood (1-hop)'],
  ['schema', 'Schema & rules'],
  ['full', 'Full cluster']
];

var CORE_FORMS = {
  'in-package': 1, 'make-cluster-snapshot': 1, 'make-instance': 1,
  'list': 1, 'lisp-hash-table': 1, 'quote': 1,
  'make-hash-table': 1, 'defparameter': 1, 'defvar': 1,
  'defun': 1, 'defclass': 1, 'defstruct': 1, 'defrule': 1,
  'let': 1, 'let*': 1, 'progn': 1, 'setf': 1, 'setq': 1,
  'cons': 1, 'vector': 1, 'lambda': 1
};

var BOOLEANS = {'t': 1, 'nil': 1};

var NUM_RE = /^[+-]?(?:\d+\.?|\d+\.\d*|\.\d+)(?:[eEsSfFdDlL][+-]?\d+)?$|^[+-]?\d+\/\d+$|^#[xX][+-]?[0-9a-fA-F]+$|^#[bB][+-]?[01]+$|^#[oO][+-]?[0-7]+$/;

function fmtInt(n) {
  return String(n).replace(/\B(?=(\d{3})+(?!\d))/g, ',');
}

function byteLength(s) {
  if (!s) return 0;
  if (typeof TextEncoder !== 'undefined') return new TextEncoder().encode(s).length;
  return s.length;
}

function fmtKb(bytes) {
  return (bytes / 1024).toFixed(1) + ' KB';
}

function isWs(ch) {
  return ch === ' ' || ch === '\t' || ch === '\n' || ch === '\r' || ch === '\f';
}

function isDelim(ch) {
  return isWs(ch) || ch === '(' || ch === ')' || ch === '"' || ch === ';' || ch === "'" || ch === '`' || ch === ',';
}

function highlightLisp(text) {
  var s = text === null || text === undefined ? '' : String(text);
  var out = h('code', {'class': 'lisp-code'});
  var plain = '';
  function flush() {
    if (plain) {
      out.appendChild(document.createTextNode(plain));
      plain = '';
    }
  }
  function emit(cls, str) {
    flush();
    out.appendChild(h('span', {'class': cls}, str));
  }
  var i = 0, n = s.length;
  while (i < n) {
    var ch = s.charAt(i);
    if (isWs(ch)) {
      var ws = i;
      while (i < n && isWs(s.charAt(i))) i++;
      plain += s.slice(ws, i);
      continue;
    }
    if (ch === ';') {
      var cs = i;
      while (i < n && s.charAt(i) !== '\n') i++;
      emit('lisp-tok-comment', s.slice(cs, i));
      continue;
    }
    if (ch === '#' && s.charAt(i + 1) === '|') {
      var bs = i;
      i += 2;
      var depth = 1;
      while (i < n && depth > 0) {
        if (s.charAt(i) === '#' && s.charAt(i + 1) === '|') { depth++; i += 2; }
        else if (s.charAt(i) === '|' && s.charAt(i + 1) === '#') { depth--; i += 2; }
        else i++;
      }
      emit('lisp-tok-comment', s.slice(bs, i));
      continue;
    }
    if (ch === '"') {
      var ss = i;
      i++;
      while (i < n) {
        var c = s.charAt(i);
        if (c === '\\' && i + 1 < n) i += 2;
        else if (c === '"') { i++; break; }
        else i++;
      }
      emit('lisp-tok-str', s.slice(ss, i));
      continue;
    }
    if (ch === '#' && s.charAt(i + 1) === '\\') {
      var chs = i;
      i += 2;
      if (i < n) {
        i++;
        while (i < n && !isDelim(s.charAt(i))) i++;
      }
      emit('lisp-tok-str', s.slice(chs, i));
      continue;
    }
    if (ch === '#' && s.charAt(i + 1) === "'") {
      emit('lisp-tok-quote', "#'");
      i += 2;
      continue;
    }
    if (ch === ',' && s.charAt(i + 1) === '@') {
      emit('lisp-tok-quote', ',@');
      i += 2;
      continue;
    }
    if (ch === "'" || ch === '`' || ch === ',') {
      emit('lisp-tok-quote', ch);
      i++;
      continue;
    }
    if (ch === '#' && s.charAt(i + 1) === '(') {
      emit('lisp-tok-paren', '#(');
      i += 2;
      continue;
    }
    if (ch === '(' || ch === ')') {
      emit('lisp-tok-paren', ch);
      i++;
      continue;
    }
    var as = i;
    while (i < n) {
      var ac = s.charAt(i);
      if (ac === '\\' && i + 1 < n) { i += 2; continue; }
      if (ac === '|') {
        i++;
        while (i < n) {
          if (s.charAt(i) === '\\' && i + 1 < n) i += 2;
          else if (s.charAt(i) === '|') { i++; break; }
          else i++;
        }
        continue;
      }
      if (isDelim(ac)) break;
      i++;
    }
    var tok = s.slice(as, i);
    if (!tok) { plain += ch; i++; continue; }
    var low = tok.toLowerCase();
    if (tok.charAt(0) === ':' && tok.length > 1) {
      emit('lisp-tok-kw', tok);
    } else if (BOOLEANS[low]) {
      emit('lisp-tok-bool', tok);
    } else if (NUM_RE.test(tok)) {
      emit('lisp-tok-num', tok);
    } else {
      var sep = low.lastIndexOf(':');
      var base = sep >= 0 ? low.slice(sep + 1) : low;
      var isUninterned = tok.slice(0, 2) === '#:';
      if (!isUninterned && CORE_FORMS[base]) emit('lisp-tok-form', tok);
      else plain += tok;
    }
  }
  flush();
  return out;
}

function buildLispExportUrl(clusterId, opts) {
  opts = opts || {};
  var scope = opts.scope || 'full';
  var params = ['format=lisp'];
  if (scope === 'entity' && opts.qid) {
    params.push('subgraph=' + encodeURIComponent(opts.qid));
    params.push('hops=0');
    params.push('closed=true');
  } else if (scope === 'neighborhood' && opts.qid) {
    params.push('subgraph=' + encodeURIComponent(opts.qid));
    params.push('hops=1');
    params.push('closed=true');
  } else if (scope === 'schema') {
    params.push('scope=schema');
  }
  var status = opts.status || (opts.activeOnly === false ? 'all' : 'active');
  params.push('status=' + encodeURIComponent(status));
  var just = opts.justifications;
  var justParam = (just === 'auto' || just === 'true' || just === 'false')
    ? just
    : (just ? 'true' : 'false');
  params.push('justifications=' + encodeURIComponent(justParam));
  return '/api/clusters/' + encodeURIComponent(clusterId || '') + '/export?' + params.join('&');
}

function slicePreview(text, maxLines) {
  var raw = text === null || text === undefined ? '' : String(text);
  var limit = typeof maxLines === 'number' && maxLines > 0 ? Math.floor(maxLines) : PREVIEW_LINE_LIMIT;
  if (!raw) return {text: '', truncated: false, shownLines: 0, totalLines: 0};
  var hasTrailingNl = raw.charAt(raw.length - 1) === '\n';
  var lines = (hasTrailingNl ? raw.slice(0, -1) : raw).split('\n');
  var totalLines = lines.length;
  if (totalLines <= limit) {
    return {text: raw, truncated: false, shownLines: totalLines, totalLines: totalLines};
  }
  return {
    text: lines.slice(0, limit).join('\n') + '\n',
    truncated: true,
    shownLines: limit,
    totalLines: totalLines
  };
}

function downloadFilename(clusterId, scope, qid) {
  function safe(x) {
    return String(x || '').replace(/[^A-Za-z0-9._-]+/g, '-').replace(/^-+|-+$/g, '') || 'cluster';
  }
  var base = safe(clusterId);
  if (scope === 'entity' && qid) return base + '-' + safe(String(qid).split('#').pop()) + '.lisp';
  if (scope === 'neighborhood' && qid) return base + '-' + safe(String(qid).split('#').pop()) + '-1hop.lisp';
  if (scope === 'schema') return base + '-schema.lisp';
  return base + '.lisp';
}

function pickDefaultEntity(m) {
  if (!m || !m.sortedEntities) return null;
  var ents = m.sortedEntities();
  for (var i = 0; i < ents.length; i++) {
    if (!ents[i].is_stub) return ents[i].qid;
  }
  return ents.length ? ents[0].qid : null;
}

function entityFromFocus(m, focus) {
  if (!focus || !m) return null;
  if (Cart.presentation && Cart.presentation.isa(focus.type, 'entity') && typeof focus.obj === 'string' && m.entity(focus.obj)) {
    return focus.obj;
  }
  if (focus.type === 'fact' && focus.obj && focus.obj.subject && m.entity(focus.obj.subject)) {
    return focus.obj.subject;
  }
  return null;
}

function resolveEntityInput(m, raw) {
  var q = String(raw || '').trim();
  if (!q || !m) return null;
  if (m.resolveRef) {
    var exact = m.resolveRef(q);
    if (exact) return exact;
  }
  if (m.entity && m.entity(q)) return q;
  var low = q.toLowerCase();
  var ents = m.sortedEntities ? m.sortedEntities() : [];
  for (var i = 0; i < ents.length; i++) {
    var e = ents[i];
    if ((e.slug && e.slug.toLowerCase().indexOf(low) >= 0) ||
        (e.canonical_name && e.canonical_name.toLowerCase().indexOf(low) >= 0) ||
        (e.qid && e.qid.toLowerCase().indexOf(low) >= 0)) {
      return e.qid;
    }
  }
  return null;
}

Cart.lispView = {
  PREVIEW_LINE_LIMIT: PREVIEW_LINE_LIMIT,
  highlightLisp: highlightLisp,
  buildLispExportUrl: buildLispExportUrl,
  slicePreview: slicePreview
};

Cart.registerView({
  id: VIEW, label: 'Lisp', order: 87, needs: ['jsonl'],
  mount: function (el, ctx) {
    var m = ctx.model;
    var clusterId = ctx.cluster || (m && m.id) || '';
    var unmounted = false;
    var seq = 0;
    var selectedQid = entityFromFocus(m, ctx.focus) || pickDefaultEntity(m);
    var scope = selectedQid ? 'entity' : 'full';
    var activeOnly = true;
    var justifications = false;
    var fullText = '';
    var showAll = false;

    var listId = 'lisp-ents-' + (++pickerSeq);
    var dataList = h('datalist', {id: listId});

    function populateEntities() {
      d.clear(dataList);
      if (!m || !m.sortedEntities) return;
      var ents = m.sortedEntities();
      var nonStubs = [], stubs = [];
      ents.forEach(function (e) { (e.is_stub ? stubs : nonStubs).push(e); });
      nonStubs.concat(stubs).slice(0, 5000).forEach(function (e) {
        var meta = (e.type || e.meta_kind || '') + (e.is_stub ? ' (stub)' : '');
        d.add(dataList, h('option', {value: e.qid, label: (e.canonical_name || e.slug) + (meta ? ' · ' + meta : '')}));
      });
    }
    populateEntities();

    var scopeSel = d.select(SCOPES, scope, {'class': 'lisp-scope', 'aria-label': 'Lisp scope'});
    scopeSel.value = scope;

    var entityInput = h('input', {
      type: 'search',
      'class': 'lisp-entity-input',
      list: listId,
      size: 24,
      value: selectedQid || '',
      placeholder: 'filter entity (name, slug, qid)…',
      'aria-label': 'Entity'
    });
    var entityWrap = h('span', {'class': 'lisp-entity-wrap'}, entityInput, dataList);
    var focusChip = h('span', {'class': 'lisp-focus-chip'});

    var activeCb = h('input', {type: 'checkbox', 'class': 'lisp-active-cb', checked: activeOnly, 'aria-label': 'Active only'});
    var justCb = h('input', {type: 'checkbox', 'class': 'lisp-just-cb', checked: justifications, 'aria-label': 'Justifications'});

    var copyBtn = d.button('Copy Lisp', function () {
      if (!fullText) return;
      var pv = slicePreview(fullText, PREVIEW_LINE_LIMIT);
      d.copyText(fullText, {
        title: 'Lisp copied',
        body: fmtInt(pv.totalLines) + ' lines (' + fmtKb(byteLength(fullText)) + ') copied to clipboard.',
        fallbackTitle: 'Copy Lisp',
        ariaLabel: 'Lisp export'
      });
    }, {'class': 'act lisp-copy', title: 'Copy full Lisp text to clipboard'});

    var downloadLink = h('a', {
      'class': 'act lisp-download',
      href: buildLispExportUrl(clusterId, {scope: scope, qid: selectedQid, activeOnly: activeOnly, justifications: justifications}),
      download: downloadFilename(clusterId, scope, selectedQid),
      title: 'Download full .lisp file for current scope & filters'
    }, 'Download .lisp');

    var reloadBtn = d.button('Reload', function () { load(); }, {'class': 'act lisp-reload', title: 'Reload Lisp export from server'});
    var statsEl = h('span', {'class': 'pill lisp-stats', 'aria-live': 'polite'}, 'Loading…');
    var guardEl = h('div', {'class': 'lisp-guard', role: 'status', 'aria-live': 'polite', hidden: true});
    var outputEl = h('div', {'class': 'lisp-output'});

    function currentUrl() {
      return buildLispExportUrl(clusterId, {
        scope: scope,
        qid: selectedQid,
        activeOnly: activeOnly,
        justifications: justifications
      });
    }

    function syncControls() {
      var needsEntity = scope === 'entity' || scope === 'neighborhood';
      scopeSel.value = scope;
      entityWrap.classList.toggle('is-muted', !needsEntity);
      var url = currentUrl();
      downloadLink.setAttribute('href', url);
      downloadLink.setAttribute('download', downloadFilename(clusterId, scope, selectedQid));
      copyBtn.disabled = !fullText;
      if (needsEntity && selectedQid && m && m.entity(selectedQid)) {
        d.replace(focusChip, P(selectedQid, 'entity'));
        focusChip.hidden = false;
      } else {
        d.clear(focusChip);
        focusChip.hidden = true;
      }
    }

    function scopeBadge() {
      if (scope === 'neighborhood') return '1-hop';
      return scope;
    }

    function renderCode() {
      copyBtn.disabled = !fullText;
      if (!fullText) {
        guardEl.hidden = true;
        d.clear(guardEl);
        d.replace(outputEl, h('p', {'class': 'mut lisp-empty'}, 'No Lisp output returned.'));
        d.replace(statsEl, '0 lines · 0.0 KB · ' + scopeBadge());
        return;
      }
      var preview = slicePreview(fullText, PREVIEW_LINE_LIMIT);
      var shownText = (preview.truncated && !showAll) ? preview.text : fullText;
      if (preview.truncated && !showAll) {
        d.guardBanner({
          container: guardEl,
          'class': 'lisp-guard',
          buttonClass: 'lisp-show-all',
          message: 'Showing first ' + fmtInt(preview.shownLines) + ' of ' + fmtInt(preview.totalLines) + ' lines',
          actionLabel: 'Show all ' + fmtInt(preview.totalLines) + ' lines',
          onAction: function () { showAll = true; renderCode(); }
        });
      } else if (preview.truncated && showAll) {
        d.guardBanner({
          container: guardEl,
          'class': 'lisp-guard',
          buttonClass: 'lisp-show-all',
          message: 'Showing all ' + fmtInt(preview.totalLines) + ' lines',
          actionLabel: 'Limit to ' + fmtInt(PREVIEW_LINE_LIMIT) + ' lines',
          onAction: function () { showAll = false; renderCode(); }
        });
      } else {
        guardEl.hidden = true;
        d.clear(guardEl);
      }
      d.replace(outputEl, h('pre', {'class': 'lisp-pre'}, highlightLisp(shownText)));
      d.replace(statsEl, fmtInt(preview.totalLines) + ' lines · ' + fmtKb(byteLength(fullText)) + ' · ' + scopeBadge() +
        (preview.truncated && !showAll ? ' (showing ' + fmtInt(preview.shownLines) + ')' : ''));
    }

    function load() {
      var s = ++seq;
      showAll = false;
      fullText = '';
      syncControls();
      if ((scope === 'entity' || scope === 'neighborhood') && !selectedQid) {
        guardEl.hidden = true;
        d.clear(guardEl);
        d.replace(outputEl, h('p', {'class': 'mut lisp-empty'}, 'No entity selected. Pick an entity above or switch scope to Schema & rules or Full cluster.'));
        d.replace(statsEl, '0 lines · 0.0 KB · ' + scopeBadge());
        return;
      }
      guardEl.hidden = true;
      d.clear(guardEl);
      d.replace(statsEl, 'Loading… · ' + scopeBadge());
      d.replace(outputEl, d.loading('Loading Lisp export…'));
      var url = currentUrl();
      ctx.api.api(url, {raw: true}).then(function (text) {
        if (unmounted || s !== seq) return;
        fullText = String(text === null || text === undefined ? '' : text);
        renderCode();
      }).catch(function (e) {
        if (unmounted || s !== seq) return;
        fullText = '';
        copyBtn.disabled = true;
        guardEl.hidden = true;
        d.clear(guardEl);
        d.replace(statsEl, 'error · ' + scopeBadge());
        d.replace(outputEl, d.fail(e));
      });
    }

    function applyEntityInput() {
      var raw = entityInput.value.trim();
      if (!raw) return;
      var q = resolveEntityInput(m, raw);
      if (!q) {
        if (Cart.toast) Cart.toast('Not found', raw, 'warn');
        return;
      }
      selectedQid = q;
      entityInput.value = q;
      if (scope !== 'entity' && scope !== 'neighborhood') scope = 'entity';
      if (ctx.setFocus) ctx.setFocus(q, 'entity');
      load();
    }

    scopeSel.addEventListener('change', function () {
      scope = scopeSel.value;
      if ((scope === 'entity' || scope === 'neighborhood') && !selectedQid) {
        selectedQid = pickDefaultEntity(m);
        entityInput.value = selectedQid || '';
      }
      load();
    });
    entityInput.addEventListener('change', applyEntityInput);
    entityInput.addEventListener('keydown', function (ev) {
      if (ev.key === 'Enter') { ev.preventDefault(); applyEntityInput(); }
    });
    activeCb.addEventListener('change', function () { activeOnly = activeCb.checked; load(); });
    justCb.addEventListener('change', function () { justifications = justCb.checked; load(); });

    var toolbar = h('div', {'class': 'bar lisp-toolbar'},
      d.field('Scope', scopeSel),
      entityWrap,
      focusChip,
      d.field('Active only', activeCb),
      d.field('Justifications', justCb),
      h('span', {'class': 'lisp-spacer'}),
      statsEl,
      copyBtn,
      downloadLink,
      reloadBtn);

    d.replace(el, h('div', {'class': 'lisp-view'}, toolbar, guardEl, outputEl));
    load();

    return {
      focus: function (obj, type) {
        var q = entityFromFocus(m, {obj: obj, type: type});
        if (!q) return;
        var changed = q !== selectedQid;
        selectedQid = q;
        entityInput.value = q;
        if ((scope === 'entity' || scope === 'neighborhood') && changed) load();
        else syncControls();
      },
      refresh: function (nm, nctx) {
        m = nm || m;
        if (nctx && nctx.cluster) clusterId = nctx.cluster;
        else if (m && m.id) clusterId = m.id;
        populateEntities();
        if (selectedQid && !(m && m.entity(selectedQid))) {
          selectedQid = pickDefaultEntity(m);
          entityInput.value = selectedQid || '';
        }
        if (!selectedQid && (scope === 'entity' || scope === 'neighborhood')) scope = 'full';
        load();
      },
      unmount: function () {
        unmounted = true;
        seq++;
      }
    };
  }
});
