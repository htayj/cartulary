(in-package #:cartulary.gateway)

(defparameter *ui-style* "
:root{color-scheme:light dark;--bg:#fafaf7;--fg:#1c1c1a;--mut:#6b6b64;--line:#d9d8d0;--card:#fff;--acc:#1f5f8b;--ok:#2e7d32;--warn:#a15c00;--bad:#b3261e;--code:#f0efe8}
@media (prefers-color-scheme:dark){:root{--bg:#161614;--fg:#e8e7e0;--mut:#9a998f;--line:#34332e;--card:#1e1e1b;--acc:#7cb7e0;--ok:#7fcf84;--warn:#e5a84a;--bad:#f2867f;--code:#262622}}
*{box-sizing:border-box}
body{margin:0;background:var(--bg);color:var(--fg);font:14px/1.5 ui-sans-serif,system-ui,sans-serif}
header{padding:14px 24px 0;border-bottom:1px solid var(--line)}
header h1{margin:0;font:600 17px/1.3 ui-serif,Georgia,serif}
header p{margin:0 0 8px;color:var(--mut);font-size:12px}
nav{display:flex;gap:2px;flex-wrap:wrap}
nav button{background:none;border:0;border-bottom:2px solid transparent;color:var(--mut);padding:8px 14px;font:inherit;cursor:pointer}
nav button[aria-selected=true]{color:var(--fg);border-color:var(--acc)}
main{padding:20px 24px;max-width:1200px}
.bar{display:flex;gap:8px;align-items:center;flex-wrap:wrap;margin-bottom:14px}
input,select,button.act,textarea{font:inherit;color:var(--fg);background:var(--card);border:1px solid var(--line);border-radius:4px;padding:5px 9px}
button.act{cursor:pointer}
button.act:hover{border-color:var(--acc)}
table{border-collapse:collapse;width:100%;background:var(--card);border:1px solid var(--line)}
th,td{text-align:left;padding:7px 10px;border-bottom:1px solid var(--line);vertical-align:top}
th{font-weight:600;color:var(--mut);font-size:12px;text-transform:uppercase;letter-spacing:.04em}
.pill{display:inline-block;padding:1px 8px;border-radius:10px;border:1px solid var(--line);font-size:12px;white-space:nowrap}
.ready{color:var(--ok);border-color:var(--ok)}.draft,.advisory{color:var(--warn);border-color:var(--warn)}
.blocked,.blocking,.stale-under-reweight{color:var(--bad);border-color:var(--bad)}
.mut{color:var(--mut)}
.card{background:var(--card);border:1px solid var(--line);border-radius:4px;padding:10px 14px;margin-bottom:10px}
.card h3{margin:0 0 6px;font-size:13px}
pre{background:var(--code);padding:8px 10px;overflow:auto;margin:6px 0;border-radius:4px;font:12px/1.45 ui-monospace,monospace;white-space:pre-wrap;word-break:break-word}
details>summary{cursor:pointer;color:var(--acc)}
.err{color:var(--bad);border:1px solid var(--bad);padding:8px 12px;border-radius:4px}
.ev{border-left:3px solid var(--line);padding:4px 0 4px 12px;margin-bottom:8px}
a{color:var(--acc)}
ul.plain{margin:4px 0;padding-left:18px}
")

(defparameter *ui-script* "
'use strict';
var MODE_FOR = {'general':'general','source-catalog':'catalog','synthesis':'synthesize','app-design':'design'};
var root = document.getElementById('view');
function h(tag, attrs) {
  var el = document.createElement(tag);
  if (attrs) Object.keys(attrs).forEach(function (k) {
    if (k === 'class') el.className = attrs[k];
    else if (k.slice(0, 2) === 'on') el.addEventListener(k.slice(2), attrs[k]);
    else el.setAttribute(k, attrs[k]);
  });
  for (var i = 2; i < arguments.length; i++) add(el, arguments[i]);
  return el;
}
function add(el, c) {
  if (c === null || c === undefined || c === false) return;
  if (Array.isArray(c)) { c.forEach(function (x) { add(el, x); }); return; }
  el.appendChild(c instanceof Node ? c : document.createTextNode(String(c)));
}
function pill(text, cls) { return h('span', {'class': 'pill ' + (cls || '')}, text); }
function pretty(v) { return JSON.stringify(v, null, 2); }
function raw(title, v) { return h('details', null, h('summary', null, title), h('pre', null, pretty(v))); }
function clear(el) { while (el.firstChild) el.removeChild(el.firstChild); }
function show(node) { clear(root); add(root, node); }
function fail(e) { return h('div', {'class': 'err'}, e && e.message ? e.message : String(e)); }
function api(path, opts) {
  opts = opts || {};
  var init = {method: opts.body === undefined ? 'GET' : 'POST', headers: {}};
  if (opts.body !== undefined) { init.headers['Content-Type'] = 'application/json'; init.body = JSON.stringify(opts.body); }
  return fetch(path, init).then(function (r) {
    return r.text().then(function (t) {
      var data = null;
      try { data = t ? JSON.parse(t) : null; } catch (e) { data = null; }
      if (!r.ok) {
        var err = new Error(data && data.error && data.error.message ? data.error.message : 'HTTP ' + r.status);
        err.status = r.status; err.data = data; throw err;
      }
      return data === null ? t : data;
    });
  });
}
function tool(name, mode, args) { return api('/api/tools/' + name + '?mode=' + mode, {body: args || {}}); }
function loading() { show(h('p', {'class': 'mut'}, 'Loading...')); }
function clusterMode(c) { return MODE_FOR[c.layer_kind] || 'general'; }
function listClusters() { return tool('list_clusters', 'general').then(function (r) { return r.clusters || []; }); }
function clusterSelect(clusters, filter, selected) {
  var sel = h('select', null);
  clusters.filter(filter || function () { return true; }).forEach(function (c) {
    var o = h('option', {value: c.id}, c.id);
    if (c.id === selected) o.selected = true;
    sel.appendChild(o);
  });
  return sel;
}
function field(label, control) { return h('label', {'class': 'mut'}, label + ' ', control); }

function viewClusters() {
  loading();
  listClusters().then(function (clusters) {
    var rows = clusters.map(function (c) {
      var base = '/api/clusters/' + encodeURIComponent(c.id) + '/export?format=';
      return h('tr', null,
        h('td', null, h('strong', null, c.id), h('div', {'class': 'mut'}, c.description || '')),
        h('td', null, pill(c.layer_kind)),
        h('td', null, pill(c.gate_status, c.gate_status)),
        h('td', null, c.version),
        h('td', null, c.parent_revision || ''),
        h('td', null, (c.imports || []).join(', ')),
        h('td', null, h('a', {href: base + 'trig', download: ''}, 'TriG'), ' ', h('a', {href: base + 'jsonl', download: ''}, 'JSONL')));
    });
    show(h('div', null,
      h('div', {'class': 'bar'}, h('button', {'class': 'act', onclick: viewClusters}, 'Refresh'), h('span', {'class': 'mut'}, clusters.length + ' clusters')),
      h('table', null,
        h('thead', null, h('tr', null, ['Cluster', 'Layer', 'Gate', 'Version', 'Parent revision', 'Imports', 'Export'].map(function (t) { return h('th', null, t); }))),
        h('tbody', null, rows)),
      raw('Raw JSON', clusters)));
  }).catch(function (e) { show(fail(e)); });
}

function viewFeed() {
  var filter = h('input', {placeholder: 'cluster id (optional)', size: '30'});
  var out = h('div', null);
  function load() {
    clear(out); add(out, h('p', {'class': 'mut'}, 'Loading...'));
    var q = filter.value.trim();
    api('/api/review-feed' + (q ? '?cluster=' + encodeURIComponent(q) : '')).then(function (r) {
      var events = (r.events || []).slice().sort(function (a, b) {
        return String(b.created_at || '').localeCompare(String(a.created_at || ''));
      });
      clear(out);
      if (!events.length) add(out, h('p', {'class': 'mut'}, 'No events.'));
      events.forEach(function (ev) {
        add(out, h('div', {'class': 'ev'},
          pill(ev.kind), ' ', h('strong', null, ev.cluster), ' ',
          h('span', {'class': 'mut'}, (ev.actor || 'unknown actor') + ' · ' + (ev.created_at || '')),
          raw('Detail', ev.payload)));
      });
    }).catch(function (e) { clear(out); add(out, fail(e)); });
  }
  show(h('div', null, h('div', {'class': 'bar'}, field('Cluster', filter), h('button', {'class': 'act', onclick: load}, 'Refresh')), out));
  filter.addEventListener('keydown', function (e) { if (e.key === 'Enter') load(); });
  load();
}

function groupFindings(findings) {
  var groups = {};
  findings.forEach(function (f) {
    var s = f.severity || 'advisory';
    groups[s] = groups[s] || {};
    (groups[s][f.kind] = groups[s][f.kind] || []).push(f);
  });
  return h('div', null, ['blocking', 'advisory'].concat(Object.keys(groups).filter(function (s) { return s !== 'blocking' && s !== 'advisory'; })).map(function (sev) {
    if (!groups[sev]) return null;
    return h('div', null, h('h3', null, pill(sev, sev), ' ', Object.keys(groups[sev]).reduce(function (n, k) { return n + groups[sev][k].length; }, 0) + ' findings'),
      Object.keys(groups[sev]).sort().map(function (kind) {
        return h('div', {'class': 'card'}, h('h3', null, kind + ' (' + groups[sev][kind].length + ')'),
          h('ul', {'class': 'plain'}, groups[sev][kind].map(function (f) {
            return h('li', null, (f.subjects || []).join(', ') || '(cluster)', f.detail ? raw('detail', f.detail) : null);
          })));
      }));
  }));
}

function viewInspector() {
  loading();
  listClusters().then(function (clusters) {
    var sel = clusterSelect(clusters);
    var out = h('div', null);
    var q = h('input', {placeholder: 'entity name', size: '24'});
    var type = h('input', {placeholder: 'type slug (list_all)', size: '20'});
    var search = h('div', null);
    function current() { return clusters.filter(function (c) { return c.id === sel.value; })[0]; }
    function inspect() {
      var c = current();
      if (!c) { clear(out); add(out, h('p', {'class': 'mut'}, 'No clusters.')); return; }
      var m = clusterMode(c);
      clear(out); add(out, h('p', {'class': 'mut'}, 'Loading...'));
      var jobs = [tool('get_gaps', m, {cluster: c.id}).then(function (r) { return ['gaps', r]; })];
      if (c.layer_kind === 'source-catalog') {
        jobs.push(tool('check_catalog_gate', 'catalog', {cluster: c.id}).then(function (r) { return ['gate', r]; }));
        jobs.push(tool('get_frontier', 'catalog', {cluster: c.id}).then(function (r) { return ['frontier', r]; }));
      } else if (m !== 'design') {
        jobs.push(tool('get_frontier', m, {cluster: c.id}).then(function (r) { return ['frontier', r]; }));
      }
      Promise.all(jobs).then(function (rs) {
        var d = {}; rs.forEach(function (p) { d[p[0]] = p[1]; });
        clear(out);
        add(out, h('div', {'class': 'card'}, pill(c.layer_kind), ' ', pill(c.gate_status, c.gate_status), ' v' + c.version,
          d.gate ? h('div', null, 'Catalog gate: ', pill(d.gate.gate_status, d.gate.gate_status), ' ',
            Object.keys(d.gate.counters || {}).map(function (k) { return k + '=' + d.gate.counters[k]; }).join('  ')) : null));
        add(out, groupFindings(d.gaps.findings || []));
        if (!(d.gaps.findings || []).length) add(out, h('p', {'class': 'mut'}, 'No findings.'));
        if (d.frontier) add(out, h('div', {'class': 'card'}, h('h3', null, 'Frontier stubs (' + d.frontier.total + ')'),
          h('ul', {'class': 'plain'}, (d.frontier.stubs || []).map(function (s) { return h('li', null, s.qid, s.inferred_meta_kind ? ' · ' + s.inferred_meta_kind : ''); }))));
        add(out, raw('Raw JSON', d));
      }).catch(function (e) { clear(out); add(out, fail(e)); });
    }
    function runSearch() {
      var c = current(); if (!c) return;
      var m = clusterMode(c);
      var job = type.value.trim()
        ? tool('list_all', m, {cluster: c.id, type: type.value.trim()})
        : tool('resolve_entity', m, {cluster: c.id, name: q.value.trim() || ' '});
      clear(search); add(search, h('p', {'class': 'mut'}, 'Searching...'));
      job.then(function (r) { clear(search); add(search, h('pre', null, pretty(r))); })
        .catch(function (e) { clear(search); add(search, fail(e)); });
    }
    sel.addEventListener('change', inspect);
    show(h('div', null,
      h('div', {'class': 'bar'}, field('Cluster', sel), h('button', {'class': 'act', onclick: inspect}, 'Refresh')),
      out,
      h('h3', null, 'Entity search / browse'),
      h('div', {'class': 'bar'}, q, type, h('button', {'class': 'act', onclick: runSearch}, 'Search')),
      search));
    inspect();
  }).catch(function (e) { show(fail(e)); });
}

function conflictBlock(title, list) {
  return h('div', {'class': 'card'}, h('h3', null, title + ' (' + list.length + ')'),
    list.length ? list.map(function (c) {
      return h('div', null, pill(c.family || 'conflict'), ' ', (c.invariants || []).join(' ⟷ '), c.resolution ? ' → ' + c.resolution : '');
    }) : h('span', {'class': 'mut'}, 'none'));
}

function viewSynthesis() {
  loading();
  listClusters().then(function (clusters) {
    var sel = clusterSelect(clusters, function (c) { return c.layer_kind === 'synthesis'; });
    var out = h('div', null);
    function load() {
      if (!sel.value) { clear(out); add(out, h('p', {'class': 'mut'}, 'No synthesis clusters.')); return; }
      clear(out); add(out, h('p', {'class': 'mut'}, 'Loading...'));
      var gaps = tool('get_gaps', 'synthesize', {cluster: sel.value});
      var merge = tool('suggest_merge', 'synthesize', {cluster: sel.value}).then(function (r) { return {ok: r}; }, function (e) { return {err: e}; });
      Promise.all([gaps, merge]).then(function (rs) {
        var findings = rs[0].findings || [];
        clear(out);
        var m = rs[1];
        if (m.err) {
          add(out, h('div', {'class': 'card'}, h('h3', null, 'Suggest-merge unavailable'),
            h('span', {'class': 'mut'}, m.err.status === 404 || m.err.status === 400
              ? 'This backend does not expose suggest_merge yet (' + m.err.message + ').' : m.err.message)));
        } else {
          var r = m.ok, comps = r.components || r.conflict_components || [];
          add(out, h('h3', null, 'Conflict components (' + comps.length + ')'));
          comps.forEach(function (comp, i) {
            var skeleton = comp.derivation_skeleton || comp.skeleton || comp.skeletons || null;
            add(out, h('div', {'class': 'card'}, h('h3', null, 'Component ' + (i + 1)), h('pre', null, pretty(comp)),
              skeleton ? h('div', null, h('strong', null, 'Derivation skeleton'), h('pre', null, pretty(skeleton)),
                h('button', {'class': 'act', onclick: function (ev) {
                  var b = ev.target;
                  (navigator.clipboard ? navigator.clipboard.writeText(pretty(skeleton)) : Promise.reject()).then(function () { b.textContent = 'Copied'; }, function () { b.textContent = 'Copy unavailable'; });
                }}, 'Copy JSON')) : null));
          });
          add(out, raw('Raw suggest_merge response', r));
        }
        var stale = findings.filter(function (f) { return f.kind === 'stale-derivation' || f.kind === 're-derivation-prompt'; });
        var promo = findings.filter(function (f) { return /promot/.test(f.kind); });
        add(out, h('h3', null, 'Stale derivations (' + stale.length + ')'));
        add(out, stale.length ? groupFindings(stale) : h('p', {'class': 'mut'}, 'none'));
        add(out, h('h3', null, 'Promotion candidates (' + promo.length + ')'));
        add(out, promo.length ? groupFindings(promo) : h('p', {'class': 'mut'}, 'none'));
        add(out, h('h3', null, 'All findings'));
        add(out, groupFindings(findings));
      }).catch(function (e) { clear(out); add(out, fail(e)); });
    }
    sel.addEventListener('change', load);
    show(h('div', null, h('div', {'class': 'bar'}, field('Synthesis cluster', sel), h('button', {'class': 'act', onclick: load}, 'Refresh')), out));
    load();
  }).catch(function (e) { show(fail(e)); });
}

function listBlock(title, items, render) {
  return h('div', {'class': 'card'}, h('h3', null, title + ' (' + items.length + ')'),
    items.length ? h('ul', {'class': 'plain'}, items.map(function (x) { return h('li', null, render ? render(x) : String(x)); })) : h('span', {'class': 'mut'}, 'none'));
}

function viewDiff() {
  loading();
  listClusters().then(function (clusters) {
    var synth = function (c) { return c.layer_kind === 'synthesis'; };
    var a = clusterSelect(clusters, synth), b = clusterSelect(clusters, synth);
    if (b.options.length > 1) b.selectedIndex = b.options.length - 1;
    var out = h('div', null);
    function run() {
      if (!a.value || !b.value) { clear(out); add(out, h('p', {'class': 'mut'}, 'No synthesis revisions.')); return; }
      clear(out); add(out, h('p', {'class': 'mut'}, 'Loading...'));
      tool('diff_synthesis', 'design', {rev_a: a.value, rev_b: b.value}).then(function (d) {
        clear(out);
        var deltas = Object.keys(d.profile_delta || {});
        add(out, h('div', {'class': 'card'}, h('h3', null, 'Profile weight deltas'),
          deltas.length ? h('table', null, h('thead', null, h('tr', null, h('th', null, 'Source'), h('th', null, a.value), h('th', null, b.value))),
            h('tbody', null, deltas.map(function (k) { var p = d.profile_delta[k]; return h('tr', null, h('td', null, k), h('td', null, p[0] === null ? '—' : p[0]), h('td', null, p[1] === null ? '—' : p[1])); })))
            : h('span', {'class': 'mut'}, 'no change')));
        var op = function (x) { return x.source_entity + ': ' + (x.from_operator || '∅') + ' → ' + (x.to_operator || '∅') + (x.target_entities ? ' [' + x.target_entities.join(', ') + ']' : '') + (x.by ? ' by ' + x.by.join(', ') : ''); };
        add(out, listBlock('Promoted entities', d.promoted || [], op));
        add(out, listBlock('Demoted entities', d.demoted || [], op));
        add(out, listBlock('Operator changed', d.operator_changed || [], op));
        add(out, listBlock('Added targets', d.added_targets || []));
        add(out, listBlock('Removed targets', d.removed_targets || []));
        var c = d.conflicts || {};
        add(out, conflictBlock('Resolved conflicts', c.resolved || []));
        add(out, conflictBlock('Introduced conflicts', c.introduced || []));
        add(out, conflictBlock('Still-open conflicts', c.still_open || []));
        var inv = d.invariants || {};
        add(out, h('div', {'class': 'card'}, h('h3', null, 'Invariants'),
          'added ' + (inv.added || []).length + ' · dropped ' + (inv.dropped || []).length + ' · unchanged ' + inv.unchanged_count,
          listBlock('Added', inv.added || []), listBlock('Dropped', inv.dropped || [])));
        add(out, listBlock('Impacted Layer-3 design entities', d.impacted_design_entities || [], function (x) {
          return x.cluster + ' · ' + x.entity + ' ' + x.via + ' ' + x.target + ' (' + x.status + ')';
        }));
        add(out, raw('Raw JSON', d));
      }).catch(function (e) { clear(out); add(out, fail(e)); });
    }
    show(h('div', null, h('div', {'class': 'bar'}, field('From', a), field('To', b), h('button', {'class': 'act', onclick: run}, 'Diff')), out));
    if (a.value && b.value && a.value !== b.value) run();
  }).catch(function (e) { show(fail(e)); });
}

var VIEWS = [['clusters', 'Clusters', viewClusters], ['feed', 'Review Feed', viewFeed], ['inspector', 'Inspector & Gaps', viewInspector],
  ['synthesis', 'Synthesis Workbench', viewSynthesis], ['diff', 'Revision Diff', viewDiff]];
var nav = document.getElementById('nav');
function select(id) {
  var v = VIEWS.filter(function (x) { return x[0] === id; })[0] || VIEWS[0];
  Array.prototype.forEach.call(nav.children, function (b) { b.setAttribute('aria-selected', String(b.getAttribute('data-view') === v[0])); });
  v[2]();
}
VIEWS.forEach(function (v) {
  nav.appendChild(h('button', {'data-view': v[0], 'aria-selected': 'false', onclick: function () { location.hash = v[0]; }}, v[1]));
});
window.addEventListener('hashchange', function () { select(location.hash.slice(1)); });
select(location.hash.slice(1));
")

(defun render-ui-page (nonce)
  (format nil "<!DOCTYPE html>
<html lang=\"en\"><head><meta charset=\"utf-8\">
<meta name=\"viewport\" content=\"width=device-width,initial-scale=1\">
<title>Cartulary — Review</title>
<style nonce=\"~A\">~A</style></head>
<body><header><h1>Cartulary</h1><p>Institutional Knowledge &amp; Synthesis Ledger</p><nav id=\"nav\"></nav></header>
<main id=\"view\"></main>
<script nonce=\"~A\">~A</script></body></html>"
          nonce *ui-style* nonce *ui-script*))

(defun serve-ui ()
  (let ((nonce (remove #\- (princ-to-string (uuid:make-v4-uuid)))))
    (setf (hunchentoot:content-type*) "text/html; charset=utf-8"
          (hunchentoot:header-out :cache-control) "no-store"
          (hunchentoot:header-out :x-content-type-options) "nosniff"
          (hunchentoot:header-out :referrer-policy) "no-referrer"
          (hunchentoot:header-out :content-security-policy)
          (format nil "default-src 'none'; script-src 'nonce-~A'; style-src 'nonce-~A'; connect-src 'self'; base-uri 'none'; form-action 'none'; frame-ancestors 'none'"
                  nonce nonce))
    (render-ui-page nonce)))
