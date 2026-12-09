'use strict';
var d = Cart.dom;

var MODE_FOR = {'general': 'general', 'source-catalog': 'catalog', 'synthesis': 'synthesize', 'app-design': 'design'};
var DEFAULT_AGENT = 'human:reviewer';

function normalizeAgent(id) {
  var s = String(id || '').trim();
  if (!s) return DEFAULT_AGENT;
  return s.indexOf('human:') === 0 ? s : 'human:' + s;
}
function agent() { return normalizeAgent(d.store('cart.agent')); }
function setAgent(id) {
  var a = normalizeAgent(id);
  d.store('cart.agent', a);
  return a;
}
function hasAgent() { return !!d.store('cart.agent'); }

function api(path, opts) {
  opts = opts || {};
  var init = {method: opts.method || (opts.body === undefined ? 'GET' : 'POST'),
    headers: {'X-Cartulary-Agent': agent()}, credentials: 'same-origin'};
  if (opts.body !== undefined) {
    init.headers['Content-Type'] = 'application/json';
    init.body = JSON.stringify(opts.body);
  }
  return fetch(path, init).then(function (r) {
    return r.text().then(function (t) {
      if (opts.raw) {
        if (!r.ok) { var e1 = new Error('HTTP ' + r.status); e1.status = r.status; throw e1; }
        return t;
      }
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

function tool(name, mode, args) {
  return api('/api/tools/' + name + '?mode=' + encodeURIComponent(mode || 'general'), {body: args || {}});
}

function exportUrl(clusterId, format) {
  return '/api/clusters/' + encodeURIComponent(clusterId) + '/export?format=' + (format || 'jsonl');
}

function parseJsonl(text) {
  var snap = {cluster: null, records: {}};
  String(text).split('\n').forEach(function (line, i) {
    if (!line.trim()) return;
    var rec;
    try { rec = JSON.parse(line); } catch (e) { throw new Error('Export line ' + (i + 1) + ' is not JSON.'); }
    var kind = rec.record;
    if (kind === 'cluster') snap.cluster = rec;
    else (snap.records[kind] = snap.records[kind] || []).push(rec);
  });
  if (!snap.cluster) throw new Error('Export has no cluster record.');
  return snap;
}

function exportJsonl(clusterId) {
  return api('/api/clusters/' + encodeURIComponent(clusterId) + '/export?format=jsonl&justifications=false', {raw: true}).then(parseJsonl);
}

function exportFullJsonl(clusterId) {
  return api('/api/clusters/' + encodeURIComponent(clusterId) + '/export?format=jsonl&justifications=true', {raw: true}).then(parseJsonl);
}

function modeFor(info) { return MODE_FOR[info && info.layer_kind] || 'general'; }

Cart.api = {
  api: api, tool: tool, exportJsonl: exportJsonl, exportFullJsonl: exportFullJsonl, exportUrl: exportUrl, parseJsonl: parseJsonl,
  agent: agent, setAgent: setAgent, hasAgent: hasAgent, modeFor: modeFor, MODE_FOR: MODE_FOR
};
