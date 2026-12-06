'use strict';
var d = Cart.dom, h = d.h, P = Cart.present;

Cart.registerView({
  id: 'gaps', label: 'Gaps & Gate', order: 30,
  mount: function (el, ctx) {
    var out = h('div', null);
    var q = h('input', {placeholder: 'entity name', size: '24', 'aria-label': 'Entity name'});
    var type = h('input', {placeholder: 'type slug (list_all)', size: '20', 'aria-label': 'Type slug'});
    var onlyIncomplete = h('input', {type: 'checkbox', 'aria-label': 'Only incomplete'});
    var search = h('div', null);
    var c = ctx.info;
    var mode = ctx.mode;

    function inspect() {
      if (!c) { d.replace(out, h('p', {'class': 'mut'}, 'No cluster selected.')); return; }
      d.replace(out, d.loading());
      var tool = ctx.api.tool;
      var jobs = [tool('get_gaps', mode, {cluster: c.id}).then(function (r) { return ['gaps', r]; })];
      if (c.layer_kind === 'source-catalog') {
        jobs.push(tool('check_catalog_gate', 'catalog', {cluster: c.id}).then(function (r) { return ['gate', r]; }, function (e) { return ['gateError', e]; }));
        jobs.push(tool('get_frontier', 'catalog', {cluster: c.id}).then(function (r) { return ['frontier', r]; }));
      } else if (mode !== 'design') {
        jobs.push(tool('get_frontier', mode, {cluster: c.id}).then(function (r) { return ['frontier', r]; }));
      }
      Promise.all(jobs).then(function (rs) {
        var r = {};
        rs.forEach(function (p) { r[p[0]] = p[1]; });
        var findings = r.gaps.findings || [];
        d.replace(out,
          h('div', {'class': 'card'}, d.pill(c.layer_kind), ' ', d.pill(c.gate_status, c.gate_status), ' v' + c.version,
            r.gate ? h('div', null, 'Catalog gate: ', d.pill(r.gate.gate_status, r.gate.gate_status), ' ',
              Object.keys(r.gate.counters || {}).map(function (k) { return k + '=' + r.gate.counters[k]; }).join('  ')) : null,
            r.gateError ? h('div', {'class': 'mut'}, 'Catalog gate: ', r.gateError.message) : null,
            h('div', {'class': 'mut'}, Object.keys(r.gaps.counts || {}).sort().map(function (k) { return k + ' ' + r.gaps.counts[k]; }).join(' · '))),
          findings.length ? Cart.render.findings(findings) : h('p', {'class': 'mut'}, 'No findings.'),
          r.frontier ? h('div', {'class': 'card'}, h('h3', null, 'Frontier stubs (' + r.frontier.total + ')'),
            d.more(r.frontier.stubs || [], 100, function (s) {
              return h('li', null, P(s.qid, 'entity'), s.inferred_meta_kind ? ' · ' + s.inferred_meta_kind : '',
                h('span', {'class': 'mut'}, ' referenced by ' + (s.referenced_by || []).length + ' fact(s)'));
            }, h('ul', {'class': 'plain'}))) : null,
          d.raw('Raw JSON', r));
      }).catch(function (e) { d.replace(out, d.fail(e)); });
    }

    function runSearch() {
      if (!c) return;
      var t = type.value.trim();
      var job = t
        ? ctx.api.tool('list_all', mode, {cluster: c.id, type: t, only_incomplete: onlyIncomplete.checked})
        : ctx.api.tool('resolve_entity', mode, {cluster: c.id, name: q.value.trim() || ' '});
      d.replace(search, d.loading('Searching…'));
      job.then(function (r) {
        var rows = [];
        if (r.exact) rows.push(h('li', null, h('strong', null, 'exact: '), P(r.exact, 'entity')));
        (r.candidates || []).forEach(function (cand) {
          rows.push(h('li', null, P(cand.qid, 'entity'), h('span', {'class': 'mut'}, ' ' + cand.match_kind + ' ' + Number(cand.score).toFixed(2) +
            (cand.matched_text ? ' "' + cand.matched_text + '"' : ''))));
        });
        (r.entities || []).forEach(function (e) {
          rows.push(h('li', null, P(e.qid, 'entity'), (e.missing_facets || []).length ? h('span', {'class': 'mut'}, ' missing: ' + e.missing_facets.join(', ')) : null));
        });
        d.replace(search, rows.length ? h('ul', {'class': 'plain'}, rows) : h('p', {'class': 'mut'}, 'No matches.'),
          r.degraded ? h('p', {'class': 'mut'}, 'Resolver degraded (' + r.resolver + ').') : null, d.raw('Raw JSON', r));
      }).catch(function (e) { d.replace(search, d.fail(e)); });
    }

    [q, type].forEach(function (i) { i.addEventListener('keydown', function (e) { if (e.key === 'Enter') runSearch(); }); });
    d.replace(el,
      h('div', {'class': 'bar'}, h('strong', null, c ? P(c.id, 'cluster') : 'no cluster'), d.button('Refresh', inspect)),
      out,
      h('h3', null, 'Entity search / browse'),
      h('div', {'class': 'bar'}, q, type, d.field('only incomplete', onlyIncomplete), d.button('Search', runSearch)),
      search);
    inspect();
    return {refresh: function (m, nctx) { c = nctx.info; inspect(); }};
  }
});
