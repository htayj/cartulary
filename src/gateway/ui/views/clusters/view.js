'use strict';
var d = Cart.dom, h = d.h, P = Cart.present;

Cart.registerView({
  id: 'clusters', label: 'Clusters', order: 10,
  mount: function (el, ctx) {
    var unmounted = false, seq = 0;
    function render(force) {
      var s = ++seq;
      d.replace(el, d.loading());
      ctx.store.clusters(force).then(function (clusters) {
        if (unmounted || s !== seq) return;
        var rows = clusters.map(function (c) {
          return h('tr', {'class': c.id === ctx.cluster ? 'current' : null},
            h('td', null, h('strong', null, P(c.id, 'cluster')), h('div', {'class': 'mut'}, c.description || '')),
            h('td', null, d.pill(c.layer_kind)),
            h('td', null, d.pill(c.gate_status, c.gate_status)),
            h('td', null, c.version),
            h('td', null, c.parent_revision ? P(c.parent_revision, 'cluster') : ''),
            h('td', null, (c.imports || []).map(function (i, n) { return [n ? ', ' : '', P(i, 'cluster')]; })),
            h('td', null, h('a', {href: ctx.api.exportUrl(c.id, 'trig'), download: ''}, 'TriG'), ' ',
              h('a', {href: ctx.api.exportUrl(c.id, 'jsonl'), download: ''}, 'JSONL'), ' ',
              h('a', {href: ctx.api.exportUrl(c.id, 'lisp'), download: ''}, 'Lisp'), ' ',
              h('a', {href: ctx.api.exportUrl(c.id, 'statice'), download: ''}, 'Statice'), ' ',
              h('a', {href: ctx.api.exportUrl(c.id, 'joshua'), download: ''}, 'Joshua')));
        });
        d.replace(el,
          h('div', {'class': 'bar'}, d.button('Refresh', function () { render(true); }), h('span', {'class': 'mut'}, clusters.length + ' clusters')),
          h('table', null,
            h('thead', null, h('tr', null, ['Cluster', 'Layer', 'Gate', 'Version', 'Parent revision', 'Imports', 'Export'].map(function (t) { return h('th', null, t); }))),
            h('tbody', null, rows)),
          d.raw('Raw JSON', clusters));
      }).catch(function (e) { if (!unmounted && s === seq) d.replace(el, d.fail(e)); });
    }
    render(false);
    return {refresh: function () { render(false); }, unmount: function () { unmounted = true; }};
  }
});
