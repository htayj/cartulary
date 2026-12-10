'use strict';
var d = Cart.dom, h = d.h, P = Cart.present;

Cart.registerView({
  id: 'feed', label: 'Review Feed', order: 20,
  mount: function (el, ctx) {
    var unmounted = false, seq = 0;
    var filter = h('input', {placeholder: 'cluster id (optional)', size: '30', value: ctx.cluster || ''});
    var out = h('div', null);
    function load() {
      var s = ++seq;
      d.replace(out, d.loading());
      var q = filter.value.trim();
      ctx.api.api('/api/review-feed' + (q ? '?cluster=' + encodeURIComponent(q) : '')).then(function (r) {
        if (unmounted || s !== seq) return;
        var events = (r.events || []).slice().sort(function (a, b) {
          return String(b.created_at || '').localeCompare(String(a.created_at || ''));
        });
        d.clear(out);
        if (!events.length) d.add(out, h('p', {'class': 'mut'}, 'No events.'));
        d.more(events, 200, function (ev) {
          return h('div', {'class': 'ev'},
            d.pill(ev.kind), ' ', h('strong', null, P(ev.cluster, 'cluster')), ' ',
            h('span', {'class': 'mut'}, (ev.actor || 'unknown actor') + ' · ' + d.fmtDate(ev.created_at)),
            d.raw('Detail', ev.payload));
        }, out);
      }).catch(function (e) { if (!unmounted && s === seq) d.replace(out, d.fail(e)); });
    }
    filter.addEventListener('keydown', function (e) { if (e.key === 'Enter') load(); });
    d.replace(el, h('div', {'class': 'bar'}, d.field('Cluster', filter), d.button('Refresh', load)), out);
    load();
    return {refresh: load, unmount: function () { unmounted = true; }};
  }
});
