'use strict';
var d = Cart.dom, h = d.h, P = Cart.present;

function conflictBlock(title, list) {
  return h('div', {'class': 'card'}, h('h3', null, title + ' (' + list.length + ')'),
    list.length ? list.map(function (c) {
      return h('div', null, d.pill(c.family || 'conflict'), ' ',
        (c.invariants || []).map(function (q, i) { return [i ? ' ⟷ ' : '', P(q, 'entity')]; }),
        c.resolution ? ' → ' + c.resolution : '');
    }) : h('span', {'class': 'mut'}, 'none'));
}

function clusterSelect(clusters, selected) {
  return d.select(clusters.map(function (c) { return c.id; }), selected, {'aria-label': 'Synthesis cluster'});
}

Cart.registerView({
  id: 'synthesis-legacy', label: 'Synthesis Workbench', order: 40,
  mount: function (el, ctx) {
    var unmounted = false, loadSeq = 0;
    var out = h('div', null);
    var sel = null;
    function load() {
      if (!sel || !sel.value) { d.replace(out, h('p', {'class': 'mut'}, 'No synthesis clusters.')); return; }
      var s = ++loadSeq;
      d.replace(out, d.loading());
      var tool = ctx.api.tool;
      var gaps = tool('get_gaps', 'synthesize', {cluster: sel.value});
      var merge = tool('suggest_merge', 'synthesize', {synth_cluster: sel.value}).then(function (r) { return {ok: r}; }, function (e) { return {err: e}; });
      Promise.all([gaps, merge]).then(function (rs) {
        if (unmounted || s !== loadSeq) return;
        var findings = rs[0].findings || [];
        d.clear(out);
        var m = rs[1];
        if (m.err) {
          d.add(out, h('div', {'class': 'card'}, h('h3', null, 'Suggest-merge unavailable'),
            h('span', {'class': 'mut'}, m.err.status === 404 || m.err.status === 400
              ? 'This backend does not expose suggest_merge yet (' + m.err.message + ').' : m.err.message)));
        } else {
          var r = m.ok, comps = r.components || r.conflict_components || [];
          d.add(out, h('h3', null, 'Conflict components (' + comps.length + ')'));
          comps.forEach(function (comp, i) {
            var skeleton = comp.derivation_skeleton || comp.skeleton || comp.skeletons || null;
            var subjects = comp.invariants || comp.members || [];
            d.add(out, h('div', {'class': 'card'}, h('h3', null, 'Component ' + (i + 1)),
              subjects.length ? h('div', null, subjects.map(function (q, n) { return [n ? ', ' : '', typeof q === 'string' ? P(q, 'entity') : d.pretty(q)]; })) : null,
              h('pre', null, d.pretty(comp)),
              skeleton ? h('div', null, h('strong', null, 'Derivation skeleton'), h('pre', null, d.pretty(skeleton)),
                d.button('Copy JSON', function (ev) {
                  var b = ev.currentTarget;
                  (navigator.clipboard ? navigator.clipboard.writeText(d.pretty(skeleton)) : Promise.reject()).then(
                    function () { b.textContent = 'Copied'; }, function () { b.textContent = 'Copy unavailable'; });
                })) : null));
          });
          d.add(out, d.raw('Raw suggest_merge response', r));
        }
        var stale = findings.filter(function (f) { return f.kind === 'stale-derivation' || f.kind === 're-derivation-prompt'; });
        var promo = findings.filter(function (f) { return /promot/.test(f.kind); });
        d.add(out, h('h3', null, 'Stale derivations (' + stale.length + ')'));
        d.add(out, stale.length ? Cart.render.findings(stale) : h('p', {'class': 'mut'}, 'none'));
        d.add(out, h('h3', null, 'Promotion candidates (' + promo.length + ')'));
        d.add(out, promo.length ? Cart.render.findings(promo) : h('p', {'class': 'mut'}, 'none'));
        d.add(out, h('h3', null, 'All findings'));
        d.add(out, Cart.render.findings(findings));
      }).catch(function (e) { if (!unmounted && s === loadSeq) d.replace(out, d.fail(e)); });
    }
    d.replace(el, d.loading());
    ctx.store.clusters().then(function (clusters) {
      if (unmounted) return;
      var synth = clusters.filter(function (c) { return c.layer_kind === 'synthesis'; });
      var initial = synth.some(function (c) { return c.id === ctx.cluster; }) ? ctx.cluster : (synth[0] && synth[0].id);
      sel = clusterSelect(synth, initial);
      sel.addEventListener('change', load);
      d.replace(el, h('div', {'class': 'bar'}, d.field('Synthesis cluster', sel), d.button('Refresh', load)), out);
      load();
    }).catch(function (e) { if (!unmounted) d.replace(el, d.fail(e)); });
    return {refresh: function () { if (sel) load(); }, unmount: function () { unmounted = true; }};
  }
});
