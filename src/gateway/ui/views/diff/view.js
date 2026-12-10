'use strict';
var d = Cart.dom, h = d.h, P = Cart.present;

function listBlock(title, items, render) {
  return h('div', {'class': 'card'}, h('h3', null, title + ' (' + items.length + ')'),
    items.length ? h('ul', {'class': 'plain'}, items.map(function (x) { return h('li', null, render ? render(x) : (typeof x === 'string' ? P(x, 'entity') : String(x))); }))
      : h('span', {'class': 'mut'}, 'none'));
}

function conflictBlock(title, list) {
  return h('div', {'class': 'card'}, h('h3', null, title + ' (' + list.length + ')'),
    list.length ? list.map(function (c) {
      return h('div', null, d.pill(c.family || 'conflict'), ' ',
        (c.invariants || []).map(function (q, i) { return [i ? ' ⟷ ' : '', P(q, 'entity')]; }),
        c.resolution ? ' → ' + c.resolution : '');
    }) : h('span', {'class': 'mut'}, 'none'));
}

function entities(qids) { return (qids || []).map(function (q, i) { return [i ? ', ' : '', P(q, 'entity')]; }); }

Cart.registerView({
  id: 'diff', label: 'Revision Diff', order: 50,
  mount: function (el, ctx) {
    var unmounted = false, runSeq = 0;
    var out = h('div', null);
    var a = null, b = null;
    function run() {
      if (!a || !a.value || !b.value) { d.replace(out, h('p', {'class': 'mut'}, 'No synthesis revisions.')); return; }
      var s = ++runSeq;
      d.replace(out, d.loading());
      ctx.api.tool('diff_synthesis', 'design', {rev_a: a.value, rev_b: b.value}).then(function (r) {
        if (unmounted || s !== runSeq) return;
        d.clear(out);
        var deltas = Object.keys(r.profile_delta || {});
        d.add(out, h('div', {'class': 'card'}, h('h3', null, 'Profile weight deltas'),
          deltas.length ? h('table', null, h('thead', null, h('tr', null, h('th', null, 'Source'), h('th', null, a.value), h('th', null, b.value))),
            h('tbody', null, deltas.map(function (k) {
              var p = r.profile_delta[k];
              return h('tr', null, h('td', null, P(k, 'cluster')), h('td', null, p[0] === null ? '—' : p[0]), h('td', null, p[1] === null ? '—' : p[1]));
            }))) : h('span', {'class': 'mut'}, 'no change')));
        var op = function (x) {
          return [P(x.source_entity, 'entity'), ': ' + (x.from_operator || '∅') + ' → ' + (x.to_operator || '∅'),
            x.target_entities ? [' [', entities(x.target_entities), ']'] : '', x.by ? [' by ', entities(x.by)] : ''];
        };
        d.add(out, listBlock('Promoted entities', r.promoted || [], op));
        d.add(out, listBlock('Demoted entities', r.demoted || [], op));
        d.add(out, listBlock('Operator changed', r.operator_changed || [], op));
        d.add(out, listBlock('Added targets', r.added_targets || []));
        d.add(out, listBlock('Removed targets', r.removed_targets || []));
        var c = r.conflicts || {};
        d.add(out, conflictBlock('Resolved conflicts', c.resolved || []));
        d.add(out, conflictBlock('Introduced conflicts', c.introduced || []));
        d.add(out, conflictBlock('Still-open conflicts', c.still_open || []));
        var inv = r.invariants || {};
        d.add(out, h('div', {'class': 'card'}, h('h3', null, 'Invariants'),
          'added ' + (inv.added || []).length + ' · dropped ' + (inv.dropped || []).length + ' · unchanged ' + inv.unchanged_count,
          listBlock('Added', inv.added || []), listBlock('Dropped', inv.dropped || [])));
        d.add(out, listBlock('Impacted Layer-3 design entities', r.impacted_design_entities || [], function (x) {
          return [P(x.cluster, 'cluster'), ' · ', P(x.entity, 'entity'), ' ' + x.via + ' ', P(x.target, 'entity'), ' (' + x.status + ')'];
        }));
        d.add(out, d.raw('Raw JSON', r));
      }).catch(function (e) { if (!unmounted && s === runSeq) d.replace(out, d.fail(e)); });
    }
    d.replace(el, d.loading());
    ctx.store.clusters().then(function (clusters) {
      if (unmounted) return;
      var ids = clusters.filter(function (c) { return c.layer_kind === 'synthesis'; }).map(function (c) { return c.id; });
      a = d.select(ids, ids[0], {'aria-label': 'From revision'});
      b = d.select(ids, ids[ids.length - 1], {'aria-label': 'To revision'});
      d.replace(el, h('div', {'class': 'bar'}, d.field('From', a), d.field('To', b), d.button('Diff', run)), out);
      if (a.value && b.value && a.value !== b.value) run();
    }).catch(function (e) { if (!unmounted) d.replace(el, d.fail(e)); });
    return {refresh: function () {}, unmount: function () { unmounted = true; }};
  }
});
