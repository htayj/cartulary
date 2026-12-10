'use strict';

const {loadUiFiles} = require('./dom-shim');

const [uiRoot] = process.argv.slice(2);
globalThis.window = globalThis;
loadUiFiles(uiRoot, [
  'core/00-dom.js', 'core/10-api.js', 'core/20-store.js', 'core/30-present.js',
  'lib/layout/common.js', 'lib/layout/relations.js'
]);

const C = 'rel';
const ent = (slug, meta) => ({
  qid: C + '#' + slug, slug, canonical_name: slug.replace(/-/g, ' '),
  meta_kind: meta, type: meta, is_stub: false
});
let n = 0;
const fact = (s, p, o) => ({
  id: 'f' + (++n), subject: C + '#' + s, predicate: p, status: 'active',
  object: typeof o === 'string' && o.startsWith('#') ? {entity: C + o} : {literal: o}
});

const records = {
  entity: [
    ent('pane', 'concept'), ent('application-frame', 'concept'), ent('sheet', 'concept'), ent('port', 'concept'),
    ent('frame-manager', 'concept'), ent('pane-frame', 'relation'), ent('frame-manager-port', 'relation'),
    ent('redisplay', 'operation')
  ],
  fact: [
    fact('pane-frame', 'domain', '#pane'), fact('pane-frame', 'range', '#application-frame'),
    fact('pane-frame', 'cardinality', 'N:1'), fact('pane-frame', 'inverse-slug', 'frame-panes'),
    fact('frame-manager-port', 'domain', '#frame-manager'), fact('frame-manager-port', 'range', '#port'),
    fact('frame-manager-port', 'cardinality', 'N:1'), fact('frame-manager-port', 'relation-kind', 'owns'),
    fact('frame-manager-port', 'forward-verb', 'realizes on'), fact('frame-manager-port', 'inverse-verb', 'hosts'),
    fact('pane', 'structural-relations', '#application-frame'), fact('pane', 'supertype', '#sheet'),
    fact('redisplay', 'mutates', '#pane')
  ]
};

const m = new Cart.store.Model({cluster: {id: C, version: 1}, records}, {layer_kind: 'source-catalog'});
const R = Cart.lib.layout.relations;
const p = R.project(m);
const brief = e => ({
  from: e.from.split('#')[1],
  to: e.to.split('#')[1],
  kind: e.kind,
  label: e.label,
  inverse: e.inverseLabel,
  relator: e.relator ? e.relator.split('#')[1] : null
});
const raw = R.project(m, {collapseRelations: false});
const paths = R.findPaths(m, C + '#sheet', C + '#application-frame', {maxPaths: 3, maxDepth: 6});

console.log(JSON.stringify({
  edges: p.edges.map(brief).sort((a, b) => (a.from + a.to < b.from + b.to ? -1 : 1)),
  hidden: Array.from(p.hidden).map(q => q.split('#')[1]).sort(),
  suppressed: p.suppressed,
  rawDomainRange: raw.edges.filter(e => e.pred === 'domain' || e.pred === 'range').length,
  paths: paths.map(hops => hops.map(h => h.from.split('#')[1] + ' -' + h.label + '-> ' + h.to.split('#')[1]))
}));
