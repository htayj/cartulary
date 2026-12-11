'use strict';

const {FakeEl, installDom, loadUiFiles} = require('./dom-shim');

const [uiRoot] = process.argv.slice(2);
installDom({localStorage: {}});
globalThis.fetch = async () => ({ok: true, status: 200, text: async () => '{}', json: async () => ({})});

// 1. Load core + lib + views WITHOUT cards/view.js
loadUiFiles(uiRoot, [
  'core/00-dom.js', 'core/10-api.js', 'core/20-store.js', 'core/30-present.js',
  'core/40-dialogs.js', 'core/42-cmd.js', 'core/45-edit-queue.js', 'core/50-shell.js', 'core/60-palettes.js',
  'lib/forms/schema-slots.js', 'lib/forms/widgets.js',
  'lib/layout/common.js', 'lib/layout/export.js', 'lib/layout/force.js', 'lib/layout/panzoom.js',
  'lib/layout/attrs.js', 'lib/layout/relations.js', 'lib/layout/relprose.js',
  'lib/layout/layered.js', 'lib/layout/jtms-sim.js', 'lib/query/clauses.js',
  'views/inspector/view.js', 'views/wiki/view.js', 'views/matrix/view.js', 'views/gaps/view.js',
  'views/rules/view.js',
  'views/query/00-engine.js', 'views/query/10-presets.js', 'views/query/20-codec-history.js', 'views/query/view.js',
  'views/graph/00-model.js', 'views/graph/view.js',
  'views/jtms/00-nogoods.js', 'views/jtms/view.js',
  'views/clusters/view.js', 'views/feed/view.js', 'views/compass/view.js', 'views/containment/view.js',
  'views/synthesis-legacy/view.js', 'views/diff/view.js', 'views/miller/view.js', 'views/hierarchy/view.js',
  'views/frame/view.js', 'views/alignment/view.js', 'views/lisp/view.js'
]);

const relproseWithoutCards = !!(Cart.relprose && typeof Cart.relprose.prose === 'function');
const deadViewsShimRemoved = !Cart.views;

// Now load cards/view.js as well to check all 20 view orders
loadUiFiles(uiRoot, ['views/cards/view.js']);

const views = Cart.shell.views().slice();
const viewIds = views.map(v => v.id);
const viewOrders = views.map(v => v.order);
const uniqueOrders = new Set(viewOrders).size === viewOrders.length;

// 2. Shared clauses parser
const CParse = Cart.lib.query.clauses;
const parsedBracket = CParse.parseClauseInput('[?x is-a concept]\n[?x contains ?y]');
const parsedPattern = CParse.parsePatternInput('[?e material iron] [?e ac ?a]');
const parsedJson = CParse.parseClauseInput('[["?a", "uses", "?b"]]');

// 3. Shared Model.prototype helpers
const snap = {
  cluster: {id: 'c1', version: 1, imports: []},
  records: {
    'source-anchor': [
      {id: 'a1', anchor_key: 'src/a.c:10', kind: 'symbol', locator: 'src/a.c:10'}
    ],
    entity: [
      {qid: 'c1#alpha', slug: 'alpha', canonical_name: 'Alpha Widget', meta_kind: 'concept', type: 'widget'},
      {qid: 'c1#beta', slug: 'beta', canonical_name: 'Beta Gadget', meta_kind: 'concept', type: 'gadget'},
      {qid: 'c1#gamma', slug: 'gamma', canonical_name: 'Gamma Widget', meta_kind: 'concept', type: 'widget'},
      {qid: 'c1#rel-owns', slug: 'alpha-owns-beta', canonical_name: 'owns', meta_kind: 'relation', type: 'relation'}
    ],
    fact: [
      {id: 'f1', subject: 'c1#rel-owns', predicate: 'domain', status: 'active', object: {entity: 'c1#alpha'}},
      {id: 'f1b', subject: 'c1#rel-owns', predicate: 'range', status: 'active', object: {entity: 'c1#beta'}},
      {id: 'f1c', subject: 'c1#rel-owns', predicate: 'relation-kind', status: 'active', object: {literal: 'owns'}},
      {id: 'f2', subject: 'c1#alpha', predicate: 'anchored-in', status: 'active', object: {literal: 'src/a.c:10'}}
    ]
  }
};
const m = new Cart.store.Model(snap, {id: 'c1', layer_kind: 'general'});
const tc = m.typeCounts({sort: 'desc'});
const ak = m.anchorKeysFor(['c1#alpha']);
const resolvedSlug = m.resolveRef('alpha');
const resolvedName = m.resolveRef('Beta Gadget');
const resolvedQid = m.resolveRef('c1#gamma');

// 4. gaps/view.js consumes store findings without duplicate get_gaps call
let getGapsCalls = 0;
(async () => {
  const gapsView = views.find(v => v.id === 'gaps');
  const findings = [{kind: 'stub-entity', entity: 'c1#alpha', severity: 'advisory', detail: 'stub'}];
  m.findings = findings;
  m.findingsPromise = Promise.resolve(findings);
  const host = new FakeEl('div');
  const ctx = {
    cluster: {id: 'c1', layer_kind: 'general'},
    model: m,
    store: {
      peek: () => m,
      findings: async () => findings
    },
    api: {
      tool: async name => {
        if (name === 'get_gaps') getGapsCalls++;
        return {findings: [], counts: {}};
      }
    },
    present: Cart.present,
    dom: Cart.dom,
    shell: Cart.shell,
    state: {}
  };
  gapsView.mount(host, ctx);
  await new Promise(r => setTimeout(r, 15));

  // 5. queue.subscribe returns unsubscribe function
  let qCalls = 0;
  const unsub = Cart.cmd.queue.subscribe(() => { qCalls++; });
  Cart.cmd.queue.begin();
  const callsBeforeUnsub = qCalls;
  unsub();
  Cart.cmd.queue.abort();
  const callsAfterUnsub = qCalls;

  // 6. Cart.relprose renders cleanly
  const rp = Cart.relprose.prose(m, 'c1#alpha');

  console.log(JSON.stringify({
    relproseWithoutCards,
    deadViewsShimRemoved,
    viewIds,
    uniqueOrders,
    parsedBracketLen: Array.isArray(parsedBracket) ? parsedBracket.length : 0,
    parsedPatternLen: parsedPattern.clauses && parsedPattern.clauses.length,
    parsedJsonLen: Array.isArray(parsedJson) ? parsedJson.length : 0,
    typeCountsTop: tc.types && tc.types[0] && [tc.types[0].type, tc.types[0].count],
    anchorKeys: ak,
    resolvedSlug,
    resolvedName,
    resolvedQid,
    getGapsCalls,
    unsubWorks: typeof unsub === 'function' && callsAfterUnsub === callsBeforeUnsub,
    relproseRendered: !!(rp && rp.lines && rp.lines.length === 1 && rp.node && rp.node.textContent.includes('Owns') && rp.node.textContent.includes('c1#beta'))
  }));
  process.exit(0);
})().catch(e => { console.error(e); process.exit(1); });
