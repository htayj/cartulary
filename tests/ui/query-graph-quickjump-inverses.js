'use strict';

const {FakeEl, installDom, loadUiFiles} = require('./dom-shim');

const [uiRoot] = process.argv.slice(2);
installDom();

loadUiFiles(uiRoot, [
  'core/00-dom.js', 'core/10-api.js', 'core/20-store.js', 'core/30-present.js',
  'core/40-dialogs.js', 'core/42-cmd.js', 'core/45-edit-queue.js', 'core/50-shell.js', 'core/60-palettes.js',
  'lib/layout/attrs.js', 'lib/layout/common.js', 'lib/layout/force.js', 'lib/layout/panzoom.js',
  'lib/layout/relations.js', 'lib/layout/relprose.js', 'lib/query/clauses.js',
  'views/query/00-engine.js', 'views/query/10-presets.js', 'views/query/20-codec-history.js', 'views/query/view.js',
  'views/graph/00-model.js', 'views/graph/view.js',
  'views/inspector/view.js', 'views/cards/view.js', 'views/compass/view.js'
]);

const C = 'nh';
let fid = 0;
const ent = (slug, name, type, summary, extra) => Object.assign({
  qid: C + '#' + slug, slug, canonical_name: name, meta_kind: 'concept',
  type, summary: summary || '', is_stub: false
}, extra || {});
const fact = (s, p, o, extra) => Object.assign({
  id: 'f' + (++fid), subject: C + '#' + s, predicate: p, status: 'active',
  source_ref: 'nethack-5.0.0:src/objects.c',
  object: o === null ? {absent: true} : (typeof o === 'string' && o.startsWith('#') ? {entity: C + o} : {literal: o})
}, extra || {});

const entities = [
  ent('mat-iron', 'Iron', 'material', 'Ferrous metal'),
  ent('mat-copper', 'Copper', 'material', 'Conductive reddish metal'),
  ent('dsm-silver', 'Silver Dragon Scale Mail', 'item', 'Reflective dragon armor', {aliases: ['SDSM', 'silver armor']}),
  ent('mithril-coat', 'Elven Mithril-coat', 'item', 'Rustproof elven mail'),
  ent('plate-mail', 'Plate Mail', 'item', 'Heavy iron armor'),
  ent('leather-armor', 'Leather Armor', 'item', 'Light armor'),
  ent('rust-monster', 'Rust Monster', 'monster', 'Eats ferrous metal'),
  ent('xorn', 'Xorn', 'monster', 'Phases through rock and eats metal'),
  ent('acid-blob', 'Acid Blob', 'monster', 'Passive acidic blob'),
  ent('newt', 'Newt', 'monster', 'Harmless dungeon lizard'),
  ent('dwarf', 'Dwarf', 'monster', 'Peaceful miner'),
  ent('gnome', 'Gnome', 'monster', 'Small mines dweller'),
  ent('petrification', 'Petrification', 'instadeath', 'Turned to stone'),
  ent('sliming', 'Sliming', 'instadeath', 'Turned into green slime'),
  ent('drawbridge', 'Drawbridge Crush', 'instadeath', 'Crushed under drawbridge'),
  ent('elbereth', 'Engraving Elbereth', 'tactic', 'Wards off most monsters'),
  ent('price-id', 'Price Identification', 'tactic', 'Identify items by shop prices'),
  ent('altar-id', 'Altar BUC Testing', 'tactic', 'Drop items on altar to check BUC')
];
for (let i = 1; i <= 20; i++) {
  entities.push(ent('eater-' + String(i).padStart(2, '0'), 'Copper Eater ' + i, 'monster', 'Eats copper'));
}

const facts = [
  // Items (concrete type 'item' under abstract supertype 'item-category')
  fact('dsm-silver', 'ac-base', 9), fact('dsm-silver', 'rusts', false),
  fact('mithril-coat', 'ac-base', 5), fact('mithril-coat', 'rusts', false),
  fact('plate-mail', 'ac-base', 7), fact('plate-mail', 'rusts', true),
  fact('leather-armor', 'ac-base', 2), fact('leather-armor', 'rusts', false),
  // Monsters (concrete type 'monster' under abstract supertype 'creature')
  fact('rust-monster', 'eats-material', '#mat-iron'),
  fact('xorn', 'eats-material', '#mat-iron'),
  fact('mat-iron', 'eaten-by', '#xorn'), // already explicit -> must NOT be duplicated in inferredInverseFacts!
  fact('newt', 'eats-material', '#mat-iron', {status: 'retracted'}), // retracted -> must NOT be inferred!
  fact('acid-blob', 'eats-material', null), // absent -> must NOT be inferred!
  fact('dwarf', 'eats-material', 'nh#mat-iron'), // literal (not entity!) -> must NOT be inferred!
  fact('acid-blob', 'corpse-effect', null),
  fact('newt', 'corpse-effect', 'energy boost'),
  fact('dwarf', 'allied-with', '#gnome'), // bidirectional -> infers gnome allied-with dwarf
  // Instadeaths (bool)
  fact('petrification', 'life-saving-works', true),
  fact('sliming', 'life-saving-works', false),
  fact('drawbridge', 'life-saving-works', false),
  // Tactics (entity + categorical)
  fact('elbereth', 'counters', '#rust-monster'),
  fact('price-id', 'counters', '#rust-monster'),
  fact('elbereth', 'stage', 'early'),
  fact('price-id', 'stage', 'early'),
  fact('altar-id', 'stage', 'mid')
];
for (let i = 1; i <= 20; i++) {
  facts.push(fact('eater-' + String(i).padStart(2, '0'), 'eats-material', '#mat-copper'));
}

const schemaCards = [
  {type: 'item-category', meta_kind: 'concept', expected_predicates: ['weight']},
  {type: 'item', parent_type: 'item-category', meta_kind: 'concept', expected_predicates: ['ac-base', 'rusts']},
  {type: 'creature', meta_kind: 'concept', expected_predicates: []},
  {type: 'monster', parent_type: 'creature', meta_kind: 'concept', expected_predicates: ['corpse-effect']},
  {type: 'instadeath', meta_kind: 'concept', expected_predicates: ['life-saving-works']},
  {type: 'tactic', meta_kind: 'concept', expected_predicates: ['stage']}
];
const predicateDefs = [
  {slug: 'eats-material', cardinality: 'multi', value_kind: 'entity', inverse: 'eaten-by'},
  {slug: 'counters', cardinality: 'multi', value_kind: 'entity', inverse_slug: 'countered-by'},
  {slug: 'allied-with', cardinality: 'multi', value_kind: 'entity', bidirectional: true}
];

const m = new Cart.store.Model({
  cluster: {id: C, version: 7},
  records: {entity: entities, fact: facts, 'schema-card': schemaCards, 'predicate-def': predicateDefs}
}, {layer_kind: 'general'});
Cart.state.model = m;

// 1. Concrete & diverse Query examples
const Q = Cart.queryView;
const examples = Q.buildExamples(m);
const exTypes = examples.map(p => p.spec.type);
const exDistinctTypes = Array.from(new Set(exTypes));
const exHasAbstract = exTypes.some(t => t === 'item-category' || t === 'creature');

// 2. Query URL hash encode/decode roundtrip + shell parseHash/buildHash
const origState = {
  type: 'instadeath',
  search: 'green slime',
  sort: 'name:desc',
  excludeStubs: true,
  clauses: [
    {predicate: 'life-saving-works', op: 'eq', value: 'false'},
    {predicate: 'corpse-effect', op: 'absent', value: ''},
    {predicate: 'anchored-in', op: 'contains', value: 'nh:src/monst.c'}
  ]
};
const encodedQs = Q.encodeQueryHash(origState);
const decodedState = Q.decodeQueryHash(encodedQs);
const fullHash = Cart.shell.buildHash({view: 'query', cluster: C, focus: null, query: encodedQs});
const parsedHash = Cart.shell.parseHash(fullHash);
const shareUrl = Q.buildShareUrl(C, origState);

// Mount Query view with hashQuery deep link
let syncedQs = '';
const qEl = new FakeEl('div');
const qView = Cart.shell.views().find(v => v.id === 'query');
qView.mount(qEl, {
  cluster: C, info: {id: C, layer_kind: 'general', version: 7}, model: m, mode: 'general',
  hashQuery: 'type=instadeath&w=life-saving-works:equals:false',
  setHashQuery: qs => { syncedQs = qs; },
  selection: new Set(), store: Cart.store, isEnabled: () => true, onSelection: () => {},
  navigate: () => {}, setFocus: () => {}, select: () => {}, refresh: () => {}
});
const qDeepText = qEl.textContent;
const qHasCopyLink = qEl.querySelectorAll('button').some(b => b.textContent === 'Copy link');
const qShowInGraphBtn = qEl.querySelectorAll('button').find(b => b.textContent === 'Show in Graph');

// 3. Query -> Graph subset handoff & >250 bypass up to 300
const instaEval = Q.evaluateQuery(m, {type: 'instadeath', clauses: [{predicate: 'life-saving-works', op: 'eq', value: 'false'}]});
const subsetSmall = Q.buildGraphSubset(C, instaEval);
const fake350 = {matches: Array.from({length: 350}, (_, i) => ({qid: C + '#n' + i}))};
const subsetCapped = Q.buildGraphSubset(C, fake350);

const G = Cart.lib.layout.graph;
const gNodes = [];
const gEdges = [];
for (let i = 0; i < 320; i++) {
  gNodes.push({qid: C + '#n' + i, degree: 2, e: ent('n' + i, 'Node ' + i, 'item')});
  if (i > 0) gEdges.push({s: C + '#n' + (i - 1), t: C + '#n' + i});
}
const sub280 = {cluster: C, qids: gNodes.slice(0, 280).map(n => n.qid), label: 'Query (280 matches)'};
const subRes280 = G.applySubsetFilter(gNodes, gEdges, sub280, C);
const subWrongCluster = G.applySubsetFilter(gNodes, gEdges, sub280, 'other');
const guardBypass280 = G.applyLargeGraphGuard(subRes280.nodes, subRes280.edges, {subsetActive: true});
const guardOver300 = G.applyLargeGraphGuard(gNodes.slice(0, 310), gEdges.slice(0, 309), {subsetActive: true});

// Mount Graph with active Cart.state.graphSubset and test toolbar pill + Clear
Cart.state.graphSubset = {cluster: C, qids: [C + '#mat-iron', C + '#rust-monster'], label: 'Query (2 matches)'};
const gEl = new FakeEl('div');
const gView = Cart.shell.views().find(v => v.id === 'graph');
const gMounted = gView.mount(gEl, {
  cluster: C, info: {id: C, layer_kind: 'general', version: 7}, model: m, mode: 'general',
  selection: new Set(), store: Cart.store, isEnabled: () => true, onSelection: () => {},
  navigate: () => {}, setFocus: () => {}, select: () => {}, refresh: () => {}
});
const gSubsetPillBefore = gEl.querySelector('.gsubset-pill') ? gEl.querySelector('.gsubset-pill').textContent : '';
const gClearBtn = gEl.querySelector('.gsubset-btn');
if (gClearBtn) gClearBtn.click();
const gSubsetCleared = Cart.state.graphSubset === null;
const gSubsetHiddenAfter = gEl.querySelector('.gsubset') ? gEl.querySelector('.gsubset').hidden : false;
if (gMounted && gMounted.unmount) gMounted.unmount();

// 4. Quick-Jump filtering helper + target view resolution
const qjAll = Cart.shell.filterQuickJump(m, '');
const qjAlias = Cart.shell.filterQuickJump(m, 'sdsm');
const qjSlug = Cart.shell.filterQuickJump(m, 'mithril-coat');
const qjType = Cart.shell.filterQuickJump(m, 'instadeath');
const qjFuzzy = Cart.shell.filterQuickJump(m, 'rmon');
Cart.state.view = 'query';
const jtFromQuery = Cart.shell.jumpTargetView(false);
const jtShiftCompass = Cart.shell.jumpTargetView(true);
Cart.state.view = 'cards';
const jtFromCards = Cart.shell.jumpTargetView(false);

// 5. Model.inferredInverseFacts + Inspector & Cards rendering
const ironInferred = m.inferredInverseFacts(C + '#mat-iron');
const gnomeInferred = m.inferredInverseFacts(C + '#gnome');
const copperInferred = m.inferredInverseFacts(C + '#mat-copper');
const rustInferred = m.inferredInverseFacts(C + '#rust-monster');

const inspEl = new FakeEl('div');
const inspView = Cart.shell.views().find(v => v.id === 'inspector');
inspView.mount(inspEl, {
  cluster: C, info: {id: C, layer_kind: 'general', version: 7}, model: m, mode: 'general',
  focus: {obj: C + '#mat-copper', type: 'entity'},
  selection: new Set(), store: Cart.store, isEnabled: () => true, onSelection: () => {},
  navigate: () => {}, setFocus: () => {}, select: () => {}, refresh: () => {}
});
const inspText = inspEl.textContent;
const inspInferredVals = inspEl.querySelectorAll('.inferred-val').length;

const cardsEl = new FakeEl('div');
const cardsView = Cart.shell.views().find(v => v.id === 'cards');
cardsView.mount(cardsEl, {
  cluster: C, info: {id: C, layer_kind: 'general', version: 7}, model: m, mode: 'general',
  selection: new Set(), store: Cart.store, isEnabled: () => true, onSelection: () => {},
  navigate: () => {}, setFocus: () => {}, select: () => {}, refresh: () => {}
});
const cardsText = cardsEl.textContent;

console.log(JSON.stringify({
  examples: {
    count: examples.length,
    types: exTypes,
    distinctCount: exDistinctTypes.length,
    hasAbstract: exHasAbstract
  },
  hash: {
    encodedQs,
    decodedState,
    fullHash,
    parsedHash,
    shareUrlEndsWithFullHash: shareUrl.endsWith(fullHash),
    syncedQs,
    deepMatchedTwo: qDeepText.includes('Showing 2 of'),
    deepHasSliming: qDeepText.includes('Sliming'),
    deepHasPetrification: qDeepText.includes('Petrification'),
    hasCopyLink: qHasCopyLink,
    showInGraphEnabled: !!(qShowInGraphBtn && !qShowInGraphBtn.disabled)
  },
  subset: {
    smallQids: subsetSmall.qids,
    smallLabel: subsetSmall.label,
    cappedLen: subsetCapped.qids.length,
    cappedFlag: subsetCapped.capped,
    sub280Nodes: subRes280.nodes.length,
    sub280Edges: subRes280.edges.length,
    wrongClusterSubset: !!subWrongCluster.subset,
    guardBypass280: !!guardBypass280.guard,
    guardBypass280Count: guardBypass280.nodes.length,
    guardOver300Mode: guardOver300.guard && guardOver300.guard.mode,
    gSubsetPillBefore,
    gSubsetCleared,
    gSubsetHiddenAfter
  },
  quickJump: {
    allCount: qjAll.length,
    aliasTop: qjAlias[0] ? qjAlias[0].slug : null,
    aliasHasSnippet: !!(qjAlias[0] && qjAlias[0].snippet),
    slugTop: qjSlug[0] ? qjSlug[0].slug : null,
    typeCount: qjType.length,
    typeAllInsta: qjType.length === 3 && qjType.every(h => h.type === 'instadeath'),
    fuzzyTop: qjFuzzy[0] ? qjFuzzy[0].slug : null,
    jtFromQuery,
    jtShiftCompass,
    jtFromCards
  },
  inverses: {
    ironTargets: ironInferred.map(x => x.predicate + ':' + x.target.split('#')[1]),
    gnomeTargets: gnomeInferred.map(x => x.predicate + ':' + x.target.split('#')[1]),
    copperCount: copperInferred.length,
    rustCounteredBy: rustInferred.map(x => x.predicate + ':' + x.target.split('#')[1]),
    inspHasHeading: inspText.includes('Inferred inverses'),
    inspHasBadge: inspText.includes('(inverse)'),
    inspInferredVals,
    inspHasPlus8: inspText.includes('+8 more'),
    inspHasOpenQuery: inspText.includes('open in Query'),
    cardsHasHeading: cardsText.includes('Inferred inverses'),
    cardsHasBadge: cardsText.includes('(inverse)'),
    cardsHasPlus8: cardsText.includes('+8 more'),
    cardsHasOpenQuery: cardsText.includes('open in Query'),
    noBadText: !inspText.includes('undefined') && !inspText.includes('[object Object]') &&
               !cardsText.includes('undefined') && !cardsText.includes('[object Object]')
  }
}));
