'use strict';

const {FakeEl, installDom, loadUiFiles} = require('./dom-shim');

const [uiRoot] = process.argv.slice(2);
installDom();

const registeredViews = {};
globalThis.Cart = {
  registerView: spec => { registeredViews[spec.id] = spec; },
  state: {model: null, clusters: []},
  shell: {focusKey: () => null, resolveFocus: () => null, isEnabled: () => true},
  cmd: {
    pendingFacts: () => [],
    pendingRetractions: () => new Set(),
    sourceRef: () => 'test:ref',
    objectFor: (k, v) => (k === 'entity' ? {entity: v} : {literal: v}),
    queue: {isOpen: () => false, size: () => 0, subscribe: () => {}}
  }
};

loadUiFiles(uiRoot, [
  'core/00-dom.js', 'core/10-api.js', 'core/20-store.js', 'core/30-present.js',
  'lib/layout/attrs.js', 'lib/layout/relations.js', 'lib/layout/relprose.js', 'lib/query/clauses.js',
  'views/query/00-engine.js', 'views/query/10-presets.js', 'views/query/20-codec-history.js', 'views/query/view.js',
  'views/inspector/view.js', 'views/cards/view.js'
]);

const C = 'nh';
let fid = 0;
const ent = (slug, name, type, summary, extra) => Object.assign({
  qid: C + '#' + slug, slug, canonical_name: name, meta_kind: 'concept',
  type, summary: summary || '', is_stub: false
}, extra || {});
const fact = (s, p, o, ref) => ({
  id: 'f' + (++fid), subject: C + '#' + s, predicate: p, status: 'active',
  source_ref: ref || 'nethack-5.0.0:src/objects.c',
  object: o === null ? {absent: true} : (typeof o === 'string' && o.startsWith('#') ? {entity: C + o} : {literal: o})
});

const entities = [
  ent('cat-scroll', 'Scrolls', 'category', 'Magical parchment scrolls'),
  ent('mat-iron', 'Iron', 'material', 'Ferrous metal subject to rust'),
  ent('dsm-silver', 'Silver Dragon Scale Mail', 'item', 'Reflective dragon scale armor'),
  ent('mithril-coat', 'Elven Mithril-coat', 'item', 'Light rustproof elven armor'),
  ent('plate-mail', 'Plate Mail', 'item', 'Heavy iron armor that rusts'),
  ent('leather-armor', 'Leather Armor', 'item', 'Basic light armor'),
  ent('scroll-identify', 'Scroll of Identify', 'item', 'Reveals properties of items'),
  ent('scroll-enchant-armor', 'Scroll of Enchant Armor', 'item', 'Increases armor enchantment'),
  ent('scroll-genocide', 'Scroll of Genocide', 'item', 'Wipes out a monster species'),
  ent('rust-monster', 'Rust Monster', 'monster', 'Corrodes metal equipment'),
  ent('xorn', 'Xorn', 'monster', 'Phases through stone and eats metal'),
  ent('acid-blob', 'Acid Blob', 'monster', 'Passive acidic blob'),
  ent('newt', 'Newt', 'monster', 'Tiny harmless dungeon lizard'),
  ent('petrification', 'Petrification', 'instadeath', 'Turned to stone'),
  ent('sliming', 'Sliming', 'instadeath', 'Turned into green slime'),
  ent('drawbridge', 'Crushed by Drawbridge', 'instadeath', 'Fatal drawbridge crush')
];
const facts = [
  // Armor items
  fact('dsm-silver', 'armor-slot', 'suit'), fact('dsm-silver', 'rusts', false), fact('dsm-silver', 'ac-base', 9),
  fact('mithril-coat', 'armor-slot', 'suit'), fact('mithril-coat', 'rusts', 'false'), fact('mithril-coat', 'ac-base', 5),
  fact('plate-mail', 'armor-slot', 'suit'), fact('plate-mail', 'rusts', true), fact('plate-mail', 'ac-base', 7),
  fact('leather-armor', 'armor-slot', 'suit'), fact('leather-armor', 'rusts', false), fact('leather-armor', 'ac-base', 2),
  // Scrolls
  fact('scroll-identify', 'supertype', '#cat-scroll'), fact('scroll-identify', 'cost', 20),
  fact('scroll-enchant-armor', 'supertype', '#cat-scroll'), fact('scroll-enchant-armor', 'cost', 80),
  fact('scroll-genocide', 'supertype', '#cat-scroll'), fact('scroll-genocide', 'cost', 60),
  // Monsters (note: rust-monster ONLY has inverse fact via mat-iron eaten-by rust-monster!)
  fact('mat-iron', 'eaten-by', '#rust-monster'),
  fact('xorn', 'eats-material', '#mat-iron'),
  fact('acid-blob', 'corpse-effect', null, 'nethack-5.0.0:src/eat.c'),
  fact('newt', 'corpse-effect', 'energy boost'),
  // Instadeaths
  fact('petrification', 'life-saving-works', true),
  fact('sliming', 'life-saving-works', false),
  fact('drawbridge', 'life-saving-works', false)
];
const schemaCards = [
  {type: 'equipment', meta_kind: 'concept', expected_predicates: ['cost']},
  {type: 'item', parent_type: 'equipment', meta_kind: 'concept', expected_predicates: ['armor-slot', 'ac-base', 'rusts']},
  {type: 'monster', meta_kind: 'concept', expected_predicates: ['corpse-effect']},
  {type: 'instadeath', meta_kind: 'concept', expected_predicates: ['life-saving-works']}
];
const predicateDefs = [
  {slug: 'eats-material', cardinality: 'multi', value_kind: 'entity', inverse: 'eaten-by'},
  {slug: 'eaten-by', cardinality: 'multi', value_kind: 'entity', inverse: 'eats-material'}
];

const m = new Cart.store.Model({
  cluster: {id: C, version: 5},
  records: {entity: entities, fact: facts, 'schema-card': schemaCards, 'predicate-def': predicateDefs}
}, {layer_kind: 'general'});
Cart.state.model = m;

const Q = Cart.queryView;
const inv = Q.buildInverseMap(m);

// 1. Multi-condition: type=item AND armor-slot=suit AND rusts=false AND ac-base>=5
const qArmor = Q.evaluateQuery(m, {
  type: 'item',
  clauses: [
    {predicate: 'armor-slot', op: 'eq', value: 'suit'},
    {predicate: 'rusts', op: 'eq', value: 'false'},
    {predicate: 'ac-base', op: 'gte', value: '5'}
  ],
  sort: 'pred:ac-base:desc'
});

// 2. Numeric <= + >= range
const qRange = Q.evaluateQuery(m, {
  type: 'item',
  clauses: [
    {predicate: 'ac-base', op: 'gte', value: '5'},
    {predicate: 'ac-base', op: 'lte', value: '8'}
  ],
  sort: 'pred:ac-base:asc'
});

// 3. Inverse predicate resolution: type=monster AND eats-material=mat-iron
const qInv = Q.evaluateQuery(m, {
  type: 'monster',
  clauses: [{predicate: 'eats-material', op: 'eq', value: 'mat-iron'}]
});
const monsterPreds = Q.availablePredicates(m, 'monster', inv);
const eatsSuggs = Q.valueSuggestions(m, 'monster', 'eats-material', inv);

// 4. Boolean equals on instadeath: life-saving-works=false
const qInsta = Q.evaluateQuery(m, {
  type: 'instadeath',
  clauses: [{predicate: 'life-saving-works', op: 'eq', value: 'false'}]
});

// 5. Entity equals + numeric equals: type=item AND supertype=cat-scroll AND cost=60
const qScroll = Q.evaluateQuery(m, {
  type: 'item',
  clauses: [
    {predicate: 'supertype', op: 'eq', value: 'cat-scroll'},
    {predicate: 'cost', op: 'eq', value: '60'}
  ]
});

// 6. Unary ops: present / absent / missing on monster corpse-effect
const qPres = Q.evaluateQuery(m, {type: 'monster', clauses: [{predicate: 'corpse-effect', op: 'present'}]});
const qAbs = Q.evaluateQuery(m, {type: 'monster', clauses: [{predicate: 'corpse-effect', op: 'absent'}]});
const qMiss = Q.evaluateQuery(m, {type: 'monster', clauses: [{predicate: 'corpse-effect', op: 'missing'}]});

// 7. neq, contains, search, type inheritance (equipment includes item), name Z-A sort
const qNeq = Q.evaluateQuery(m, {
  type: 'item',
  clauses: [
    {predicate: 'armor-slot', op: 'present'},
    {predicate: 'rusts', op: 'neq', value: 'true'}
  ]
});
const qContains = Q.evaluateQuery(m, {
  type: 'monster',
  clauses: [{predicate: 'corpse-effect', op: 'contains', value: 'BOOST'}]
});
const qSearch = Q.evaluateQuery(m, {type: 'item', search: 'dragon armor'});
const qInherit = Q.evaluateQuery(m, {type: 'equipment'});
const qNameDesc = Q.evaluateQuery(m, {type: 'instadeath', sort: 'name:desc'});

// 8. Export TSV & JSON + Presets
const tsv = Q.formatTsv(qArmor);
const jsonExport = JSON.parse(Q.formatJson(qAbs));
const presets = Q.suggestPresets(m, inv);

// 9. Pagination with 235 items
const bigEnts = [];
for (let i = 0; i < 235; i++) bigEnts.push(ent('bulk-' + String(i).padStart(3, '0'), 'Bulk ' + i, 'item', 'Bulk item'));
const bigModel = new Cart.store.Model({cluster: {id: C, version: 1}, records: {entity: bigEnts, fact: []}}, {layer_kind: 'general'});
const p1 = Q.evaluateQuery(bigModel, {type: 'item', limit: 200, offset: 0});
const p2 = Q.evaluateQuery(bigModel, {type: 'item', limit: 200, offset: 200});

// 10. Mount Query view in FakeEl DOM
const baseCtx = {
  cluster: C, info: {id: C, layer_kind: 'general', gate_status: 'draft', version: 5},
  model: m, mode: 'general', selection: new Set(),
  store: Cart.store, isEnabled: () => true, onSelection: () => {},
  navigate: () => {}, setFocus: () => {}, select: () => {}, refresh: () => {}
};
const queryEl = new FakeEl('div');
registeredViews.query.mount(queryEl, baseCtx);

// 11. Inspector & Cards polish: no 4-pillar noise on general/app-design, kept on source-catalog
const inspGeneral = new FakeEl('div');
registeredViews.inspector.mount(inspGeneral, Object.assign({}, baseCtx, {focus: {obj: C + '#newt', type: 'entity'}}));

const appModel = new Cart.store.Model({
  cluster: {id: 'app', version: 1},
  records: {entity: [{qid: 'app#svc', slug: 'svc', canonical_name: 'Service', meta_kind: 'concept', type: 'service', is_stub: false}], fact: []}
}, {layer_kind: 'app-design'});
const inspApp = new FakeEl('div');
registeredViews.inspector.mount(inspApp, Object.assign({}, baseCtx, {
  cluster: 'app', info: {id: 'app', layer_kind: 'app-design', version: 1}, model: appModel,
  focus: {obj: 'app#svc', type: 'entity'}
}));

const catModel = new Cart.store.Model({
  cluster: {id: 'cat', version: 1},
  records: {entity: [{qid: 'cat#frame', slug: 'frame', canonical_name: 'Frame', meta_kind: 'concept', type: 'concept', is_stub: false}], fact: []}
}, {layer_kind: 'source-catalog'});
const inspCat = new FakeEl('div');
registeredViews.inspector.mount(inspCat, Object.assign({}, baseCtx, {
  cluster: 'cat', info: {id: 'cat', layer_kind: 'source-catalog', version: 1}, model: catModel,
  focus: {obj: 'cat#frame', type: 'entity'}
}));

const cardsEl = new FakeEl('div');
registeredViews.cards.mount(cardsEl, baseCtx);

console.log(JSON.stringify({
  query: {
    armorSlugs: qArmor.matches.map(r => r.entity.slug),
    armorActivePreds: qArmor.activePredicates,
    rangeSlugs: qRange.matches.map(r => r.entity.slug),
    invSlugs: qInv.matches.map(r => r.entity.slug),
    monsterHasEats: monsterPreds.some(p => p.predicate === 'eats-material'),
    eatsSuggValues: eatsSuggs.map(s => s.value),
    instaSlugs: qInsta.matches.map(r => r.entity.slug),
    scrollSlugs: qScroll.matches.map(r => r.entity.slug),
    presSlugs: qPres.matches.map(r => r.entity.slug),
    absSlugs: qAbs.matches.map(r => r.entity.slug),
    missSlugs: qMiss.matches.map(r => r.entity.slug),
    neqSlugs: qNeq.matches.map(r => r.entity.slug),
    containsSlugs: qContains.matches.map(r => r.entity.slug),
    searchSlugs: qSearch.matches.map(r => r.entity.slug),
    inheritCount: qInherit.totalMatches,
    nameDescSlugs: qNameDesc.matches.map(r => r.entity.slug),
    tsvFirstLine: tsv.split('\n')[0],
    tsvLineCount: tsv.split('\n').length,
    jsonAbsObj: jsonExport[0] ? jsonExport[0]['corpse-effect'] : null,
    presetCount: presets.length,
    page1Rows: p1.rows.length,
    page1Total: p1.totalMatches,
    page1HasMore: p1.hasMore,
    page2Rows: p2.rows.length,
    page2HasMore: p2.hasMore,
    mountedHasShowing: queryEl.textContent.includes('Showing 16 of 16 entities'),
    mountedHasUndefined: queryEl.textContent.includes('undefined') || queryEl.textContent.includes('[object Object]')
  },
  polish: {
    generalHasCorpse: inspGeneral.textContent.includes('corpse-effect'),
    generalHasIdentityBasis: inspGeneral.textContent.includes('identity-basis'),
    generalHasLifetimeOwner: inspGeneral.textContent.includes('lifetime-owner'),
    generalHasNotReported: inspGeneral.textContent.includes('(not reported)'),
    appHasIdentityBasis: inspApp.textContent.includes('identity-basis'),
    appHasNotReported: inspApp.textContent.includes('(not reported)'),
    catHasIdentityBasis: inspCat.textContent.includes('identity-basis'),
    catHasLifetimeOwner: inspCat.textContent.includes('lifetime-owner'),
    cardsHasPillarMissing: cardsEl.textContent.includes('identity-basis  · missing')
  }
}));
