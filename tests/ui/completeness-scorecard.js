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
  'lib/forms/schema-slots.js', 'lib/layout/attrs.js', 'lib/layout/common.js',
  'lib/layout/force.js', 'lib/layout/panzoom.js', 'lib/layout/relations.js', 'lib/layout/relprose.js',
  'views/inspector/view.js', 'views/cards/view.js', 'views/compass/view.js', 'views/gaps/view.js'
]);

const C = 'nh';
let fid = 0;
const ent = (slug, type, meta) => ({
  qid: C + '#' + slug, slug, canonical_name: slug.replace(/-/g, ' '),
  meta_kind: meta || 'concept', type, is_stub: false
});
const fact = (s, p, o, ref) => ({
  id: 'f' + (++fid), subject: C + '#' + s, predicate: p, status: 'active',
  source_ref: ref || 'nethack-5.0.0:include/monsters.h',
  object: o === null ? {absent: true} : (typeof o === 'string' && o.startsWith('#') ? {entity: C + o} : {literal: o})
});

const records = {
  'schema-card': [
    {type: 'creature', meta_kind: 'concept', expected_predicates: ['supertype']},
    {type: 'monster', parent_type: 'creature', meta_kind: 'concept', expected_predicates: ['attacks', 'corpse-effect']}
  ],
  entity: [
    ent('animal', 'monster'),
    ent('newt', 'monster'),
    ent('acid-blob', 'monster'),
    ent('grid-bug', 'monster'),
    ent('ghost-stub', 'monster')
  ],
  fact: [
    // animal is a taxonomy root (newt, acid-blob, grid-bug point to it via supertype)
    fact('newt', 'supertype', '#animal'),
    fact('acid-blob', 'supertype', '#animal'),
    fact('grid-bug', 'supertype', '#animal'),
    // animal: attacks positive, corpse-effect verified absent
    fact('animal', 'attacks', 'bite 1d2'),
    fact('animal', 'corpse-effect', null, 'nethack-5.0.0:include/monsters.h'),
    // newt: attacks positive, corpse-effect positive
    fact('newt', 'attacks', 'bite 1d2'),
    fact('newt', 'corpse-effect', 'energy boost'),
    // acid-blob: attacks verified absent, corpse-effect positive, plus absence-contradiction test on extra pred
    fact('acid-blob', 'attacks', null, 'nethack-5.0.0:src/monst.c'),
    fact('acid-blob', 'corpse-effect', 'cures stoning'),
    fact('acid-blob', 'special-drop', null, 'nethack-5.0.0:src/monst.c'),
    fact('acid-blob', 'special-drop', 'acid venom', 'nethack-5.0.0:src/monst.c'),
    // grid-bug: attacks unchecked, corpse-effect verified absent
    fact('grid-bug', 'corpse-effect', null, 'nethack-5.0.0:include/monsters.h'),
    // absent entity-valued predicate should NOT create edges
    fact('newt', 'drops-item', null, 'nethack-5.0.0:src/monst.c')
  ],
  'source-anchor': [
    {id: 'a1', anchor_key: 'nh:mon/newt', kind: 'symbol', locator: 'src/monst.c:10', title: 'newt', coverage_status: 'cataloged'},
    {id: 'a2', anchor_key: 'nh:mon/acid-blob', kind: 'symbol', locator: 'src/monst.c:42', title: 'acid blob', coverage_status: 'cataloged'},
    {id: 'a3', anchor_key: 'nh:mon/debug', kind: 'symbol', locator: 'src/monst.c:99', title: 'debug mon', coverage_status: 'out-of-scope', scope_rationale: 'Debug only'},
    {id: 'a4', anchor_key: 'nh:mon/kobold', kind: 'symbol', locator: 'src/monst.c:120', title: 'kobold', coverage_status: 'uncataloged'}
  ]
};
records.entity[4].is_stub = true;

const m = new Cart.store.Model({cluster: {id: C, version: 2}, records}, {layer_kind: 'general'});
Cart.state.model = m;

// 1. Store helpers & facetStatus
const absentFact = records.fact[4]; // animal corpse-effect absent
const posFact = records.fact[3];
const animalStatus = m.facetStatus(C + '#animal');
const gridBugMissing = m.missingFacets(C + '#grid-bug');
const animalMissing = m.missingFacets(C + '#animal');
const acidDisputes = m.disputesOf(C + '#acid-blob');

// 2. Relations projector & Compass zones exclude absent facts
const proj = Cart.lib.layout.relations.project(m);
const absentEdges = proj.edges.filter(e => e.pred === 'drops-item' || e.pred === 'corpse-effect' || e.pred === 'attacks');
const cpZones = Cart.lib.layout.compass.collectZones(m, proj, C + '#newt');

// 3. Attrs classifier & rendered chip + tooltip
const animalClassified = Cart.attrs.classify(Cart.attrs.literalFactsOf(m, C + '#animal'));
const animalAttrEl = Cart.attrs.render(animalClassified, {m});
const absentChips = animalAttrEl.querySelectorAll('.attr-absent');

// 4. Prose / Fact description / Schema slots valueText
const proseGrid = Cart.prose.facets(m, C + '#grid-bug');
const proseText = proseGrid.map(s => s.node.textContent).join(' ');
const factDesc = Cart.presentation.describe(absentFact, 'fact');
const slotValText = Cart.forms.slots.valueText(absentFact.object);
const slotKey = Cart.forms.slots.objectKey(absentFact.object);

// 5. Mount Inspector, Cards, Compass views and verify clean rendering (no undefined / [object Object])
const baseCtx = {
  cluster: C, info: {id: C, layer_kind: 'general', gate_status: 'draft', version: 2},
  model: m, mode: 'general', selection: new Set(),
  api: {tool: () => Promise.resolve({findings: [], counts: {}, stubs: [], total: 0})},
  store: Cart.store, isEnabled: () => true, onSelection: () => {},
  navigate: () => {}, setFocus: () => {}, select: () => {}, refresh: () => {}
};
const inspEl = new FakeEl('div');
registeredViews.inspector.mount(inspEl, Object.assign({}, baseCtx, {focus: {obj: C + '#animal', type: 'entity'}}));
const cardsEl = new FakeEl('div');
registeredViews.cards.mount(cardsEl, baseCtx);
const compEl = new FakeEl('div');
registeredViews.compass.mount(compEl, Object.assign({}, baseCtx, {focus: {obj: C + '#animal', type: 'entity'}}));

// 6. Gaps & Gate Completeness Scorecard
const findings = [
  {kind: 'absence-contradiction', severity: 'blocking', subjects: [C + '#acid-blob'], detail: {predicate: 'special-drop'}},
  {kind: 'single-valued-contradiction', severity: 'blocking', subjects: [C + '#newt'], detail: {predicate: 'supertype'}},
  {kind: 'missing-expected-facet', severity: 'advisory', subjects: [C + '#grid-bug'], detail: {predicates: ['attacks']}}
];
const sc = Cart.gaps.computeScorecard(m, findings);
const scEl = Cart.gaps.renderScorecard(m, findings);
const scText = scEl.textContent;
const emptyModel = new Cart.store.Model({cluster: {id: 'empty', version: 1}, records: {entity: [], fact: []}}, {layer_kind: 'general'});

console.log(JSON.stringify({
  helpers: {
    isAbsentTrue: Cart.store.isAbsent({absent: true}),
    isAbsentFalse: Cart.store.isAbsent({literal: true}),
    isAbsentFactTrue: Cart.store.isAbsentFact(absentFact),
    isAbsentFactFalse: Cart.store.isAbsentFact(posFact),
    absentObjectQidIsNull: Cart.store.objectQid(absentFact) === null,
    absentFactValueUndef: Cart.store.factValue(absentFact) === undefined,
    byObjectCount: m.byObject.size
  },
  facets: {
    animalSupertype: animalStatus.find(s => s.facet === 'supertype' && s.source === 'schema'),
    animalSupertypePillar: animalStatus.find(s => s.facet === 'supertype' && s.source === 'pillar'),
    animalCorpse: animalStatus.find(s => s.facet === 'corpse-effect'),
    animalMissing,
    gridBugMissing,
    acidDisputePreds: acidDisputes.map(x => x.predicate)
  },
  relations: {
    absentEdgeCount: absentEdges.length,
    totalEdges: proj.edges.length,
    compassTop: cpZones.top.map(g => g.q)
  },
  attrs: {
    absentCount: animalClassified.absentCount,
    chipCount: absentChips.length,
    chipText: absentChips[0] ? absentChips[0].textContent : null,
    chipTitle: absentChips[0] ? absentChips[0].getAttribute('title') : null
  },
  text: {
    factDesc,
    slotValText,
    slotKey,
    proseHasNoneVerified: proseText.includes('none (verified)'),
    proseHasUndefined: proseText.includes('undefined') || proseText.includes('[object Object]'),
    inspectorHasNoneVerified: inspEl.textContent.includes('none (verified)'),
    inspectorHasUndefined: inspEl.textContent.includes('undefined') || inspEl.textContent.includes('[object Object]'),
    cardsHasNoneVerified: cardsEl.textContent.includes('none (verified)'),
    cardsHasUndefined: cardsEl.textContent.includes('undefined') || cardsEl.textContent.includes('[object Object]'),
    compassHasNoneVerified: compEl.textContent.includes('none (verified)'),
    compassHasUndefined: compEl.textContent.includes('undefined') || compEl.textContent.includes('[object Object]')
  },
  scorecard: {
    symbols: sc.symbols,
    facets: sc.facets,
    contraTotal: sc.contradictions.total,
    contraAbsence: sc.contradictions.absence.length,
    contraSingle: sc.contradictions.singleValued.length,
    renderedHasSymbolHeading: scText.includes('Symbol Enumeration Coverage'),
    renderedHasFacetHeading: scText.includes('Schema Facet Completeness'),
    renderedHasAbsenceContra: scText.includes('absence-contradiction'),
    renderedHasSingleContra: scText.includes('single-valued-contradiction'),
    renderedHasKobold: scText.includes('nh:mon/kobold'),
    emptyScorecardIsNull: Cart.gaps.renderScorecard(emptyModel, []) === null
  }
}));
