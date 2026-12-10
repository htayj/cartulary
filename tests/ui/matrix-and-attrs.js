'use strict';

const {FakeEl, installDom, loadUiFiles} = require('./dom-shim');

const [uiRoot] = process.argv.slice(2);
installDom();

loadUiFiles(uiRoot, [
  'core/00-dom.js', 'core/10-api.js', 'core/20-store.js', 'core/30-present.js',
  'core/40-dialogs.js', 'core/42-cmd.js', 'core/45-edit-queue.js', 'core/50-shell.js', 'core/60-palettes.js',
  'lib/layout/attrs.js', 'lib/layout/relations.js', 'lib/layout/relprose.js',
  'lib/forms/schema-slots.js', 'lib/forms/widgets.js',
  'views/matrix/view.js'
]);

// 1. attrs.js wide cell detection
const C = 'nh';
let fid = 0;
const ent = (slug, name, type, extra) => Object.assign({
  qid: C + '#' + slug, slug, canonical_name: name, meta_kind: 'concept', type, is_stub: false
}, extra || {});
const fact = (s, p, o) => ({
  id: 'f' + (++fid), subject: C + '#' + s, predicate: p, status: 'active',
  source_ref: 'nethack-5.0.0:include/objclass.h',
  object: o === null ? {absent: true} : (typeof o === 'string' && o.startsWith('#') ? {entity: C + o} : {literal: o})
});

const attrModel = new Cart.store.Model({
  cluster: {id: C, version: 1},
  records: {
    entity: [ent('mat-flesh', 'Flesh', 'material')],
    fact: [
      fact('mat-flesh', 'source-symbol', 'objclass.h:material:mat-flesh'),
      fact('mat-flesh', 'ac-base', 12),
      fact('mat-flesh', 'short-code', '12'),
      fact('mat-flesh', 'long-note', 'a plain text scalar over thirty chars'),
      fact('mat-flesh', 'corpse-effect', null)
    ]
  }
}, {layer_kind: 'general'});

const attrClassified = Cart.attrs.classify(Cart.attrs.literalFactsOf(attrModel, C + '#mat-flesh'));
const attrEl = Cart.attrs.render(attrClassified, {m: attrModel});
const cellByPred = pred => attrEl.findAll(el => el.classList.contains('attr-cell') && el.getAttribute('data-pred') === pred)[0] || null;

// 2. Synthetic >120-entity model for Matrix Type selector & large-cluster guard
const bigEnts = [];
const bigFacts = [];
for (let i = 0; i < 8; i++) {
  bigEnts.push(ent('branch-' + String(i).padStart(2, '0'), 'Branch ' + i, 'dungeon-branch'));
  bigFacts.push(fact('branch-' + String(i).padStart(2, '0'), 'depth-min', i + 1));
  if (i > 0) bigFacts.push(fact('branch-' + String(i).padStart(2, '0'), 'supertype', '#branch-' + String(i - 1).padStart(2, '0')));
}
for (let i = 0; i < 12; i++) {
  bigEnts.push(ent('role-' + String(i).padStart(2, '0'), 'Role ' + i, 'role'));
  bigFacts.push(fact('role-' + String(i).padStart(2, '0'), 'alignment', i % 2 === 0 ? 'lawful' : 'neutral'));
  bigFacts.push(fact('role-' + String(i).padStart(2, '0'), 'quest-branch', '#branch-' + String(i % 8).padStart(2, '0')));
}
for (let i = 0; i < 130; i++) {
  bigEnts.push(ent('mon-' + String(i).padStart(3, '0'), 'Monster ' + i, 'monster'));
  if (i % 3 === 0) bigFacts.push(fact('mon-' + String(i).padStart(3, '0'), 'corpse-effect', 'none'));
  bigFacts.push(fact('mon-' + String(i).padStart(3, '0'), 'spawns-in', '#branch-' + String(i % 8).padStart(2, '0')));
  if (i > 0) bigFacts.push(fact('mon-' + String(i).padStart(3, '0'), 'hunts', '#mon-' + String(i - 1).padStart(3, '0')));
}
for (let i = 0; i < 5; i++) {
  bigEnts.push(ent('stub-' + i, 'Stub ' + i, 'monster', {is_stub: true}));
}
const bigSchema = [
  {type: 'dungeon-branch', meta_kind: 'concept', expected_predicates: ['depth-min']},
  {type: 'role', meta_kind: 'concept', expected_predicates: ['alignment']},
  {type: 'monster', meta_kind: 'concept', expected_predicates: ['corpse-effect']}
];
const bigModel = new Cart.store.Model({
  cluster: {id: C, version: 5},
  records: {entity: bigEnts, fact: bigFacts, 'schema-card': bigSchema}
}, {layer_kind: 'general'});

const M = Cart.matrixView;
const tc = M.typeCounts(bigModel);
const gDefault = M.applyLargeMatrixGuard(Array.from({length: 150}, (_, i) => i), {});
const gFiltered = M.applyLargeMatrixGuard(Array.from({length: 150}, (_, i) => i), {typeFilter: 'monster'});
const gSmall = M.applyLargeMatrixGuard(Array.from({length: 120}, (_, i) => i), {});

// Mount Matrix view on bigModel
const matrixEl = new FakeEl('div');
const matrixView = Cart.shell.views().find(v => v.id === 'matrix');
const selSet = new Set();
const mounted = matrixView.mount(matrixEl, {
  cluster: C, info: {id: C, layer_kind: 'general', version: 5}, model: bigModel, mode: 'general',
  selection: selSet, store: Cart.store, isEnabled: () => true, onSelection: () => {},
  navigate: () => {}, setFocus: () => {}, select: (q, on) => { if (on) selSet.add(q); else selSet.delete(q); }, refresh: () => {}
});

const getTypeSelect = () => matrixEl.findAll(el => el.tagName === 'SELECT' && el.getAttribute('aria-label') === 'Type')[0] || null;
const getBodyRows = () => {
  const tbody = matrixEl.querySelector('tbody');
  return tbody ? tbody.querySelectorAll('tr') : [];
};
const typeSelInit = getTypeSelect();
const typeOptsInit = typeSelInit ? typeSelInit.querySelectorAll('option').map(o => o.textContent) : [];
const initRowCount = getBodyRows().length;
const initGuardBanner = matrixEl.querySelector('.xguard') ? matrixEl.querySelector('.xguard').textContent : '';
const initShowAllBtn = matrixEl.querySelector('.xguard-btn');
const initShowAllLabel = initShowAllBtn ? initShowAllBtn.textContent : '';

// Filter by Type = 'role'
typeSelInit.value = 'role';
typeSelInit.fire('change');
const roleRowCount = getBodyRows().length;
const roleHasGuard = !!matrixEl.querySelector('.xguard');

// Reset Type = '' and click Show all 150
typeSelInit.value = '';
typeSelInit.fire('change');
const backToGuardCount = getBodyRows().length;
const showAllBtn2 = matrixEl.querySelector('.xguard-btn');
if (showAllBtn2) showAllBtn2.click();
const expandedRowCount = getBodyRows().length;

// Filter by search 'branch-00'
const searchInput = matrixEl.findAll(el => el.tagName === 'INPUT' && el.getAttribute('aria-label') === 'Filter entities')[0];
searchInput.value = 'branch-00';
searchInput.fire('change');
const searchRowCount = getBodyRows().length;
searchInput.value = '';
searchInput.fire('change');

// Switch to Adjacency mode
const adjTab = matrixEl.querySelectorAll('.xmode').find(b => b.textContent === 'Adjacency');
adjTab.click();
const adjTypeSel = getTypeSelect();
const adjTypeOpts = adjTypeSel ? adjTypeSel.querySelectorAll('option').map(o => o.textContent) : [];
const adjInitCols = matrixEl.querySelectorAll('.xvert').length;
const adjInitGuard = matrixEl.querySelector('.xguard') ? matrixEl.querySelector('.xguard').textContent : '';

// Filter Adjacency by Type = 'dungeon-branch'
adjTypeSel.value = 'dungeon-branch';
adjTypeSel.fire('change');
const adjBranchCols = matrixEl.querySelectorAll('.xvert').length;
const adjBranchHasGuard = !!matrixEl.querySelector('.xguard');

// Reset Adjacency Type = '' and click Show all
adjTypeSel.value = '';
adjTypeSel.fire('change');
const adjShowAllBtn = matrixEl.querySelector('.xguard-btn');
if (adjShowAllBtn) adjShowAllBtn.click();
const adjExpandedCols = matrixEl.querySelectorAll('.xvert').length;

if (mounted && mounted.unmount) mounted.unmount();

// Small cluster sanity check (20 entities -> no guard)
const smallModel = new Cart.store.Model({
  cluster: {id: 'sm', version: 1},
  records: {entity: bigEnts.slice(0, 20), fact: bigFacts.filter(f => !f.subject.includes('#mon-')), 'schema-card': bigSchema}
}, {layer_kind: 'general'});
const smallEl = new FakeEl('div');
const smallMounted = matrixView.mount(smallEl, {
  cluster: 'sm', info: {id: 'sm', layer_kind: 'general', version: 1}, model: smallModel, mode: 'general',
  selection: new Set(), store: Cart.store, isEnabled: () => true, onSelection: () => {},
  navigate: () => {}, setFocus: () => {}, select: () => {}, refresh: () => {}
});
const compTab = smallEl.querySelectorAll('.xmode').find(b => b.textContent === 'Facet completeness');
if (compTab) compTab.click();
const smallTbody = smallEl.querySelector('tbody');
const smallRows = smallTbody ? smallTbody.querySelectorAll('tr').length : 0;
const smallHasGuard = !!smallEl.querySelector('.xguard');
if (smallMounted && smallMounted.unmount) smallMounted.unmount();

console.log(JSON.stringify({
  attrs: {
    wideSourceSymbolFn: Cart.attrs.isWideScalar('objclass.h:material:mat-flesh'),
    wideShortNumFn: Cart.attrs.isWideScalar('12'),
    wideLongPlainFn: Cart.attrs.isWideScalar('a plain text scalar over thirty chars'),
    cellSourceSymbolWide: !!(cellByPred('source-symbol') && cellByPred('source-symbol').classList.contains('is-wide')),
    cellAcBaseWide: !!(cellByPred('ac-base') && cellByPred('ac-base').classList.contains('is-wide')),
    cellShortCodeWide: !!(cellByPred('short-code') && cellByPred('short-code').classList.contains('is-wide')),
    cellLongNoteWide: !!(cellByPred('long-note') && cellByPred('long-note').classList.contains('is-wide')),
    cellAbsentWide: !!(cellByPred('corpse-effect') && cellByPred('corpse-effect').classList.contains('is-wide')),
    cellAbsentClass: !!(cellByPred('corpse-effect') && cellByPred('corpse-effect').classList.contains('is-absent'))
  },
  matrix: {
    typeCountsTotal: tc.total,
    typeCountsList: tc.types,
    guardDefaultGuarded: gDefault.guarded,
    guardDefaultShown: gDefault.shown,
    guardFilteredGuarded: gFiltered.guarded,
    guardSmallGuarded: gSmall.guarded,
    typeOptsInit,
    initRowCount,
    initGuardBanner,
    initShowAllLabel,
    roleRowCount,
    roleHasGuard,
    backToGuardCount,
    expandedRowCount,
    searchRowCount,
    adjTypeOpts,
    adjInitCols,
    adjInitGuard,
    adjBranchCols,
    adjBranchHasGuard,
    adjExpandedCols,
    smallRows,
    smallHasGuard
  }
}));
