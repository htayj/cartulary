'use strict';

const {loadUiFiles} = require('./dom-shim');

const [uiRoot] = process.argv.slice(2);
globalThis.window = globalThis;
globalThis.Cart = {registerView: () => {}};
loadUiFiles(uiRoot, [
  'core/00-dom.js', 'core/10-api.js', 'core/20-store.js', 'core/30-present.js',
  'lib/layout/attrs.js', 'lib/layout/common.js', 'lib/layout/relations.js', 'lib/layout/relprose.js',
  'views/containment/view.js', 'views/graph/00-model.js', 'views/graph/view.js', 'views/compass/view.js'
]);

const C = 'nh';
let fid = 0;
const ent = (slug, type, meta) => ({
  qid: C + '#' + slug, slug, canonical_name: slug.replace(/-/g, ' '),
  meta_kind: meta || 'concept', type, is_stub: false
});
const fact = (s, p, o) => ({
  id: 'f' + (++fid), subject: C + '#' + s, predicate: p, status: 'active',
  object: typeof o === 'string' && o.startsWith('#') ? {entity: C + o} : {literal: o}
});

// 1. Containment: large cluster (>40 unnested + 1 nested hierarchy)
const ctEnts = [ent('dungeon', 'dungeon-branch'), ent('mines', 'dungeon-branch'), ent('sokoban', 'dungeon-branch')];
for (let i = 0; i < 20; i++) ctEnts.push(ent('mon-' + i, 'monster'));
for (let i = 0; i < 25; i++) ctEnts.push(ent('item-' + i, 'item'));
for (let i = 0; i < 10; i++) ctEnts.push(ent('role-' + i, 'role'));
const ctFacts = [fact('dungeon', 'contains', '#mines'), fact('dungeon', 'contains', '#sokoban')];
const ctModel = new Cart.store.Model({cluster: {id: C, version: 1}, records: {entity: ctEnts, fact: ctFacts}}, {layer_kind: 'general'});
const ctProj = Cart.lib.layout.relations.project(ctModel);
const ctAuto = Cart.lib.layout.containment.buildForest(ctModel, ctProj, 'contain', null);
const ctShown = Cart.lib.layout.containment.buildForest(ctModel, ctProj, 'contain', true);
const ctSmallEnts = [ent('dungeon', 'dungeon-branch'), ent('mines', 'dungeon-branch'), ent('a', 'role'), ent('b', 'item')];
const ctSmallModel = new Cart.store.Model(
  {cluster: {id: C, version: 1}, records: {entity: ctSmallEnts, fact: [fact('dungeon', 'contains', '#mines')]}},
  {layer_kind: 'general'}
);
const ctSmallAuto = Cart.lib.layout.containment.buildForest(ctSmallModel, Cart.lib.layout.relations.project(ctSmallModel), 'contain', null);

// 2. Graph: typeCounts & large-graph guard (>250 nodes)
const gNodes = [];
const gEdges = [];
for (let i = 0; i < 8; i++) gNodes.push({qid: C + '#branch-' + i, degree: 4, e: ent('branch-' + i, 'dungeon-branch')});
for (let i = 0; i < 7; i++) gEdges.push({s: C + '#branch-' + i, t: C + '#branch-' + (i + 1)});
for (let i = 0; i < 12; i++) {
  gNodes.push({qid: C + '#role-' + i, degree: 2, e: ent('role-' + i, 'role')});
  gEdges.push({s: C + '#role-' + i, t: C + '#branch-' + (i % 8)});
}
for (let i = 0; i < 180; i++) {
  const deg = i < 2 ? 12 : 1;
  gNodes.push({qid: C + '#mon-' + i, degree: deg, e: ent('mon-' + i, 'monster')});
  if (i < 2) {
    for (let k = 0; k < 5; k++) gEdges.push({s: C + '#mon-' + i, t: C + '#branch-' + k});
  } else {
    gEdges.push({s: C + '#mon-' + i, t: C + '#branch-0'});
  }
}
for (let i = 0; i < 160; i++) gNodes.push({qid: C + '#item-' + i, degree: 0, e: ent('item-' + i, 'item')});
const G = Cart.lib.layout.graph;
const gTypes = G.typeCounts(gNodes);
const gGuardBackbone = G.applyLargeGraphGuard(gNodes, gEdges, {});
const gGuardEgo = G.applyLargeGraphGuard(gNodes, gEdges, {selected: C + '#branch-3'});
const gGuardByType = G.applyLargeGraphGuard(gNodes, gEdges, {typeFilter: 'monster'});
const gGuardOverride = G.applyLargeGraphGuard(gNodes, gEdges, {showAllOverride: true});

// 3. Compass inverse-pair folding + Cart.attrs classification
const cpEnts = [ent('stoning', 'condition'), ent('acid-blob', 'monster'), ent('cockatrice', 'monster'), ent('amulet-of-life-saving', 'item')];
const cpFacts = [
  fact('acid-blob', 'cures-condition', '#stoning'),
  fact('stoning', 'cured-by', '#acid-blob'),
  fact('cockatrice', 'causes-condition', '#stoning'),
  fact('stoning', 'prevented-by', '#amulet-of-life-saving'),
  fact('acid-blob', 'weight', 30),
  fact('acid-blob', 'cost', 0),
  fact('acid-blob', 'ac-base', 8),
  fact('acid-blob', 'burns', false),
  fact('acid-blob', 'rots', false),
  fact('acid-blob', 'corrodes', true),
  fact('acid-blob', 'rusts', 'false'),
  fact('acid-blob', 'monster-flag', 'acid'),
  fact('acid-blob', 'monster-flag', 'amorphous'),
  fact('acid-blob', 'monster-flag', 'mindless'),
  fact('acid-blob', 'monster-flag', 'unsolid'),
  fact('acid-blob', 'anchored-in', 'nh:src/monst.c'),
  fact('acid-blob', 'statement', 'Acid blobs are passive creatures whose corpse cures petrification when eaten.')
];
const cpModel = new Cart.store.Model({cluster: {id: C, version: 1}, records: {entity: cpEnts, fact: cpFacts}}, {layer_kind: 'general'});
const cpProj = Cart.lib.layout.relations.project(cpModel);
const cpFolded = Cart.lib.layout.compass.collectZones(cpModel, cpProj, C + '#stoning', {foldInverses: true});
const cpUnfolded = Cart.lib.layout.compass.collectZones(cpModel, cpProj, C + '#stoning', {foldInverses: false});
const foldedAcid = cpFolded.right.find(g => g.q === C + '#acid-blob');
const classified = Cart.attrs.classify(Cart.attrs.literalFactsOf(cpModel, C + '#acid-blob'));

console.log(JSON.stringify({
  containment: {
    autoShowLoose: ctAuto.showLoose,
    autoLooseCount: ctAuto.looseCount,
    autoRootIds: ctAuto.roots.map(r => r.id),
    shownLabels: ctShown.roots.filter(r => r.synthetic).map(r => r.label).sort(),
    smallAutoShowLoose: ctSmallAuto.showLoose,
    autoHideZeroNested: Cart.lib.layout.containment.shouldAutoHideUnnested(50, 0)
  },
  graph: {
    types: gTypes,
    backboneMode: gGuardBackbone.guard && gGuardBackbone.guard.mode,
    backboneTotal: gGuardBackbone.guard && gGuardBackbone.guard.total,
    backboneCount: gGuardBackbone.nodes.length,
    backboneHasAllBranches: gGuardBackbone.nodes.filter(n => n.e.type === 'dungeon-branch').length,
    backboneHasAllRoles: gGuardBackbone.nodes.filter(n => n.e.type === 'role').length,
    backboneHasHubMonsters: gGuardBackbone.nodes.filter(n => n.qid === C + '#mon-0' || n.qid === C + '#mon-1').length,
    egoMode: gGuardEgo.guard && gGuardEgo.guard.mode,
    egoCenter: gGuardEgo.guard && gGuardEgo.guard.center,
    egoHasBranch3: gGuardEgo.nodes.some(n => n.qid === C + '#branch-3'),
    egoUnderCap: gGuardEgo.nodes.length < 30,
    byTypeGuarded: !!gGuardByType.guard,
    overrideGuarded: !!gGuardOverride.guard
  },
  compass: {
    foldedCount: cpFolded.foldedCount,
    foldedLeft: cpFolded.left.map(g => g.q.split('#')[1]).sort(),
    foldedRight: cpFolded.right.map(g => g.q.split('#')[1]).sort(),
    acidBidir: !!(foldedAcid && foldedAcid.bidirectional),
    acidPill: foldedAcid ? Cart.lib.layout.compass.pillLabel(foldedAcid) : null,
    unfoldedLeft: cpUnfolded.left.map(g => g.q.split('#')[1]).sort(),
    unfoldedRight: cpUnfolded.right.map(g => g.q.split('#')[1]).sort()
  },
  attrs: {
    scalars: classified.scalars.map(x => x.predicate),
    bools: classified.bools.map(x => [x.predicate, x.value]),
    tags: classified.tags.map(x => [x.predicate, x.facts.length]),
    prose: classified.prose.map(x => x.predicate),
    compactCount: classified.compactCount
  }
}));
