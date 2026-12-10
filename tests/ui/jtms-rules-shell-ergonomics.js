'use strict';

const {FakeEl, installDom, loadUiFiles} = require('./dom-shim');

const [uiRoot] = process.argv.slice(2);
const {bodyEl} = installDom({
  location: {origin: 'http://localhost'},
  raf: 'timer'
});

let fetchLog = [];
let mockVersion = 3;
let mockExportJsonl = '';
let mockQueryResponse = {bindings: [], total: 0, variables: []};
let mockRulesResponse = null;

globalThis.fetch = function (url, init) {
  const body = init && init.body ? JSON.parse(init.body) : null;
  fetchLog.push({url, method: (init && init.method) || 'GET', body});
  const ok = obj => Promise.resolve({ok: true, status: 200, text: () => Promise.resolve(typeof obj === 'string' ? obj : JSON.stringify(obj))});
  if (url.includes('/api/tools/list_clusters')) return ok({clusters: [{id: 'nh', layer_kind: 'general', gate_status: 'draft', version: mockVersion, imports: []}]});
  if (url.includes('/api/tools/get_gaps')) return ok({findings: [], counts: {}});
  if (url.includes('/export?format=jsonl')) return ok(mockExportJsonl);
  if (url.includes('/api/tools/mutate')) {
    return ok({
      retracted: [], cascaded: [], fact_ids: ['f-new'], created_entities: [], updated_entities: [],
      cluster_version: mockVersion + 1, missing_expected_facets: [], frontier_stubs: [],
      active_contradictions: [], possible_duplicates: []
    });
  }
  if (url.includes('/api/tools/query')) return ok(mockQueryResponse);
  if (url.includes('/api/tools/list_rules')) return ok({rules: mockRulesResponse || [], total: (mockRulesResponse || []).length});
  if (url.includes('/api/tools/define_rule')) {
    return ok({
      rule: Object.assign({
        cluster: body.cluster, name: body.name, direction: body.direction, importance: body.importance,
        body: body.body, head: body.head, enabled: body.enabled, description: body.description || null
      }, {}),
      cluster_version: mockVersion + 1,
      derived_fact_count: 2
    });
  }
  if (url.includes('/api/tools/undefine_rule')) return ok({deleted: body.name, cluster_version: mockVersion + 1});
  if (url.includes('/api/tools/explain')) return ok({fact: null, tree: {}, nogoods: []});
  return ok({});
};

loadUiFiles(uiRoot, [
  'core/00-dom.js', 'core/10-api.js', 'core/20-store.js', 'core/30-present.js',
  'core/40-dialogs.js', 'core/42-cmd.js', 'core/45-edit-queue.js', 'core/50-shell.js', 'core/60-palettes.js',
  'lib/layout/attrs.js', 'lib/layout/common.js', 'lib/layout/force.js', 'lib/layout/layered.js',
  'lib/layout/panzoom.js', 'lib/layout/jtms-sim.js', 'lib/query/clauses.js',
  'views/jtms/00-nogoods.js', 'views/jtms/view.js',
  'views/rules/view.js',
  'views/query/00-engine.js', 'views/query/10-presets.js', 'views/query/20-codec-history.js', 'views/query/view.js'
]);

(async () => {
  const registeredViews = {};
  Cart.shell.views().forEach(v => { registeredViews[v.id] = v; });

  // 1. JTMS: OUT-list non-monotonic re-activation, 3-valued UNKNOWN,
  //    OUT-antecedent ¬ badges, nogood culprit Retract, & Reverse arrows (Joshua)
  const jtmsSnap = {
    cluster: {id: 'nh', version: 3, imports: []},
    records: {
      entity: [
        {qid: 'nh#tweety', slug: 'tweety', canonical_name: 'Tweety', meta_kind: 'concept', type: 'animal', is_stub: false},
        {qid: 'nh#paradox', slug: 'paradox', canonical_name: 'Paradox', meta_kind: 'concept', type: 'animal', is_stub: false}
      ],
      fact: [
        {id: 'f-bird', subject: 'nh#tweety', predicate: 'is-bird', status: 'active', source_ref: 'doc:birds', object: {literal: true}},
        {id: 'f-penguin', subject: 'nh#tweety', predicate: 'is-penguin', status: 'active', source_ref: 'doc:birds', object: {literal: true}},
        {id: 'f-flies', subject: 'nh#tweety', predicate: 'can-fly', status: 'active', source_ref: 'rule:default-fly', object: {literal: true}},
        {id: 'f-odd', subject: 'nh#paradox', predicate: 'self-neg', status: 'active', source_ref: 'rule:odd', object: {literal: true}},
        {id: 'f-color-red', subject: 'nh#tweety', predicate: 'color', status: 'disputed', source_ref: 'doc:a', object: {literal: 'red'}},
        {id: 'f-color-blue', subject: 'nh#tweety', predicate: 'color', status: 'disputed', source_ref: 'doc:b', object: {literal: 'blue'}}
      ],
      justification: [
        {id: 'j-bird', fact_id: 'f-bird', support: 'source', antecedents: [], out_antecedents: []},
        {id: 'j-penguin', fact_id: 'f-penguin', support: 'source', antecedents: [], out_antecedents: []},
        {id: 'j-flies', fact_id: 'f-flies', support: 'rule', rule_name: 'default-fly', antecedents: ['f-bird'], out_antecedents: ['f-penguin']},
        {id: 'j-odd', fact_id: 'f-odd', support: 'rule', rule_name: 'odd-cycle', antecedents: [], out_antecedents: ['f-odd']}
      ]
    }
  };
  const jtmsModel = new Cart.store.Model(jtmsSnap, {id: 'nh', layer_kind: 'general', version: 3});
  jtmsModel.setFindings([
    {
      kind: 'single-valued-contradiction',
      severity: 'blocking',
      subjects: ['nh#tweety'],
      detail: {
        predicate: 'color',
        fact_ids: ['f-color-red', 'f-color-blue'],
        culprit_fact_ids: ['f-color-red', 'f-color-blue'],
        nogood_summary: 'Nogood (single-valued:color): retract at least one culprit premise'
      }
    }
  ]);
  Cart.state.model = jtmsModel;

  const J = Cart.lib.layout.jtms;
  const net = J.build(jtmsModel);
  const baseLab = J.label(net);
  const simRetractPenguin = J.simulate(net, ['f-penguin'], baseLab);
  const jtmsSimResult = {
    hasOutAntecedents: net.hasOutAntecedents,
    baseBirdIn: baseLab.in.has('f-bird'),
    basePenguinIn: baseLab.in.has('f-penguin'),
    baseFliesIn: baseLab.in.has('f-flies'),
    baseFliesLabel: baseLab.labels.get('f-flies'),
    baseOddLabel: baseLab.labels.get('f-odd'),
    afterFliesIn: simRetractPenguin.after.in.has('f-flies'),
    reactivated: simRetractPenguin.reactivated,
    fliesStateAfter: simRetractPenguin.state('f-flies')
  };

  // Mount JTMS view on f-flies and inspect OUT-antecedent edge, ¬ badge, culprit retract, and Reverse arrows toggle
  const origUntell = Cart.cmd.untell;
  const untellSpy = [];
  Cart.cmd.untell = (c, fid, reason, opts) => { untellSpy.push({c, fid, reason, opts}); return Promise.resolve({retracted: fid, cascaded: []}); };

  const jtmsEl = new FakeEl('div');
  const jtmsMounted = registeredViews.jtms.mount(jtmsEl, {
    cluster: 'nh', model: jtmsModel, mode: 'general', focus: {obj: jtmsModel.facts.get('f-flies'), type: 'fact'},
    isEnabled: () => true, navigate: () => {}, setFocus: () => {}, refresh: () => {}, api: Cart.api
  });
  await new Promise(r => setTimeout(r, 30));
  const negEdges = jtmsEl.querySelectorAll('.je-neg');
  const negBadges = jtmsEl.querySelectorAll('.jneg-badge');
  const negBadgeText = negBadges.map(b => b.textContent);
  const forwardReverseAttr = jtmsEl.querySelector('.jtmsview').getAttribute('data-reverse');
  const culpritBtn = jtmsEl.querySelector('.jbtn-retract-culprit');
  const nogoodText = jtmsEl.querySelector('.jnogoods') ? jtmsEl.querySelector('.jnogoods').textContent : '';
  if (culpritBtn) culpritBtn.click();
  const revChk = jtmsEl.querySelector('.jreverse-chk');
  revChk.checked = true;
  revChk.fire('change');
  await new Promise(r => setTimeout(r, 30));
  const reversedAttr = jtmsEl.querySelector('.jtmsview').getAttribute('data-reverse');
  const reversedEdgeCount = jtmsEl.querySelectorAll('.je').length;
  jtmsMounted.unmount();
  Cart.cmd.untell = origUntell;

  // 2. Rules View (order: 68): listing, body->head, match counts, Define & Undefine
  const rulesSnap = {
    cluster: {id: 'nh', version: 4, imports: []},
    records: {
      entity: [
        {qid: 'nh#silver-mail', slug: 'silver-mail', canonical_name: 'Silver Dragon Scale Mail', meta_kind: 'concept', type: 'armor', is_stub: false},
        {qid: 'nh#reflection', slug: 'reflection', canonical_name: 'Reflection', meta_kind: 'concept', type: 'intrinsic', is_stub: false},
        {qid: 'nh#breath-ray', slug: 'breath-ray', canonical_name: 'Breath Ray', meta_kind: 'concept', type: 'attack', is_stub: false}
      ],
      fact: [
        {id: 'f-g1', subject: 'nh#silver-mail', predicate: 'grants-intrinsic', status: 'active', object: {entity: 'nh#reflection'}},
        {id: 'f-b1', subject: 'nh#reflection', predicate: 'blocks-attack', status: 'active', object: {entity: 'nh#breath-ray'}},
        {id: 'f-p1', subject: 'nh#silver-mail', predicate: 'protects-against', status: 'active', object: {entity: 'nh#breath-ray'}}
      ],
      justification: [
        {id: 'j-p1', fact_id: 'f-p1', support: 'rule', rule_name: 'armor-protects', antecedents: ['f-g1', 'f-b1']}
      ],
      rule: [
        {
          cluster: 'nh', name: 'armor-protects', direction: 'forward', importance: 10, enabled: true,
          description: 'Armor protects against attacks blocked by its intrinsic',
          body: [{subject: '?armor', predicate: 'grants-intrinsic', object: '?i'}, {subject: '?i', predicate: 'blocks-attack', object: '?atk'}],
          head: {subject: '?armor', predicate: 'protects-against', object: '?atk'}
        },
        {
          cluster: 'nh', name: 'lazy-guard', direction: 'backward', importance: 5, enabled: false,
          body: {subject: '?x', predicate: 'grants-intrinsic', object: '?y'},
          head: {subject: '?x', predicate: 'has-trait', object: '?y'}
        }
      ]
    }
  };
  const rulesModel = new Cart.store.Model(rulesSnap, {id: 'nh', layer_kind: 'general', version: 4});
  mockRulesResponse = rulesSnap.records.rule.slice();
  fetchLog = [];
  const rulesEl = new FakeEl('div');
  const rulesMounted = registeredViews.rules.mount(rulesEl, {
    cluster: 'nh', model: rulesModel, mode: 'general', focus: null,
    isEnabled: () => true, navigate: () => {}, setFocus: () => {}, refresh: () => {}, api: Cart.api
  });
  await new Promise(r => setImmediate(r));
  const ruleCards = rulesEl.querySelectorAll('.rule-card');
  const armorCard = ruleCards.find(c => c.getAttribute('data-rule-name') === 'armor-protects');
  const rulesRenderChecks = {
    viewOrder: registeredViews.rules.order,
    cardCount: ruleCards.length,
    armorHasForwardDir: !!(armorCard && armorCard.querySelector('.dir-forward')),
    armorText: armorCard ? armorCard.textContent : '',
    armorMatchesText: armorCard && armorCard.querySelector('.rule-matches') ? armorCard.querySelector('.rule-matches').textContent : '',
    armorDerivedText: armorCard && armorCard.querySelector('.rule-derived') ? armorCard.querySelector('.rule-derived').textContent : ''
  };
  rulesEl.querySelector('.rf-name').value = 'new-chain';
  rulesEl.querySelector('.rf-dir').value = 'backward';
  rulesEl.querySelector('.rf-imp').value = '7';
  rulesEl.querySelector('.rf-body').value = '[grants-intrinsic ?a ?i] & [blocks-attack ?i ?atk]';
  rulesEl.querySelector('.rf-head').value = '[shields-from ?a ?atk]';
  rulesEl.querySelector('.rules-form').fire('submit');
  await new Promise(r => setImmediate(r));
  const defineCall = fetchLog.find(c => c.url.includes('/api/tools/define_rule'));
  const undefBtn = rulesEl.querySelectorAll('.rule-undefine-btn').find(b => b.getAttribute('data-rule-name') === 'lazy-guard');
  if (undefBtn) undefBtn.click();
  await new Promise(r => setImmediate(r));
  const undefCall = fetchLog.find(c => c.url.includes('/api/tools/undefine_rule'));
  rulesMounted.unmount();

  // 3. Query View: Queries history (15 cap), C-n/C-p & j/k stepper, Pattern (?var) mode
  Cart.queryView.clearHistory('nh');
  const queryFocusLog = [];
  const queryNavLog = [];
  const qEl = new FakeEl('div');
  const qMounted = registeredViews.query.mount(qEl, {
    cluster: 'nh', model: rulesModel, mode: 'general', focus: null, hashQuery: '',
    isEnabled: () => true,
    navigate: (v, obj, type) => queryNavLog.push({v, obj, type}),
    setFocus: (obj, type) => queryFocusLog.push({obj, type}),
    setHashQuery: () => {},
    api: Cart.api
  });
  const typeSel = qEl.querySelector('.q-type-sel');
  typeSel.value = 'armor';
  typeSel.fire('change');
  const histChipsAfterType = qEl.querySelectorAll('.q-hist-chip');
  const allChip = histChipsAfterType.find(c => c.textContent.includes('All entities'));
  if (allChip) allChip.click();
  const rowsAfterRestore = qEl.querySelectorAll('tbody tr').length;

  const firstRowQid = qEl.querySelectorAll('tbody tr')[0].getAttribute('data-qid');
  const secondRowQid = qEl.querySelectorAll('tbody tr')[1].getAttribute('data-qid');
  document.fire('keydown', {key: 'n', ctrlKey: true});
  const afterCtrlN = qEl.querySelector('tbody tr.q-cursor').getAttribute('data-qid');
  document.fire('keydown', {key: 'p', ctrlKey: true});
  const afterCtrlP = qEl.querySelector('tbody tr.q-cursor').getAttribute('data-qid');
  const tableWrap = qEl.querySelector('.q-table-wrap');
  tableWrap.focus();
  tableWrap.fire('keydown', {key: 'j'});
  const afterJ = qEl.querySelector('tbody tr.q-cursor').getAttribute('data-qid');
  tableWrap.fire('keydown', {key: 'k'});
  const afterK = qEl.querySelector('tbody tr.q-cursor').getAttribute('data-qid');

  for (let i = 0; i < 20; i++) {
    Cart.queryView.recordHistory('nh', {mode: 'faceted', key: 'k' + i, label: 'q' + i, count: i, spec: {type: '', search: 'q' + i, clauses: []}});
  }
  const histCappedLen = Cart.queryView.getHistory('nh').length;

  mockQueryResponse = {
    variables: ['?armor', '?i', '?atk'],
    total: 1,
    bindings: [
      {
        '?armor': 'nh#silver-mail',
        '?i': 'nh#reflection',
        '?atk': 'nh#breath-ray',
        _proof: {fact_ids: ['f-g1', 'f-b1'], steps: [{fact_id: 'f-g1'}, {fact_id: 'f-b1'}]}
      }
    ]
  };
  fetchLog = [];
  const patBtn = qEl.querySelectorAll('.q-mode-btn').find(b => b.getAttribute('data-mode') === 'pattern');
  patBtn.click();
  qEl.querySelector('.q-pat-input').value = '[grants-intrinsic ?armor ?i] & [blocks-attack ?i ?atk]';
  qEl.querySelector('.q-pat-run').click();
  await new Promise(r => setImmediate(r));
  const patQueryCall = fetchLog.find(c => c.url.includes('/api/tools/query'));
  const patPresCount = qEl.querySelectorAll('.q-pat-table .pres-entity').length;
  const explainBtn = qEl.querySelector('.q-explain-btn');
  if (explainBtn) explainBtn.click();
  qMounted.unmount();

  // 4. Statice Browser 3-Way End Edits Conflict Resolution
  const makeSnapJsonl = (ver, weightVal, colorVal, noteVal) => [
    JSON.stringify({record: 'cluster', id: 'nh', version: ver, imports: []}),
    JSON.stringify({record: 'entity', qid: 'nh#sword', slug: 'sword', canonical_name: 'Sword', meta_kind: 'concept', type: 'weapon', is_stub: false}),
    JSON.stringify({record: 'predicate-def', cluster: 'nh', slug: 'weight', cardinality: 'single', value_kind: 'literal', literal_datatype: 'integer'}),
    JSON.stringify({record: 'predicate-def', cluster: 'nh', slug: 'color', cardinality: 'single', value_kind: 'literal', literal_datatype: 'string'}),
    JSON.stringify({record: 'predicate-def', cluster: 'nh', slug: 'note', cardinality: 'single', value_kind: 'literal', literal_datatype: 'string'}),
    JSON.stringify({record: 'fact', id: 'fw-' + ver, subject: 'nh#sword', predicate: 'weight', status: 'active', object: {literal: weightVal, datatype: 'integer'}}),
    JSON.stringify({record: 'fact', id: 'fc-' + ver, subject: 'nh#sword', predicate: 'color', status: 'active', object: {literal: colorVal, datatype: 'string'}}),
    JSON.stringify({record: 'fact', id: 'fn-' + ver, subject: 'nh#sword', predicate: 'note', status: 'active', object: {literal: noteVal, datatype: 'string'}})
  ].join('\n');

  mockVersion = 3;
  mockExportJsonl = makeSnapJsonl(3, 10, 'iron', 'base-note');
  Cart.store.invalidate('nh');
  const baseM = await Cart.store.cluster('nh');

  Cart.cmd.queue.begin();
  await Cart.cmd.untell('nh', 'fw-3', 'change weight');
  await Cart.cmd.tell('nh', [{subject: 'nh#sword', predicate: 'weight', object: {literal: 20, datatype: 'integer'}}]);
  await Cart.cmd.untell('nh', 'fc-3', 'change color');
  await Cart.cmd.tell('nh', [{subject: 'nh#sword', predicate: 'color', object: {literal: 'gold', datatype: 'string'}}]);

  mockVersion = 5;
  mockExportJsonl = makeSnapJsonl(5, 15, 'silver', 'concurrent-note');
  const freshSnap = Cart.api.parseJsonl(mockExportJsonl);
  const freshM = new Cart.store.Model(freshSnap, {id: 'nh', layer_kind: 'general', version: 5});

  const cNone = Cart.cmd.conflictsFor('nh', baseM, freshM, 'none');
  const cChanged = Cart.cmd.conflictsFor('nh', baseM, freshM, 'changed');
  const cAll = Cart.cmd.conflictsFor('nh', baseM, freshM, 'all');

  fetchLog = [];
  Cart.cmd.queue.setComparePolicy('changed');
  Cart.cmd.queue.setDifferenceAction('abort');
  const abortRes = await Cart.cmd.queue.end();
  const abortMutateCalls = fetchLog.filter(c => c.url.includes('/api/tools/mutate')).length;
  const abortQueueKept = Cart.cmd.queue.isOpen() && Cart.cmd.queue.size() === 4;

  fetchLog = [];
  Cart.cmd.queue.setComparePolicy('all');
  Cart.cmd.queue.setDifferenceAction('query');
  const endPromise = Cart.cmd.queue.end();
  await new Promise(r => setTimeout(r, 15));
  const crDlg = document.querySelector('.cr-dialog');
  const crRows = crDlg ? crDlg.querySelectorAll('.cr-row') : [];
  const weightRow = crRows.find(r => r.getAttribute('data-predicate') === 'weight');
  const colorRow = crRows.find(r => r.getAttribute('data-predicate') === 'color');
  const noteRow = crRows.find(r => r.getAttribute('data-predicate') === 'note');
  const wOld = weightRow.querySelector('.cr-radio-old'); wOld.checked = true; wOld.fire('change');
  const cProp = colorRow.querySelector('.cr-radio-proposed'); cProp.checked = true; cProp.fire('change');
  const nCur = noteRow.querySelector('.cr-radio-current'); nCur.checked = true; nCur.fire('change');
  crDlg.querySelector('.cr-commit').click();
  await endPromise;
  const resolvedMutate = fetchLog.find(c => c.url.includes('/api/tools/mutate'));
  Cart.cmd.queue.setComparePolicy('changed');
  Cart.cmd.queue.setDifferenceAction('query');

  // 5. Middle-Click 'Describe Predicate' Transient Typeout (Space & Esc dismiss)
  const richPredSnap = {
    cluster: {id: 'nh', version: 5, imports: []},
    records: {
      entity: [{qid: 'nh#sword', slug: 'sword', canonical_name: 'Sword', meta_kind: 'concept', type: 'weapon', is_stub: false}],
      'predicate-def': [{
        cluster: 'nh', slug: 'rarity', cardinality: 'single', value_kind: 'literal', literal_datatype: 'string',
        domain_types: ['weapon'], range_types: [], allowed_values: ['common', 'rare', 'legendary'],
        inverse: 'rarity-of', unique: false, read_only: true, description: 'Rarity tier of an item'
      }],
      fact: [{id: 'fr1', subject: 'nh#sword', predicate: 'rarity', status: 'active', object: {literal: 'rare'}}]
    }
  };
  Cart.state.model = new Cart.store.Model(richPredSnap, {id: 'nh', layer_kind: 'general', version: 5});
  const predEl = Cart.present('rarity', 'predicate');
  bodyEl.appendChild(predEl);
  Cart.presentation.gesture(predEl, 'middle');
  const typeoutOpen1 = Cart.presentation.isTypeoutOpen();
  const typeoutEl1 = document.querySelector('.typeout');
  const typeoutText = typeoutEl1 ? typeoutEl1.textContent : '';
  document.fire('keydown', {key: ' ', code: 'Space'});
  const typeoutAfterSpace = Cart.presentation.isTypeoutOpen();
  Cart.presentation.gesture(predEl, 'middle');
  const typeoutOpen2 = Cart.presentation.isTypeoutOpen();
  document.fire('keydown', {key: 'Escape'});
  const typeoutAfterEsc = Cart.presentation.isTypeoutOpen();

  // 6. Global ':' Command Palette
  Cart.state.clusterId = 'nh';
  Cart.state.info = {id: 'nh', layer_kind: 'general', version: 5, gate_status: 'draft'};
  const allCmdNames = Cart.shell.buildCommands().map(c => c.name);
  const cpEl = Cart.shell.openCommandPalette();
  const cpInput = cpEl.querySelector('.cp-input');
  cpInput.value = 'Export Statice';
  cpInput.fire('input');
  const staticeFiltered = cpEl.querySelectorAll('.cp-item').map(x => x.getAttribute('data-cmd-id'));
  cpInput.fire('keydown', {key: 'Enter'});
  const cpClosedAfterRun = !document.querySelector('.cp-backdrop');

  Cart.shell.openCommandPalette();
  const cpIn2 = document.querySelector('.cp-input');
  cpIn2.value = 'Export Joshua'; cpIn2.fire('input'); cpIn2.fire('keydown', {key: 'Enter'});

  const themeBefore = localStorage.getItem('cart.theme');
  Cart.shell.openCommandPalette();
  const cpIn3 = document.querySelector('.cp-input');
  cpIn3.value = 'Toggle Theme'; cpIn3.fire('input'); cpIn3.fire('keydown', {key: 'Enter'});
  const themeAfter = localStorage.getItem('cart.theme');

  Cart.shell.openCommandPalette();
  const cpIn4 = document.querySelector('.cp-input');
  cpIn4.value = 'Begin Edits'; cpIn4.fire('input'); cpIn4.fire('keydown', {key: 'Enter'});
  const editingAfterCmd = Cart.cmd.queue.isOpen();
  Cart.cmd.queue.abort();

  console.log(JSON.stringify({
    jtmsSimResult,
    jtmsView: {
      negEdgeCount: negEdges.length,
      negBadgeCount: negBadges.length,
      negBadgeText,
      forwardReverseAttr,
      reversedAttr,
      reversedEdgeCount,
      nogoodHasSummary: nogoodText.includes('Nogood (single-valued:color)'),
      culpritRetractCalls: untellSpy
    },
    rulesRenderChecks,
    defineCall: defineCall ? {url: defineCall.url, body: defineCall.body} : null,
    undefCall: undefCall ? {url: undefCall.url, body: undefCall.body} : null,
    queryChecks: {
      histCountBeforeCap: histChipsAfterType.length,
      rowsAfterRestore,
      firstRowQid,
      secondRowQid,
      afterCtrlN,
      afterCtrlP,
      afterJ,
      afterK,
      focusLogLen: queryFocusLog.length,
      lastFocusQids: queryFocusLog.slice(-4).map(x => x.obj),
      histCappedLen,
      patQueryCall: patQueryCall ? {url: patQueryCall.url, body: patQueryCall.body} : null,
      patPresCount,
      queryNavLog
    },
    conflictChecks: {
      cNoneLen: cNone.length,
      cChangedPreds: cChanged.map(r => r.predicate).sort(),
      cAllPreds: cAll.map(r => r.predicate).sort(),
      abortAborted: !!(abortRes && abortRes.aborted),
      abortMutateCalls,
      abortQueueKept,
      crRowCount: crRows.length,
      resolvedMutate: resolvedMutate ? {url: resolvedMutate.url, body: resolvedMutate.body} : null
    },
    typeoutChecks: {
      typeoutOpen1,
      typeoutAfterSpace,
      typeoutOpen2,
      typeoutAfterEsc,
      hasCardinality: typeoutText.includes('single'),
      hasValueKind: typeoutText.includes('literal'),
      hasDatatype: typeoutText.includes('string'),
      hasDomain: typeoutText.includes('weapon'),
      hasAllowed: typeoutText.includes('legendary'),
      hasInverse: typeoutText.includes('rarity-of'),
      hasReadOnly: typeoutText.includes('read_only') && typeoutText.includes('true'),
      hasDescription: typeoutText.includes('Rarity tier of an item')
    },
    paletteChecks: {
      hasBeginEdits: allCmdNames.includes('Begin Edits'),
      hasEndEdits: allCmdNames.includes('End Edits'),
      hasAbortEdits: allCmdNames.includes('Abort Edits'),
      hasRefresh: allCmdNames.includes('Refresh'),
      hasExportJsonl: allCmdNames.includes('Export JSONL'),
      hasExportStatice: allCmdNames.includes('Export Statice'),
      hasExportJoshua: allCmdNames.includes('Export Joshua'),
      hasToggleTheme: allCmdNames.includes('Toggle Theme'),
      hasSwitchRules: allCmdNames.includes('Switch View: Rules'),
      hasSwitchQuery: allCmdNames.includes('Switch View: Query'),
      staticeFiltered,
      cpClosedAfterRun,
      downloadedUrls: globalThis.__downloadedUrls,
      themeBefore,
      themeAfter,
      editingAfterCmd
    }
  }));
  process.exit(0);
})().catch(e => { console.error(e); process.exit(1); });
