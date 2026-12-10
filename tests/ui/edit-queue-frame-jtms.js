'use strict';

const {FakeEl, installDom, loadUiFiles} = require('./dom-shim');

const [uiRoot] = process.argv.slice(2);
installDom({localStorage: {'cart.agent': 'human:tester'}});

const registeredViews = {};
const translators = [];
globalThis.Cart = {
  registerView: spec => { registeredViews[spec.id] = spec; },
  translator: spec => { translators.push(spec); },
  state: {model: null, clusters: [{id: 'lab', layer_kind: 'general', version: 3, imports: []}], view: 'frame'},
  shell: {focusKey: () => null, resolveFocus: () => null, isEnabled: () => true, noteWrite: () => {}, renderStatus: () => {}},
  context: {push: () => ({}), pop: () => {}, top: () => null}
};

// Mock fetch for API calls
let fetchLog = [];
let nextMutateStatus = 200;
let nextMutateBody = null;
const serverExportVersion = 3;
const baseJsonl = () => [
  JSON.stringify({record: 'cluster', id: 'lab', version: serverExportVersion, imports: []}),
  JSON.stringify({record: 'entity', qid: 'lab#sword', slug: 'sword', canonical_name: 'Sword', aliases: ['Blade'], summary: 'Old summary', meta_kind: 'concept', type: 'weapon', is_stub: false}),
  JSON.stringify({record: 'fact', id: 'f1', subject: 'lab#sword', predicate: 'weight', status: 'active', object: {literal: 10, datatype: 'integer'}}),
  JSON.stringify({record: 'fact', id: 'f2', subject: 'lab#sword', predicate: 'serial-no', status: 'active', object: {literal: 'SN-001', datatype: 'string'}})
].join('\n');

globalThis.fetch = function (url, init) {
  const body = init && init.body ? JSON.parse(init.body) : null;
  fetchLog.push({url, method: (init && init.method) || 'GET', body});
  const ok = obj => Promise.resolve({ok: true, status: 200, text: () => Promise.resolve(typeof obj === 'string' ? obj : JSON.stringify(obj))});
  if (url.includes('list_clusters')) {
    return ok({clusters: [{id: 'lab', layer_kind: 'general', version: serverExportVersion, imports: []}]});
  }
  if (url.includes('/export?')) {
    return ok(baseJsonl());
  }
  if (url.includes('get_gaps')) {
    return ok({findings: [], counts: {}});
  }
  if (url.includes('/api/tools/mutate')) {
    if (nextMutateStatus !== 200) {
      const st = nextMutateStatus;
      const b = nextMutateBody;
      nextMutateStatus = 200;
      nextMutateBody = null;
      return Promise.resolve({ok: false, status: st, text: () => Promise.resolve(JSON.stringify(b))});
    }
    return ok({
      retracted: (body.untells || []).map(u => u.fact_id),
      cascaded: [],
      fact_ids: (body.facts || []).map((_, i) => 'nf-' + i),
      created_entities: [],
      updated_entities: [],
      cluster_version: (body.expected_version || 3) + 1,
      missing_expected_facets: [],
      frontier_stubs: [],
      active_contradictions: [],
      possible_duplicates: []
    });
  }
  if (url.includes('/api/tools/unjustify')) {
    return ok({fact_id: 'f1', justification_id: body.justification_id, fact_status: 'active', retracted_facts: [], remaining_justifications: 1, cluster_version: 4});
  }
  if (url.includes('/api/tools/define_type')) {
    return ok({type: body.type, inherited_expected: [], cluster_version: 5});
  }
  return ok({});
};

loadUiFiles(uiRoot, [
  'core/00-dom.js', 'core/10-api.js', 'core/20-store.js', 'core/30-present.js',
  'core/40-dialogs.js', 'core/42-cmd.js', 'core/45-edit-queue.js',
  'lib/forms/schema-slots.js', 'lib/forms/widgets.js',
  'lib/layout/common.js', 'lib/layout/relations.js', 'lib/layout/relprose.js',
  'lib/layout/force.js', 'lib/layout/layered.js', 'lib/layout/panzoom.js', 'lib/layout/jtms-sim.js',
  'views/inspector/view.js', 'views/frame/view.js', 'views/jtms/00-nogoods.js', 'views/jtms/view.js'
]);

(async () => {
  // 1. parseLiteral & objectFor
  const P = Cart.cmd.parseLiteral;
  const O = Cart.cmd.objectFor;
  const parseChecks = {
    autoInt: P('42'),
    autoNegInt: P('-7'),
    autoZero: P('0'),
    autoDec: P('3.14'),
    autoNegDec: P('-0.5'),
    autoTrue: P('true'),
    autoFalse: P('false'),
    autoStr: P('hello world'),
    explicitInt: P('20', 'integer'),
    explicitDec: P('20', 'decimal'),
    explicitBool: P('false', 'boolean'),
    explicitDate: P('2026-12-09', 'date'),
    explicitJson: P('{"k":1}', 'json'),
    explicitStrNum: P('42', 'string'),
    objEntity: O('entity', ' lab#sword '),
    objInt: O('literal', '20', 'integer'),
    objStrNum: O('literal', '42', 'string'),
    badIntThrows: (() => { try { P('abc', 'integer'); return false; } catch (e) { return true; } })(),
    badBoolThrows: (() => { try { P('yes', 'boolean'); return false; } catch (e) { return true; } })(),
    badJsonThrows: (() => { try { P('{bad', 'json'); return false; } catch (e) { return true; } })()
  };

  // 2. End Edits atomic mutate batching + non-mutate fallback + HTTP 409 CAS handling
  await Cart.store.cluster('lab');
  fetchLog = [];
  Cart.cmd.queue.begin();
  await Cart.cmd.untell('lab', 'f1', 'replacing weight');
  await Cart.cmd.tell('lab', [{subject: 'lab#sword', predicate: 'weight', object: P('25', 'integer')}],
    {entities: [{slug: 'sword', canonical_name: 'Great Sword'}]});
  await Cart.cmd.tell('lab', [{subject: 'lab#sword', predicate: 'color', object: P('silver')}]);
  await Cart.cmd.defineType('lab', {type: 'relic', expected_predicates: [{slug: 'age', cardinality: 'single', value_kind: 'literal'}]});
  await Cart.cmd.queue.end();
  const endEditsCalls = fetchLog.filter(c => c.url.includes('/api/tools/') && !c.url.includes('list_clusters') && !c.url.includes('get_gaps'));

  // HTTP 409 stale-cluster-version test
  await Cart.store.cluster('lab');
  fetchLog = [];
  Cart.cmd.queue.begin();
  await Cart.cmd.untell('lab', 'f1', 'stale test');
  await Cart.cmd.tell('lab', [{subject: 'lab#sword', predicate: 'weight', object: P('99', 'integer')}]);
  await Cart.cmd.defineType('lab', {type: 'never-sent', expected_predicates: [{slug: 'x', cardinality: 'single', value_kind: 'literal'}]});
  nextMutateStatus = 409;
  nextMutateBody = {error: {code: -32013, message: 'Stale cluster version', data: {kind: 'stale-cluster-version', expected: 3, actual: 5}}};
  let conflictCaught = false;
  try { await Cart.cmd.queue.end(); } catch (e) { conflictCaught = Cart.cmd.isStaleVersionError(e); }
  const conflictCalls = fetchLog.filter(c => c.url.includes('/api/tools/') && !c.url.includes('list_clusters') && !c.url.includes('get_gaps'));
  const conflictQueueRestored = Cart.cmd.queue.isOpen() && Cart.cmd.queue.size() === 3;
  const conflictToastText = document.body.textContent;
  Cart.cmd.queue.abort();

  // Direct unjustify test
  fetchLog = [];
  await Cart.cmd.unjustify('lab', 'j-enabled', 'no longer valid', {expected_version: 3});
  const unjDirectCall = fetchLog.find(c => c.url.includes('/api/tools/unjustify'));

  // Shared rich model for Inspector, Frame, Schema Widgets, and JTMS
  const richSnap = {
    cluster: {id: 'lab', version: 3, imports: []},
    records: {
      entity: [
        {qid: 'lab#sword', slug: 'sword', canonical_name: 'Sword', aliases: ['Blade'], summary: 'Old summary', meta_kind: 'concept', type: 'weapon', is_stub: false},
        {qid: 'lab#hero', slug: 'hero', canonical_name: 'Hero', aliases: [], summary: '', meta_kind: 'concept', type: 'agent', is_stub: false}
      ],
      'schema-card': [
        {cluster: 'lab', type: 'weapon', meta_kind: 'concept', expected_predicates: ['weight', 'rarity', 'cursed', 'serial-no', 'owner']},
        {cluster: 'lab', type: 'relic', parent_type: 'weapon', meta_kind: 'concept', expected_predicates: ['rarity']},
        {cluster: 'lab', type: 'agent', meta_kind: 'concept', expected_predicates: []}
      ],
      'predicate-def': [
        {cluster: 'lab', slug: 'weight', cardinality: 'single', value_kind: 'literal', literal_datatype: 'integer', domain_types: ['weapon'], default_value: 5, description: 'Item weight'},
        {cluster: 'lab', slug: 'rarity', cardinality: 'single', value_kind: 'literal', literal_datatype: 'string', allowed_values: ['common', 'rare', 'legendary'], default_value: 'common', unique: false, read_only: false},
        {cluster: 'lab', slug: 'cursed', cardinality: 'single', value_kind: 'literal', literal_datatype: 'boolean', default_value: false},
        {cluster: 'lab', slug: 'serial-no', cardinality: 'single', value_kind: 'literal', literal_datatype: 'string', unique: true, read_only: true, domain_types: ['weapon']},
        {cluster: 'lab', slug: 'owner', cardinality: 'single', value_kind: 'entity', range_types: ['agent'], domain_types: ['weapon']},
        {cluster: 'lab', slug: 'ratio', cardinality: 'single', value_kind: 'literal', literal_datatype: 'decimal', default_value: 1.5}
      ],
      fact: [
        {id: 'f1', subject: 'lab#sword', predicate: 'weight', status: 'active', source_ref: 'doc:items.md', object: {literal: 10, datatype: 'integer'}},
        {id: 'f2', subject: 'lab#sword', predicate: 'serial-no', status: 'active', source_ref: 'doc:items.md', object: {literal: 'SN-001', datatype: 'string'}},
        {id: 'f3', subject: 'lab#sword', predicate: 'rarity', status: 'active', source_ref: 'doc:items.md', object: {literal: 'common', datatype: 'string'}},
        {id: 'f4', subject: 'lab#sword', predicate: 'cursed', status: 'retracted', source_ref: 'doc:items.md', object: {literal: true, datatype: 'boolean'}}
      ],
      justification: [
        {id: 'j-disabled', fact_id: 'f1', support: 'rule', rule_name: 'legacy-weight-rule', antecedents: [], detail: {disabled: true, disabled_reason: 'superseded rule'}},
        {id: 'j-enabled', fact_id: 'f1', support: 'source', rule_name: null, antecedents: [], detail: {source_ref: 'doc:manual.md'}},
        {id: 'j-only-disabled', fact_id: 'f4', support: 'rule', rule_name: 'curse-infer', antecedents: [], detail: {disabled: true, disabled_reason: 'cleared'}}
      ]
    }
  };
  const m = new Cart.store.Model(richSnap, {id: 'lab', layer_kind: 'general', version: 3});
  Cart.state.model = m;

  // 3. Schema-slots & Typed Widgets
  const rarityInfo = Cart.forms.slots.predicateInfo(m, 'rarity');
  const serialInfo = Cart.forms.slots.predicateInfo(m, 'serial-no');
  const weightInfo = Cart.forms.slots.predicateInfo(m, 'weight');
  const ownerInfo = Cart.forms.slots.predicateInfo(m, 'owner');
  const enumEd = Cart.forms.widgets.valueEditor({model: m, kind: 'literal', kinds: ['literal'], allowedValues: rarityInfo.allowedValues, datatype: rarityInfo.literalDatatype, defaultValue: rarityInfo.defaultValue});
  const enumSel = enumEd.querySelector('.cf-enum');
  const enumOptions = enumSel ? enumSel.querySelectorAll('option').map(o => o.value) : [];
  enumSel.value = 'legendary';
  const enumParsed = enumEd.object();
  const boolEd = Cart.forms.widgets.valueEditor({model: m, kind: 'literal', kinds: ['literal'], datatype: 'boolean'});
  const boolSel = boolEd.querySelector('.cf-bool');
  boolSel.value = 'true';
  const boolParsed = boolEd.object();
  const intEd = Cart.forms.widgets.valueEditor({model: m, kind: 'literal', kinds: ['literal'], datatype: 'integer', text: '25'});
  const intHint = intEd.querySelector('.cf-type-hint') ? intEd.querySelector('.cf-type-hint').textContent : '';
  const intParsed = intEd.object();
  const decEd = Cart.forms.widgets.valueEditor({model: m, kind: 'literal', kinds: ['literal'], datatype: 'decimal', text: '2.75'});
  const decHint = decEd.querySelector('.cf-type-hint') ? decEd.querySelector('.cf-type-hint').textContent : '';
  const decParsed = decEd.object();

  // 4. Inspector: inspectPredicate rich fields + atomic modifyFact
  const inspEl = new FakeEl('div');
  const inspCtx = {
    cluster: 'lab', model: m, mode: 'general', focus: {obj: 'serial-no', type: 'predicate'},
    isEnabled: () => true, navigate: () => {}, setFocus: () => {}, refresh: () => {}
  };
  registeredViews.inspector.mount(inspEl, inspCtx);
  const inspSerialText = inspEl.textContent;
  const inspEl2 = new FakeEl('div');
  registeredViews.inspector.mount(inspEl2, Object.assign({}, inspCtx, {focus: {obj: 'rarity', type: 'predicate'}}));
  const inspRarityText = inspEl2.textContent;
  const inspEl3 = new FakeEl('div');
  registeredViews.inspector.mount(inspEl3, Object.assign({}, inspCtx, {focus: {obj: 'owner', type: 'predicate'}}));
  const inspOwnerText = inspEl3.textContent;

  // Test Inspector modifyFact executes ONE atomic mutate
  const origForm = Cart.ui.form;
  const origMutate = Cart.cmd.mutate;
  const origTell = Cart.cmd.tell;
  const origUntell = Cart.cmd.untell;
  const origUnjust = Cart.cmd.unjustify;
  let spyCalls = [];
  Cart.cmd.mutate = (c, payload, opts) => { spyCalls.push({tool: 'mutate', cluster: c, payload, opts}); return Promise.resolve({cluster_version: 4}); };
  Cart.cmd.tell = (c, facts, opts) => { spyCalls.push({tool: 'tell', cluster: c, facts, opts}); return Promise.resolve({cluster_version: 4}); };
  Cart.cmd.untell = (c, fid, reason) => { spyCalls.push({tool: 'untell', cluster: c, fid, reason}); return Promise.resolve({cluster_version: 4}); };
  Cart.cmd.unjustify = (c, jid, reason, opts) => { spyCalls.push({tool: 'unjustify', cluster: c, jid, reason, opts}); return Promise.resolve({cluster_version: 4}); };
  Cart.ui.form = () => Promise.resolve({value: '20', kind: 'literal', retract: true, reason: 'reweighed'});
  const modTranslator = Cart.presentation.applicable({obj: m.facts.get('f1'), type: 'fact'}, null, {cluster: 'lab', model: m, view: 'inspector'})
    .find(t => t.name === 'Modify value…');
  await modTranslator.run(m.facts.get('f1'), {cluster: 'lab', model: m, view: 'inspector'});
  const inspectorModifyCalls = spyCalls.slice();

  // 5. Frame: Entity Frame metadata editing + read-only indicator + atomic apply()
  spyCalls = [];
  const frameEl = new FakeEl('div');
  const frameCtx = {
    cluster: 'lab', model: m, mode: 'general', focus: {obj: 'lab#sword', type: 'entity'},
    isEnabled: () => true, navigate: () => {}, setFocus: () => {}, refresh: () => {},
    api: {tool: () => Promise.resolve({exact: null, candidates: [], resolver: 'lexical'})}
  };
  registeredViews.frame.mount(frameEl, frameCtx);
  const serialSlot = frameEl.querySelectorAll('.fslot').find(s => s.getAttribute('data-facet') === 'serial-no');
  const serialReadOnlyBadge = serialSlot && serialSlot.querySelector('.freadonly-badge') ? serialSlot.querySelector('.freadonly-badge').textContent : '';
  const serialHasInput = !!(serialSlot && serialSlot.querySelector('input'));

  // Edit entity metadata + weight slot + untell reason, then click End (apply)
  const nameIn = frameEl.querySelector('.fmeta-name');
  nameIn.value = 'Excalibur'; nameIn.fire('input');
  const sumIn = frameEl.querySelector('.fmeta-summary');
  sumIn.value = 'Legendary blade'; sumIn.fire('input');
  const aliasIn = frameEl.querySelector('.fmeta-aliases');
  aliasIn.value = 'Caliburn, Sword of Kings'; aliasIn.fire('input');
  const typeSel = frameEl.querySelector('.fmeta-type');
  typeSel.value = 'relic'; typeSel.fire('change');
  const weightSlot = frameEl.querySelectorAll('.fslot').find(s => s.getAttribute('data-facet') === 'weight');
  const weightInput = weightSlot.querySelector('.cf-num');
  weightInput.value = '25'; weightInput.fire('input');
  const reasonTa = frameEl.querySelectorAll('textarea').find(t => t.getAttribute('aria-label') === 'Untell reason');
  reasonTa.value = 'upgraded blade'; reasonTa.fire('input');
  const endBtn = frameEl.querySelectorAll('button').find(b => b.textContent === 'End');
  endBtn.click();
  await new Promise(r => setImmediate(r));
  const frameApplyCalls = spyCalls.slice();

  // Frame: New Entity tab -> defaults prefill + empty-facts entity creation via mutate
  spyCalls = [];
  const newTabBtn = frameEl.querySelectorAll('.ftab').find(b => b.textContent === 'New Entity');
  newTabBtn.click();
  const newTypeSel = frameEl.querySelectorAll('select').find(s => s.getAttribute('aria-label') === 'Type');
  newTypeSel.value = 'weapon'; newTypeSel.fire('change');
  const newRaritySlot = frameEl.querySelectorAll('.fslot').find(s => s.getAttribute('data-facet') === 'rarity');
  const newRarityDefault = newRaritySlot && newRaritySlot.querySelector('.cf-enum') ? newRaritySlot.querySelector('.cf-enum').value : '';
  const newWeightSlot = frameEl.querySelectorAll('.fslot').find(s => s.getAttribute('data-facet') === 'weight');
  const newWeightDefault = newWeightSlot && newWeightSlot.querySelector('.cf-num') ? newWeightSlot.querySelector('.cf-num').value : '';
  const newTypeSel2 = frameEl.querySelectorAll('select').find(s => s.getAttribute('aria-label') === 'Type');
  newTypeSel2.value = ''; newTypeSel2.fire('change');
  const newNameIn = frameEl.querySelectorAll('input').find(i => i.getAttribute('aria-label') === 'Canonical name');
  newNameIn.value = 'Empty Blade'; newNameIn.fire('input');
  const createBtn = frameEl.querySelectorAll('button').find(b => b.textContent === 'Create entity');
  createBtn.click();
  await new Promise(r => setImmediate(r));
  const newEntityErr = frameEl.querySelector('.err-inline') ? frameEl.querySelector('.err-inline').textContent : '';
  const frameNewCalls = spyCalls.slice();

  // 6. JTMS: disabled justifications, mnemonics, & selective Unjustify
  spyCalls = [];
  const J = Cart.lib.layout.jtms;
  const net = J.build(m);
  const lab = J.label(net);
  const jtmsSimChecks = {
    f1In: lab.in.has('f1'),
    f1SupportId: lab.support.get('f1') ? lab.support.get('f1').id : null,
    f1SupportMnemonic: lab.support.get('f1') ? lab.support.get('f1').mnemonic : null,
    f4In: lab.in.has('f4'),
    disabledFlag: net.nodes.get('f1').links.find(l => l.id === 'j-disabled').disabled,
    disabledMnemonic: net.nodes.get('f1').links.find(l => l.id === 'j-disabled').mnemonic
  };

  Cart.ui.form = () => Promise.resolve({reason: 'bad source citation'});
  const jtmsEl = new FakeEl('div');
  registeredViews.jtms.mount(jtmsEl, {
    cluster: 'lab', model: m, mode: 'general', focus: {obj: m.facts.get('f1'), type: 'fact'},
    isEnabled: () => true, navigate: () => {}, setFocus: () => {}, refresh: () => {}
  });
  await new Promise(r => setImmediate(r));
  const jRows = jtmsEl.querySelectorAll('.jjust-row');
  const disabledRow = jRows.find(r => r.getAttribute('data-just-id') === 'j-disabled');
  const enabledRow = jRows.find(r => r.getAttribute('data-just-id') === 'j-enabled');
  const jtmsDomChecks = {
    rowCount: jRows.length,
    disabledHasClass: !!(disabledRow && disabledRow.classList.contains('is-disabled')),
    disabledBadge: disabledRow && disabledRow.querySelector('.jjust-disabled') ? disabledRow.querySelector('.jjust-disabled').textContent : '',
    disabledMnemonic: disabledRow && disabledRow.querySelector('.jmnemonic') ? disabledRow.querySelector('.jmnemonic').textContent : '',
    disabledHasUnjustifyBtn: !!(disabledRow && disabledRow.querySelector('.jbtn-unjustify')),
    disabledReasonShown: !!(disabledRow && disabledRow.textContent.includes('superseded rule')),
    enabledBadge: enabledRow && enabledRow.querySelector('.jjust-active') ? enabledRow.querySelector('.jjust-active').textContent : '',
    enabledMnemonic: enabledRow && enabledRow.querySelector('.jmnemonic') ? enabledRow.querySelector('.jmnemonic').textContent : '',
    enabledHasUnjustifyBtn: !!(enabledRow && enabledRow.querySelector('.jbtn-unjustify'))
  };
  const unjBtn = enabledRow && enabledRow.querySelector('.jbtn-unjustify');
  if (unjBtn) unjBtn.click();
  await new Promise(r => setImmediate(r));
  const jtmsUnjustifyCalls = spyCalls.slice();

  Cart.ui.form = origForm;
  Cart.cmd.mutate = origMutate;
  Cart.cmd.tell = origTell;
  Cart.cmd.untell = origUntell;
  Cart.cmd.unjustify = origUnjust;

  console.log(JSON.stringify({
    parseChecks,
    endEditsCalls: endEditsCalls.map(c => ({url: c.url, body: c.body})),
    conflictCaught,
    conflictCallUrls: conflictCalls.map(c => c.url),
    conflictQueueRestored,
    conflictToastHas409: conflictToastText.includes('409') && conflictToastText.includes('No changes were committed'),
    unjDirectCall: unjDirectCall ? {url: unjDirectCall.url, body: unjDirectCall.body} : null,
    schemaWidgets: {
      rarityAllowed: rarityInfo.allowedValues,
      rarityDefault: rarityInfo.defaultValue,
      serialUnique: serialInfo.unique,
      serialReadOnly: serialInfo.readOnly,
      weightDatatype: weightInfo.literalDatatype,
      ownerRangeTypes: ownerInfo.rangeTypes,
      enumOptions, enumParsed, boolParsed, intHint, intParsed, decHint, decParsed
    },
    inspectorRich: {
      serialHasUnique: inspSerialText.includes('unique') && inspSerialText.includes('true'),
      serialHasReadOnly: inspSerialText.includes('read only'),
      serialHasDomain: inspSerialText.includes('domain types') && inspSerialText.includes('weapon'),
      rarityHasAllowed: inspRarityText.includes('allowed values') && inspRarityText.includes('legendary'),
      rarityHasDefault: inspRarityText.includes('default value') && inspRarityText.includes('common'),
      rarityHasDatatype: inspRarityText.includes('literal datatype') && inspRarityText.includes('string'),
      ownerHasRange: inspOwnerText.includes('range types') && inspOwnerText.includes('agent')
    },
    inspectorModifyCalls,
    frameChecks: {
      serialReadOnlyBadge,
      serialHasInput,
      frameApplyCalls,
      newRarityDefault,
      newWeightDefault,
      newEntityErr,
      frameNewCalls
    },
    jtmsSimChecks,
    jtmsDomChecks,
    jtmsUnjustifyCalls
  }));
  process.exit(0);
})().catch(e => { console.error(e); process.exit(1); });
