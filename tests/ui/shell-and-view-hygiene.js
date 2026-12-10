'use strict';

const {FakeEl, installDom, loadUiFiles} = require('./dom-shim');

const [uiRoot] = process.argv.slice(2);

let rafSeq = 0;
const rafCallbacks = new Map();
const cancelledRafs = [];
const {bodyEl} = installDom({
  location: {hash: '#split/jtms/inspector/c1', origin: 'http://localhost'},
  raf: fn => { const id = ++rafSeq; rafCallbacks.set(id, fn); return id; },
  cancelRaf: id => { cancelledRafs.push(id); rafCallbacks.delete(id); }
});

let mockFindings = [];
const mockJsonlLines = [
  JSON.stringify({record: 'cluster', id: 'c1', layer_kind: 'general', gate_status: 'draft', version: 1, imports: []}),
  JSON.stringify({record: 'entity', qid: 'c1#a', slug: 'a', canonical_name: 'Alpha', meta_kind: 'concept', type: 'item', is_stub: false}),
  JSON.stringify({record: 'entity', qid: 'c1#b', slug: 'b', canonical_name: 'Beta', meta_kind: 'concept', type: 'item', is_stub: false}),
  JSON.stringify({record: 'fact', id: 'f1', subject: 'c1#a', predicate: 'rel', status: 'active', object: {entity: 'c1#b'}})
];
let pendingGapsResolve = null;

globalThis.fetch = function (url) {
  const ok = obj => Promise.resolve({ok: true, status: 200, text: () => Promise.resolve(typeof obj === 'string' ? obj : JSON.stringify(obj))});
  if (url.includes('/api/tools/list_clusters')) return ok({clusters: [{id: 'c1', layer_kind: 'general', gate_status: 'draft', version: 1, imports: []}]});
  if (url.includes('/export?format=jsonl')) return ok(mockJsonlLines.join('\n'));
  if (url.includes('/api/tools/get_gaps')) {
    return new Promise(resolve => {
      pendingGapsResolve = () => resolve({ok: true, status: 200, text: () => Promise.resolve(JSON.stringify({findings: mockFindings, counts: {}}))});
    });
  }
  return ok({});
};

loadUiFiles(uiRoot, [
  'core/00-dom.js', 'core/10-api.js', 'core/20-store.js', 'core/30-present.js',
  'core/40-dialogs.js', 'core/42-cmd.js', 'core/45-edit-queue.js', 'core/50-shell.js', 'core/60-palettes.js',
  'lib/forms/schema-slots.js', 'lib/forms/widgets.js',
  'lib/layout/common.js', 'lib/layout/export.js', 'lib/layout/force.js', 'lib/layout/panzoom.js',
  'lib/layout/attrs.js', 'lib/layout/relations.js', 'lib/layout/relprose.js',
  'lib/layout/layered.js', 'lib/layout/jtms-sim.js', 'lib/query/clauses.js',
  'views/cards/view.js', 'views/miller/view.js',
  'views/query/00-engine.js', 'views/query/10-presets.js', 'views/query/20-codec-history.js', 'views/query/view.js',
  'views/clusters/view.js', 'views/compass/view.js', 'views/wiki/view.js'
]);

const tick = () => new Promise(r => setTimeout(r, 15));

(async () => {
  // Register stub jtms & no-refresh test views for shell lifecycle checks
  let jtmsRefreshCount = 0;
  let jtmsLastFindingsLen = -1;
  Cart.registerView({
    id: 'jtms', label: 'JTMS', order: 84, needs: ['jsonl'],
    mount(_el, ctx) {
      jtmsLastFindingsLen = (ctx.model && ctx.model.findings) ? ctx.model.findings.length : 0;
      return {
        refresh(nm) {
          jtmsRefreshCount++;
          jtmsLastFindingsLen = (nm && nm.findings) ? nm.findings.length : 0;
        }
      };
    }
  });
  let noRefUnmounts = 0;
  let noRefMounts = 0;
  Cart.registerView({
    id: 'inspector', label: 'Inspector', order: 60, needs: ['jsonl'],
    mount() {
      noRefMounts++;
      return { unmount() { noRefUnmounts++; } };
    }
  });

  // Start shell on #split/jtms/inspector/c1 (installs document keydown listener & store subscription)
  Cart.shell.start();
  await tick();

  // 1 & 2a. FINDINGS_VIEWS includes jtms, and findings remount calls unmount() for views without refresh
  const mountsBeforeFindings = noRefMounts;
  const unmountsBeforeFindings = noRefUnmounts;
  mockFindings = [{kind: 'single-valued-contradiction', severity: 'blocking', subjects: ['c1#a'], detail: {predicate: 'color', fact_ids: ['f1']}}];
  if (pendingGapsResolve) { pendingGapsResolve(); pendingGapsResolve = null; }
  await tick();
  const jtmsFindingsRefreshed = jtmsRefreshCount >= 1 && jtmsLastFindingsLen === 1;
  const findingsRemountUnmounted = (noRefUnmounts > unmountsBeforeFindings) && (noRefMounts > mountsBeforeFindings);

  // 2b. refreshAll() remount calls unmount() for views without refresh in a split with a refreshable view
  const unmountsBeforeRefreshAll = noRefUnmounts;
  const mountsBeforeRefreshAll = noRefMounts;
  Cart.shell.refresh();
  await new Promise(r => setTimeout(r, 90));
  if (pendingGapsResolve) { pendingGapsResolve(); pendingGapsResolve = null; }
  await tick();
  const refreshAllRemountUnmounted = (noRefUnmounts > unmountsBeforeRefreshAll) && (noRefMounts > mountsBeforeRefreshAll);

  // 3. enabledViews filtering in buildCommands + Export TriG
  localStorage.setItem('cart.views', JSON.stringify({off: ['cards']}));
  const cmdsWithCardsOff = Cart.shell.buildCommands();
  const cardsExcluded = !cmdsWithCardsOff.some(c => c.id === 'view:cards');
  const queryIncluded = cmdsWithCardsOff.some(c => c.id === 'view:query');
  const trigCmd = cmdsWithCardsOff.find(c => c.id === 'export-trig');
  globalThis.__downloadedUrls = [];
  if (trigCmd) trigCmd.run();
  const trigDownloaded = globalThis.__downloadedUrls.includes('/api/clusters/c1/export?format=trig');
  localStorage.removeItem('cart.views');

  // 4. openQuickJump closes Command Palette (no stacked backdrops)
  Cart.shell.openCommandPalette();
  const cpOpenBeforeQj = !!document.querySelector('.cp-backdrop');
  Cart.shell.openQuickJump();
  const cpClosedByQj = !document.querySelector('.cp-backdrop');
  const qjOpenAfterQj = !!document.querySelector('.qj-backdrop');
  Cart.shell.closeQuickJump(false);

  // 5. Command Palette Ctrl-N / Ctrl-P does NOT leak into Query candidate stepper
  const qModel = new Cart.store.Model({
    cluster: {id: 'c1', version: 1, imports: []},
    records: {
      entity: [
        {qid: 'c1#a', slug: 'a', canonical_name: 'Alpha', meta_kind: 'concept', type: 'item', is_stub: false},
        {qid: 'c1#b', slug: 'b', canonical_name: 'Beta', meta_kind: 'concept', type: 'item', is_stub: false},
        {qid: 'c1#c', slug: 'c', canonical_name: 'Gamma', meta_kind: 'concept', type: 'item', is_stub: false}
      ],
      fact: []
    }
  }, {id: 'c1', layer_kind: 'general', version: 1});
  const qEl = document.createElement('div');
  bodyEl.appendChild(qEl);
  let queryFocusCount = 0;
  const qMounted = Cart.shell.views().find(v => v.id === 'query').mount(qEl, {
    view: 'query', cluster: 'c1', info: {id: 'c1', layer_kind: 'general', version: 1},
    model: qModel, mode: 'general', hashQuery: '', selection: new Set(),
    store: Cart.store, api: Cart.api, present: Cart.present, dom: Cart.dom, cmd: Cart.cmd,
    navigate() {}, setFocus() { queryFocusCount++; }, setHashQuery() {}, select() {}, onSelection() {}, isEnabled: () => true
  });
  const cpEl = Cart.shell.openCommandPalette();
  const cpInput = cpEl.querySelector('.cp-input');
  const activeBefore = cpEl.querySelector('.cp-item.active').getAttribute('data-cmd-id');
  const evDown = cpInput.fire('keydown', {key: 'n', ctrlKey: true});
  const activeAfterDown = cpEl.querySelector('.cp-item.active').getAttribute('data-cmd-id');
  const evUp = cpInput.fire('keydown', {key: 'p', ctrlKey: true});
  const activeAfterUp = cpEl.querySelector('.cp-item.active').getAttribute('data-cmd-id');
  const cpCtrlNStopped = evDown._stopped && evUp._stopped;
  const cpCtrlNChangedItem = activeAfterDown !== activeBefore && activeAfterUp === activeBefore;
  const queryUnaffectedByCp = queryFocusCount === 0;
  Cart.shell.closeCommandPalette(false);
  qMounted.unmount();

  // 6. Miller '/' shortcut focuses Miller filter without opening Quick-Jump
  const mEl = document.createElement('div');
  bodyEl.appendChild(mEl);
  const mMounted = Cart.shell.views().find(v => v.id === 'miller').mount(mEl, {
    view: 'miller', cluster: 'c1', info: {id: 'c1', layer_kind: 'general', version: 1},
    model: qModel, mode: 'general', hashQuery: '', selection: new Set(),
    store: {clusters: () => Promise.resolve([{id: 'c1', layer_kind: 'general', version: 1}])},
    api: Cart.api, present: Cart.present, dom: Cart.dom, cmd: Cart.cmd,
    navigate() {}, setFocus() {}, setHashQuery() {}, select() {}, onSelection() {}, isEnabled: () => true
  });
  const mColBody = mEl.querySelector('.mcol-body');
  const mFilter = mEl.querySelector('input[type="search"]');
  mColBody.focus();
  const slashEv = mColBody.fire('keydown', {key: '/'});
  const millerSlashStopped = slashEv._stopped;
  const millerFilterFocused = document.activeElement === mFilter;
  const qjNotOpenedByMiller = !document.querySelector('.qj-backdrop');
  mMounted.unmount();

  // 7. Cards deduped incoming count (no negative '-N more') + quickAssertBar accept cleanup
  const cardFacts = [];
  for (let i = 1; i <= 4; i++) cardFacts.push({id: 'f1-' + i, subject: 'c1#src1', predicate: 'p' + i, status: 'active', object: {entity: 'c1#target'}});
  for (let i = 1; i <= 3; i++) cardFacts.push({id: 'f2-' + i, subject: 'c1#src2', predicate: 'q' + i, status: 'active', object: {entity: 'c1#target'}});
  const cardEntities = [
    {qid: 'c1#target', slug: 'target', canonical_name: 'TargetTwo', meta_kind: 'concept', type: 'item', is_stub: false},
    {qid: 'c1#src1', slug: 'src1', canonical_name: 'Src1', meta_kind: 'concept', type: 'item', is_stub: false},
    {qid: 'c1#src2', slug: 'src2', canonical_name: 'Src2', meta_kind: 'concept', type: 'item', is_stub: false},
    {qid: 'c1#many', slug: 'many', canonical_name: 'TargetMany', meta_kind: 'concept', type: 'item', is_stub: false}
  ];
  for (let i = 1; i <= 8; i++) {
    cardEntities.push({qid: 'c1#m' + i, slug: 'm' + i, canonical_name: 'M' + i, meta_kind: 'concept', type: 'item', is_stub: false});
    cardFacts.push({id: 'fm-' + i, subject: 'c1#m' + i, predicate: 'refs', status: 'active', object: {entity: 'c1#many'}});
  }
  const cModel = new Cart.store.Model({cluster: {id: 'c1', version: 1, imports: []}, records: {entity: cardEntities, fact: cardFacts}}, {id: 'c1', layer_kind: 'general', version: 1});
  const cEl = document.createElement('div');
  bodyEl.appendChild(cEl);
  const cMounted = Cart.shell.views().find(v => v.id === 'cards').mount(cEl, {
    view: 'cards', cluster: 'c1', info: {id: 'c1', layer_kind: 'general', version: 1},
    model: cModel, mode: 'general', hashQuery: '', selection: new Set(),
    store: Cart.store, api: Cart.api, present: Cart.present, dom: Cart.dom, cmd: Cart.cmd,
    navigate() {}, setFocus() {}, setHashQuery() {}, select() {}, onSelection() {}, isEnabled: () => true
  });
  const targetCard = cEl.querySelector('.ecard[data-qid="c1#target"]');
  const manyCard = cEl.querySelector('.ecard[data-qid="c1#many"]');
  const targetLinksText = targetCard ? (targetCard.querySelector('.links') || {}).textContent || '' : '';
  const manyLinksText = manyCard ? (manyCard.querySelector('.links') || {}).textContent || '' : '';
  const pickBtn = targetCard.querySelectorAll('.qa button').find(b => b.textContent === 'pick');
  pickBtn.click();
  const acceptActiveAfterPick = !!Cart.context.top();
  cMounted.refresh(cModel);
  const acceptClearedOnRefresh = !Cart.context.top();
  const pickBtn2 = cEl.querySelector('.ecard[data-qid="c1#target"]').querySelectorAll('.qa button').find(b => b.textContent === 'pick');
  pickBtn2.click();
  const acceptActiveBeforeUnmount = !!Cart.context.top();
  cMounted.unmount();
  const acceptClearedOnUnmount = !Cart.context.top();

  // 8. Clusters view: async unmount guard + TriG/JSONL/Statice/Joshua export links
  const clEl = document.createElement('div');
  let resolveClustersDeferred;
  const clMounted1 = Cart.shell.views().find(v => v.id === 'clusters').mount(clEl, {
    view: 'clusters', cluster: 'c1', info: null, model: null, mode: 'general', selection: new Set(),
    store: {clusters: () => new Promise(r => { resolveClustersDeferred = r; })},
    api: Cart.api, present: Cart.present, dom: Cart.dom, cmd: Cart.cmd,
    navigate() {}, setFocus() {}, select() {}, onSelection() {}, isEnabled: () => true
  });
  clMounted1.unmount();
  resolveClustersDeferred([{id: 'stale', layer_kind: 'general', gate_status: 'draft', version: 1, imports: []}]);
  await tick();
  const clustersIgnoredAfterUnmount = !clEl.textContent.includes('stale');

  const clEl2 = document.createElement('div');
  const clMounted2 = Cart.shell.views().find(v => v.id === 'clusters').mount(clEl2, {
    view: 'clusters', cluster: 'c1', info: null, model: null, mode: 'general', selection: new Set(),
    store: {clusters: () => Promise.resolve([{id: 'c1', layer_kind: 'general', gate_status: 'draft', version: 1, imports: []}])},
    api: Cart.api, present: Cart.present, dom: Cart.dom, cmd: Cart.cmd,
    navigate() {}, setFocus() {}, select() {}, onSelection() {}, isEnabled: () => true
  });
  await tick();
  const clusterExportHrefs = clEl2.querySelectorAll('a').map(a => a.getAttribute('href'));
  clMounted2.unmount();

  // 9. Compass datalist refresh + RAF cancellation on unmount
  const cmpEl = document.createElement('div');
  bodyEl.appendChild(cmpEl);
  const cmpModel1 = new Cart.store.Model({
    cluster: {id: 'c1', version: 1, imports: []},
    records: {entity: [{qid: 'c1#a', slug: 'a', canonical_name: 'Alpha', meta_kind: 'concept', type: 'item', is_stub: false}], fact: []}
  }, {id: 'c1', layer_kind: 'general', version: 1});
  const cmpModel2 = new Cart.store.Model({
    cluster: {id: 'c1', version: 2, imports: []},
    records: {entity: [
      {qid: 'c1#a', slug: 'a', canonical_name: 'Alpha', meta_kind: 'concept', type: 'item', is_stub: false},
      {qid: 'c1#z', slug: 'z', canonical_name: 'Zeta', meta_kind: 'concept', type: 'item', is_stub: false}
    ], fact: []}
  }, {id: 'c1', layer_kind: 'general', version: 2});
  const cancelledBeforeCompass = cancelledRafs.length;
  const cmpMounted = Cart.shell.views().find(v => v.id === 'compass').mount(cmpEl, {
    view: 'compass', cluster: 'c1', info: {id: 'c1', layer_kind: 'general', version: 1},
    model: cmpModel1, mode: 'general', hashQuery: '', selection: new Set(),
    store: Cart.store, api: Cart.api, present: Cart.present, dom: Cart.dom, cmd: Cart.cmd,
    navigate() {}, setFocus() {}, setHashQuery() {}, select() {}, onSelection() {}, isEnabled: () => true
  });
  const dlOptsBefore = cmpEl.querySelectorAll('datalist')[0].querySelectorAll('option').map(o => o.value);
  cmpMounted.refresh(cmpModel2);
  const dlOptsAfter = cmpEl.querySelectorAll('datalist')[0].querySelectorAll('option').map(o => o.value);
  cmpMounted.unmount();
  const compassCancelledRaf = cancelledRafs.length > cancelledBeforeCompass;

  // 10. Wiki unmount cancels deferred focus timer
  const wEl = document.createElement('div');
  bodyEl.appendChild(wEl);
  let wikiJumpedAfterUnmount = false;
  const origScroll = FakeEl.prototype.scrollIntoView;
  FakeEl.prototype.scrollIntoView = function () { wikiJumpedAfterUnmount = true; };
  const wMounted = Cart.shell.views().find(v => v.id === 'wiki').mount(wEl, {
    view: 'wiki', cluster: 'c1', info: {id: 'c1', layer_kind: 'general', version: 1},
    model: cmpModel1, mode: 'general', focus: {obj: 'c1#a', type: 'entity'}, hashQuery: '', selection: new Set(),
    store: Cart.store, api: Cart.api, present: Cart.present, dom: Cart.dom, cmd: Cart.cmd,
    navigate() {}, setFocus() {}, setHashQuery() {}, select() {}, onSelection() {}, isEnabled: () => true
  });
  wMounted.unmount();
  await tick();
  FakeEl.prototype.scrollIntoView = origScroll;
  const wikiFocusTimerCancelled = !wikiJumpedAfterUnmount;

  console.log(JSON.stringify({
    jtmsFindingsRefreshed,
    findingsRemountUnmounted,
    refreshAllRemountUnmounted,
    cardsExcluded,
    queryIncluded,
    trigDownloaded,
    cpOpenBeforeQj,
    cpClosedByQj,
    qjOpenAfterQj,
    cpCtrlNStopped,
    cpCtrlNChangedItem,
    queryUnaffectedByCp,
    millerSlashStopped,
    millerFilterFocused,
    qjNotOpenedByMiller,
    targetLinksNoNegativeMore: !targetLinksText.includes('more') && !targetLinksText.includes('-'),
    manyLinksExactMore: manyLinksText.includes('2 more'),
    acceptActiveAfterPick,
    acceptClearedOnRefresh,
    acceptActiveBeforeUnmount,
    acceptClearedOnUnmount,
    clustersIgnoredAfterUnmount,
    clusterExportHrefs,
    dlOptsBefore,
    dlOptsAfter,
    compassCancelledRaf,
    wikiFocusTimerCancelled
  }));
  process.exit(0);
})().catch(e => { console.error(e); process.exit(1); });
