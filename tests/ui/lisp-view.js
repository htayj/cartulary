'use strict';

const fs = require('fs');
const path = require('path');
const {installDom, loadUiFiles} = require('./dom-shim');

const [uiRoot] = process.argv.slice(2);

let copiedText = null;
const {bodyEl} = installDom({
  location: {hash: '#lisp/nh', origin: 'http://localhost:7070'}
});
Object.defineProperty(globalThis, 'navigator', {
  configurable: true,
  value: {
    clipboard: {
      writeText: async t => { copiedText = t; }
    }
  }
});

const fetchLog = [];
const deferredQueue = [];
let mockResponses = {};

globalThis.fetch = function (url) {
  fetchLog.push(url);
  if (mockResponses[url] === '__DEFER__') {
    return new Promise(resolve => {
      deferredQueue.push({
        url,
        resolve: text => resolve({ok: true, status: 200, text: () => Promise.resolve(text)})
      });
    });
  }
  const body = Object.prototype.hasOwnProperty.call(mockResponses, url)
    ? mockResponses[url]
    : '(make-cluster-snapshot :cluster nil)';
  return Promise.resolve({
    ok: true,
    status: 200,
    text: () => Promise.resolve(body)
  });
};

loadUiFiles(uiRoot, [
  'core/00-dom.js', 'core/10-api.js', 'core/20-store.js', 'core/30-present.js',
  'core/40-dialogs.js', 'core/42-cmd.js', 'core/45-edit-queue.js', 'core/50-shell.js', 'core/60-palettes.js',
  'views/clusters/view.js', 'views/lisp/view.js'
]);

const tick = () => new Promise(r => setTimeout(r, 15));

(async () => {
  const LV = Cart.lispView;

  // 1. highlightLisp tokenization + XSS + lossless textContent + no innerHTML
  const sampleLisp = [
    ';; Header comment with <img src=x onerror=alert(1)>',
    '(in-package #:cartulary)',
    '#| nested #| block |# comment |#',
    '(make-cluster-snapshot',
    '  :cluster (make-instance \'cluster :id "nh" :version 42 :ratio 1/2 :weight -3.14d0 :hex #xFF :active t :parent nil)',
    '  :meta (lisp-hash-table :test #\'equal :entries (list (quote (:list :t "escaped \\"quote\\" <img src=x>" #\\Space)))))'
  ].join('\n');

  const hlNode = LV.highlightLisp(sampleLisp);
  const tokTexts = cls => hlNode.querySelectorAll('.' + cls).map(el => el.textContent);
  const viewJsSrc = fs.readFileSync(path.join(uiRoot, 'views/lisp/view.js'), 'utf8');

  const hlChecks = {
    losslessText: hlNode.textContent === sampleLisp,
    noImgElements: hlNode.querySelectorAll('img').length === 0,
    noInnerHtmlInSource: !viewJsSrc.includes('innerHTML'),
    comments: tokTexts('lisp-tok-comment'),
    strings: tokTexts('lisp-tok-str'),
    keywords: tokTexts('lisp-tok-kw'),
    forms: tokTexts('lisp-tok-form'),
    booleans: tokTexts('lisp-tok-bool'),
    numbers: tokTexts('lisp-tok-num'),
    parenCount: tokTexts('lisp-tok-paren').length,
    quotes: tokTexts('lisp-tok-quote'),
    uninternedNotKw: !tokTexts('lisp-tok-kw').some(k => k.includes('cartulary')),
    kwListNotForm: !tokTexts('lisp-tok-form').includes(':list'),
    kwTNotBool: !tokTexts('lisp-tok-bool').includes(':t')
  };

  // 2. buildLispExportUrl for all 4 scopes + active/justifications flags
  const urlChecks = {
    entity: LV.buildLispExportUrl('nh', {scope: 'entity', qid: 'nh#rust-monster', activeOnly: true, justifications: false}),
    neighborhood: LV.buildLispExportUrl('nh', {scope: 'neighborhood', qid: 'nh#rust-monster', activeOnly: true, justifications: false}),
    schema: LV.buildLispExportUrl('nh', {scope: 'schema', activeOnly: true, justifications: false}),
    fullAllJust: LV.buildLispExportUrl('nh', {scope: 'full', activeOnly: false, justifications: true}),
    autoJust: LV.buildLispExportUrl('nh', {scope: 'full', activeOnly: true, justifications: 'auto'})
  };

  // 3. slicePreview truncation + exact boundary + empty
  const lines1500 = Array.from({length: 1500}, (_, i) => `(item-${i + 1})`).join('\n');
  const lines2200 = Array.from({length: 2200}, (_, i) => `(item-${i + 1})`).join('\n');
  const spEmpty = LV.slicePreview('');
  const spExact = LV.slicePreview(lines1500, 1500);
  const spBig = LV.slicePreview(lines2200, 1500);

  const sliceChecks = {
    emptyTruncated: spEmpty.truncated,
    emptyTotal: spEmpty.totalLines,
    exactTruncated: spExact.truncated,
    exactTotal: spExact.totalLines,
    bigTruncated: spBig.truncated,
    bigShown: spBig.shownLines,
    bigTotal: spBig.totalLines,
    bigLinesActual: spBig.text.trimEnd().split('\n').length
  };

  // 4. Mounted Lisp view: default non-stub selection, controls, large-output guard + expand + full Copy, focus sync, async race/unmount
  const model = new Cart.store.Model({
    cluster: {id: 'nh', version: 3, imports: []},
    records: {
      entity: [
        {qid: 'nh#00-stub', slug: '00-stub', canonical_name: '00 Stub', meta_kind: 'concept', type: 'monster', is_stub: true},
        {qid: 'nh#alpha', slug: 'alpha', canonical_name: 'Alpha', meta_kind: 'concept', type: 'monster', is_stub: false},
        {qid: 'nh#beta', slug: 'beta', canonical_name: 'Beta', meta_kind: 'concept', type: 'monster', is_stub: false}
      ],
      fact: [
        {id: 'f1', subject: 'nh#alpha', predicate: 'eats', status: 'active', object: {entity: 'nh#beta'}}
      ]
    }
  }, {id: 'nh', layer_kind: 'general', version: 3});

  const alphaUrl = LV.buildLispExportUrl('nh', {scope: 'entity', qid: 'nh#alpha', activeOnly: true, justifications: false});
  const betaUrl = LV.buildLispExportUrl('nh', {scope: 'entity', qid: 'nh#beta', activeOnly: true, justifications: false});
  const nbBetaUrl = LV.buildLispExportUrl('nh', {scope: 'neighborhood', qid: 'nh#beta', activeOnly: true, justifications: false});
  const schemaUrl = LV.buildLispExportUrl('nh', {scope: 'schema', activeOnly: true, justifications: false});
  const fullAllJustUrl = LV.buildLispExportUrl('nh', {scope: 'full', activeOnly: false, justifications: true});

  mockResponses = {
    [alphaUrl]: ';; alpha\n(make-cluster-snapshot :entities (list (make-instance \'entity :qid "nh#alpha")))',
    [betaUrl]: ';; beta\n(make-cluster-snapshot :entities (list (make-instance \'entity :qid "nh#beta")))',
    [nbBetaUrl]: ';; beta 1-hop\n(make-cluster-snapshot :entities (list "nh#beta" "nh#alpha"))',
    [schemaUrl]: ';; schema\n(make-cluster-snapshot :schema-cards (list))',
    [fullAllJustUrl]: lines2200
  };

  const host = document.createElement('div');
  host.setAttribute('data-view', 'lisp');
  bodyEl.appendChild(host);
  const focusOutLog = [];
  const lispViewDef = Cart.shell.views().find(v => v.id === 'lisp');
  const mounted = lispViewDef.mount(host, {
    view: 'lisp', cluster: 'nh', info: {id: 'nh', layer_kind: 'general', version: 3},
    model, mode: 'general', focus: null, selection: new Set(),
    store: Cart.store, api: Cart.api, present: Cart.present, dom: Cart.dom, cmd: Cart.cmd,
    navigate() {}, setFocus(obj, type) { focusOutLog.push({obj, type}); },
    setHashQuery() {}, select() {}, onSelection() {}, isEnabled: () => true
  });
  await tick();

  const initialScope = host.querySelector('.lisp-scope').value;
  const initialEntity = host.querySelector('.lisp-entity-input').value;
  const initialPreHasAlpha = host.querySelector('.lisp-pre').textContent.includes('nh#alpha');
  const initialDlHref = host.querySelector('.lisp-download').getAttribute('href');

  // Incoming focus sync (simulates clicking entity in Inspector/Query/Graph/Compass/Miller in #split mode)
  mounted.focus('nh#beta', 'entity');
  await tick();
  const afterFocusEntity = host.querySelector('.lisp-entity-input').value;
  const afterFocusHasBeta = host.querySelector('.lisp-pre').textContent.includes('nh#beta');

  // Switch scope to neighborhood, schema, full + toggle checkboxes -> triggers 2200-line large-output guard
  const scopeSel = host.querySelector('.lisp-scope');
  scopeSel.value = 'neighborhood';
  scopeSel.fire('change');
  await tick();
  const afterNbHas1Hop = host.querySelector('.lisp-pre').textContent.includes('beta 1-hop');

  scopeSel.value = 'schema';
  scopeSel.fire('change');
  await tick();
  const afterSchemaHasCards = host.querySelector('.lisp-pre').textContent.includes(':schema-cards');

  const activeCb = host.querySelector('.lisp-active-cb');
  const justCb = host.querySelector('.lisp-just-cb');
  activeCb.checked = false;
  activeCb.fire('change');
  justCb.checked = true;
  justCb.fire('change');
  scopeSel.value = 'full';
  scopeSel.fire('change');
  await tick();

  const guardBannerText = host.querySelector('.lisp-guard').textContent;
  const guardVisible = !host.querySelector('.lisp-guard').hidden;
  const truncatedPreLines = host.querySelector('.lisp-pre').textContent.trimEnd().split('\n').length;
  const statsPreviewText = host.querySelector('.lisp-stats').textContent;
  const fullDlHref = host.querySelector('.lisp-download').getAttribute('href');

  // Copy Lisp must copy FULL 2200 lines even while preview shows 1500
  copiedText = null;
  host.querySelector('.lisp-copy').click();
  await tick();
  const copiedLineCount = copiedText ? copiedText.trimEnd().split('\n').length : 0;

  // Click "Show all 2,200 lines" button -> expands full output
  host.querySelector('.lisp-show-all').click();
  const expandedPreLines = host.querySelector('.lisp-pre').textContent.trimEnd().split('\n').length;

  // Reset activeOnly=true, justifications=false and test entity picker input resolving slug 'alpha'
  activeCb.checked = true;
  activeCb.fire('change');
  justCb.checked = false;
  justCb.fire('change');
  const entInput = host.querySelector('.lisp-entity-input');
  entInput.value = 'alpha';
  entInput.fire('keydown', {key: 'Enter'});
  await tick();
  const afterPickerScope = host.querySelector('.lisp-scope').value;
  const afterPickerEntity = host.querySelector('.lisp-entity-input').value;
  const afterPickerHasAlpha = host.querySelector('.lisp-pre').textContent.includes('nh#alpha');

  // Async sequence race guard + unmount guard
  mockResponses[betaUrl] = '__DEFER__';
  mockResponses[alphaUrl] = '__DEFER__';
  mounted.focus('nh#beta', 'entity'); // req 1 (slow)
  mounted.focus('nh#alpha', 'entity'); // req 2 (newer)
  const slowReq = deferredQueue.shift();
  const fastReq = deferredQueue.shift();
  fastReq.resolve(';; fresh-alpha\n(list :ok t)');
  await tick();
  slowReq.resolve(';; stale-beta\n(list :stale t)');
  await tick();
  const raceKeptFresh = host.querySelector('.lisp-pre').textContent.includes('fresh-alpha') &&
    !host.querySelector('.lisp-pre').textContent.includes('stale-beta');

  // Unmount guard
  mounted.focus('nh#beta', 'entity');
  const afterUnmountReq = deferredQueue.shift();
  mounted.unmount();
  afterUnmountReq.resolve(';; after-unmount\n(list :bad t)');
  await tick();
  const unmountIgnoredStale = !host.textContent.includes('after-unmount') && !host.querySelector('.lisp-pre');

  // 5. Clusters view, cluster context menu, entity 'View Lisp' translator, and Command Palette Lisp hooks
  const clEl = document.createElement('div');
  const clMounted = Cart.shell.views().find(v => v.id === 'clusters').mount(clEl, {
    view: 'clusters', cluster: 'nh', info: null, model: null, mode: 'general', selection: new Set(),
    store: {clusters: () => Promise.resolve([{id: 'nh', layer_kind: 'general', gate_status: 'draft', version: 3, imports: []}])},
    api: Cart.api, present: Cart.present, dom: Cart.dom, cmd: Cart.cmd,
    navigate() {}, setFocus() {}, select() {}, onSelection() {}, isEnabled: () => true
  });
  await tick();
  const clustersLinks = clEl.querySelectorAll('a').map(a => ({text: a.textContent, href: a.getAttribute('href')}));
  clMounted.unmount();

  // Start shell translators via coreTranslators (by calling shell.start with stubbed fetch)
  mockResponses = {};
  Cart.state.clusterId = 'nh';
  Cart.state.model = model;
  Cart.state.view = 'lisp';
  Cart.shell.start();
  await tick();
  Cart.state.clusterId = 'nh';
  Cart.state.model = model;
  Cart.state.view = 'lisp';

  const clusterTranslators = Cart.presentation.applicable({obj: 'nh', type: 'cluster', opts: {}}, null, {view: 'clusters'});
  const exportLispTr = clusterTranslators.find(t => t.name === 'Export Lisp');
  globalThis.__downloadedUrls = [];
  if (exportLispTr) exportLispTr.run('nh', {view: 'clusters'});
  const clusterMenuDownloadedLisp = globalThis.__downloadedUrls.includes('/api/clusters/nh/export?format=lisp');

  const entityTranslators = Cart.presentation.applicable({obj: 'nh#alpha', type: 'entity', opts: {}}, 'menu', {view: 'inspector'});
  const viewLispTr = entityTranslators.find(t => t.name === 'View Lisp');
  const hashBeforeViewLisp = globalThis.location.hash;
  if (viewLispTr) viewLispTr.run('nh#alpha', {view: 'inspector'});
  const hashAfterViewLisp = globalThis.location.hash;

  const cmds = Cart.shell.buildCommands();
  const exportLispCmd = cmds.find(c => c.id === 'export-lisp');
  const switchLispCmd = cmds.find(c => c.id === 'view:lisp');
  globalThis.__downloadedUrls = [];
  if (exportLispCmd) exportLispCmd.run();
  const paletteDownloadedLisp = globalThis.__downloadedUrls.includes('/api/clusters/nh/export?format=lisp');

  Cart.state.view = 'lisp';
  const jumpTargetFromLisp = Cart.shell.jumpTargetView(false);

  console.log(JSON.stringify({
    viewMeta: {
      id: lispViewDef.id,
      label: lispViewDef.label,
      order: lispViewDef.order,
      needs: lispViewDef.needs
    },
    hlChecks,
    urlChecks,
    sliceChecks,
    mountedChecks: {
      initialScope,
      initialEntity,
      initialPreHasAlpha,
      initialDlHref,
      afterFocusEntity,
      afterFocusHasBeta,
      afterNbHas1Hop,
      afterSchemaHasCards,
      guardVisible,
      guardBannerText,
      truncatedPreLines,
      statsPreviewText,
      fullDlHref,
      copiedLineCount,
      expandedPreLines,
      afterPickerScope,
      afterPickerEntity,
      afterPickerHasAlpha,
      focusOutLog,
      raceKeptFresh,
      unmountIgnoredStale
    },
    hooks: {
      clustersHasLispLink: clustersLinks.some(l => l.text === 'Lisp' && l.href === '/api/clusters/nh/export?format=lisp'),
      hasClusterExportLisp: !!exportLispTr,
      clusterMenuDownloadedLisp,
      hasEntityViewLisp: !!viewLispTr,
      hashBeforeViewLisp,
      hashAfterViewLisp,
      hasPaletteExportLisp: !!(exportLispCmd && exportLispCmd.name === 'Export Lisp'),
      hasPaletteSwitchLisp: !!(switchLispCmd && switchLispCmd.name === 'Switch View: Lisp'),
      paletteDownloadedLisp,
      jumpTargetFromLisp
    }
  }));
  process.exit(0);
})().catch(e => { console.error(e); process.exit(1); });
