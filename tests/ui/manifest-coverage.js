'use strict';

const {FakeEl, installDom, loadUiFiles} = require('./dom-shim');

const [uiRoot] = process.argv.slice(2);
installDom();

const registeredViews = {};
globalThis.Cart = {
  registerView: spec => { registeredViews[spec.id] = spec; },
  state: {model: null, clusters: []},
  shell: {focusKey: () => null, resolveFocus: () => null, isEnabled: () => true},
  render: {findings: () => new FakeEl('div')}
};

loadUiFiles(uiRoot, ['core/00-dom.js', 'core/10-api.js', 'core/20-store.js', 'core/30-present.js', 'views/gaps/view.js']);

(async () => {
  const G = Cart.gapsView;
  const emptyModel = new Cart.store.Model(
    {cluster: {id: 'empty', version: 1}, records: {entity: [], fact: [], 'source-anchor': []}},
    {layer_kind: 'source-catalog'}
  );
  const emptyManifests = G.manifestCoverage(emptyModel);

  // Multi-manifest model exercising prefix parsing, source_path fallback, (other), pct, and tie-breaking sort
  const anchors = [
    // objects.h: 4 total, 2 cataloged, 1 out-of-scope, 1 uncataloged -> 75%
    {id: 'a1', anchor_key: 'objects.h:DAGGER', kind: 'symbol', locator: 'include/objects.h:10', coverage_status: 'cataloged'},
    {id: 'a2', anchor_key: 'objects.h:LONG_SWORD', kind: 'symbol', locator: 'include/objects.h:12', coverage_status: 'cataloged'},
    {id: 'a3', anchor_key: 'objects.h:DEBUG_OBJ', kind: 'symbol', locator: 'include/objects.h:99', coverage_status: 'out-of-scope'},
    {id: 'a4', anchor_key: 'objects.h:AXE', kind: 'symbol', locator: 'include/objects.h:20', title: 'Battle axe', coverage_status: 'uncataloged'},
    // src: 5 total, 2 cataloged, 0 out-of-scope, 3 uncataloged -> 40%
    {id: 'a5', anchor_key: 'src:eat.c', kind: 'module', locator: 'src/eat.c', coverage_status: 'cataloged'},
    {id: 'a6', anchor_key: 'src:do_wear.c', kind: 'module', locator: 'src/do_wear.c', coverage_status: 'cataloged'},
    {id: 'a7', anchor_key: 'src:monmove.c', kind: 'module', locator: 'src/monmove.c', title: 'Monster movement', coverage_status: 'uncataloged'},
    {id: 'a8', anchor_key: 'src:mhitu.c', kind: 'module', locator: 'src/mhitu.c', title: 'Monster attacks', coverage_status: 'uncataloged'},
    {id: 'a9', anchor_key: 'src:uhitm.c', kind: 'module', locator: 'src/uhitm.c', title: 'Hero attacks', coverage_status: 'uncataloged'},
    // dat: 3 total, 2 cataloged, 1 out-of-scope, 0 uncataloged -> 100%
    {id: 'a10', anchor_key: 'dat:castle.lua', kind: 'level', locator: 'dat/castle.lua', coverage_status: 'cataloged'},
    {id: 'a11', anchor_key: 'dat:medusa.lua', kind: 'level', locator: 'dat/medusa.lua', coverage_status: 'cataloged'},
    {id: 'a12', anchor_key: 'dat:test.lua', kind: 'level', locator: 'dat/test.lua', coverage_status: 'out-of-scope'},
    // monflag.h: 3 total, 3 cataloged, 0 out-of-scope, 0 uncataloged -> 100% (ties dat on uncat=0 & total=3, sorts after dat)
    {id: 'a13', anchor_key: 'monflag.h:M3_COVETOUS', kind: 'flag', locator: 'include/monflag.h:1', coverage_status: 'cataloged'},
    {id: 'a14', anchor_key: 'monflag.h:M3_WANTSAMUL', kind: 'flag', locator: 'include/monflag.h:2', coverage_status: 'cataloged'},
    {id: 'a15', anchor_key: 'monflag.h:M3_INFRAVISIBLE', kind: 'flag', locator: 'include/monflag.h:3', coverage_status: 'cataloged'},
    // Multi-colon key -> takes substring before first ':'
    {id: 'a16', anchor_key: 'objclass.h:material:IRON', kind: 'symbol', locator: 'include/objclass.h:5', coverage_status: 'cataloged'},
    // No colon -> falls back to source_path
    {id: 'a17', anchor_key: 'STANDALONE_CFG', source_path: 'include/config.h', kind: 'symbol', coverage_status: 'cataloged'},
    // No colon & no source_path -> falls back to (other)
    {id: 'a18', anchor_key: 'ORPHAN_SYM', kind: 'symbol', coverage_status: 'uncataloged'}
  ];
  const m = new Cart.store.Model({cluster: {id: 'nh5', version: 1}, records: {entity: [], fact: [], 'source-anchor': anchors}}, {layer_kind: 'source-catalog'});
  Cart.state.model = m;

  const rows = G.manifestCoverage(m);

  // Mount full Gaps & Gate view to verify manifest breakdown renders inside Gaps & Gate
  const viewEl = new FakeEl('div');
  registeredViews.gaps.mount(viewEl, {
    cluster: 'nh5',
    info: {id: 'nh5', layer_kind: 'source-catalog', gate_status: 'draft', version: 1},
    model: m, mode: 'catalog', selection: new Set(),
    api: {tool: () => Promise.resolve({findings: [], counts: {}, gate_status: 'draft', counters: {}, stubs: [], total: 0})},
    store: Cart.store, isEnabled: () => true, onSelection: () => {},
    navigate: () => {}, setFocus: () => {}, select: () => {}, refresh: () => {}
  });
  await new Promise(r => setImmediate(r));
  await new Promise(r => setImmediate(r));

  const badgeText = viewEl.querySelector('.sc-mcount') ? viewEl.querySelector('.sc-mcount').textContent : '';
  const manifestDetails = viewEl.querySelector('.sc-manifests');
  const manifestTable = viewEl.querySelector('.sc-mtable');
  const headerTexts = manifestTable ? manifestTable.querySelector('thead').querySelectorAll('th').map(th => th.textContent) : [];
  const renderedOrder = manifestTable ? manifestTable.querySelector('tbody').querySelectorAll('tr').map(tr => tr.getAttribute('data-manifest')) : [];
  const clickableManifests = viewEl.querySelectorAll('.sc-mbtn').map(b => b.getAttribute('data-manifest'));
  const nonClickableManifests = viewEl.querySelectorAll('.sc-mname').map(s => s.textContent);

  const uncatDetails = viewEl.querySelector('.sc-uncat');
  const getUncatKeys = () => viewEl.querySelectorAll('.sc-uitem').map(li => (li.querySelector('.pres-anchor') ? li.querySelector('.pres-anchor').textContent : li.textContent));
  const getUncatCount = () => (viewEl.querySelector('.sc-ucount') ? viewEl.querySelector('.sc-ucount').textContent : '');
  const initUncatOpen = !!(uncatDetails && uncatDetails.getAttribute('open') !== null);
  const initUncatCount = getUncatCount();
  const initUncatKeys = getUncatKeys();

  // Click 'src' manifest button -> opens uncataloged details and filters to 3 src:* anchors
  const srcBtn = viewEl.querySelectorAll('.sc-mbtn').find(b => b.getAttribute('data-manifest') === 'src');
  srcBtn.click();
  const afterSrcOpen = !!(uncatDetails && uncatDetails.getAttribute('open') !== null);
  const afterSrcCount = getUncatCount();
  const afterSrcKeys = getUncatKeys();
  const afterSrcChip = viewEl.querySelector('.sc-mchip') ? viewEl.querySelector('.sc-mchip').textContent : '';
  const srcBtnActive = srcBtn.classList.contains('is-active') && srcBtn.getAttribute('aria-pressed') === 'true';

  // Switch filter to 'objects.h'
  const objBtn = viewEl.querySelectorAll('.sc-mbtn').find(b => b.getAttribute('data-manifest') === 'objects.h');
  objBtn.click();
  const afterObjCount = getUncatCount();
  const afterObjKeys = getUncatKeys();
  const afterObjChip = viewEl.querySelector('.sc-mchip') ? viewEl.querySelector('.sc-mchip').textContent : '';
  const srcBtnInactiveAfterSwitch = !srcBtn.classList.contains('is-active');
  const objBtnActive = objBtn.classList.contains('is-active');

  // Click active-filter clear chip button
  const clearChipBtn = viewEl.querySelector('.sc-mchip-clear');
  if (clearChipBtn) clearChipBtn.click();
  const afterClearChip = !!viewEl.querySelector('.sc-mchip');
  const afterClearCount = getUncatCount();
  const afterClearKeys = getUncatKeys();

  // Click 'objects.h' twice to verify toggle-off behavior
  objBtn.click();
  objBtn.click();
  const afterToggleKeys = getUncatKeys();
  const afterToggleChip = !!viewEl.querySelector('.sc-mchip');

  // > 8 manifests (10 manifests) ALL 100% -> collapsed <details> with summary 'Manifest breakdown (10 manifests)'
  const tenAllCompleteAnchors = [];
  for (let i = 1; i <= 10; i++) {
    tenAllCompleteAnchors.push({id: 'c' + i, anchor_key: 'm' + String(i).padStart(2, '0') + '.h:SYM', kind: 'symbol', coverage_status: 'cataloged'});
  }
  const m10Complete = new Cart.store.Model({cluster: {id: 'ten100', version: 1}, records: {entity: [], fact: [], 'source-anchor': tenAllCompleteAnchors}}, {layer_kind: 'source-catalog'});
  const sc10Complete = G.renderScorecard(m10Complete, []);
  const det10Complete = sc10Complete.querySelector('.sc-manifests');
  const det10CompleteOpen = !!(det10Complete && det10Complete.getAttribute('open') !== null);
  const det10CompleteSummary = det10Complete && det10Complete.querySelector('summary') ? det10Complete.querySelector('summary').textContent : '';
  const det10CompleteRows = det10Complete ? det10Complete.querySelector('tbody').querySelectorAll('tr').length : 0;

  // > 8 manifests (10 manifests) with 1 incomplete -> OPEN <details> by default, incomplete manifest sorted first
  const tenWithGapAnchors = tenAllCompleteAnchors.slice();
  tenWithGapAnchors[7] = {id: 'c8', anchor_key: 'm08.h:SYM', kind: 'symbol', coverage_status: 'uncataloged'};
  const m10Gap = new Cart.store.Model({cluster: {id: 'tengap', version: 1}, records: {entity: [], fact: [], 'source-anchor': tenWithGapAnchors}}, {layer_kind: 'source-catalog'});
  const sc10Gap = G.renderScorecard(m10Gap, []);
  const det10Gap = sc10Gap.querySelector('.sc-manifests');
  const det10GapOpen = !!(det10Gap && det10Gap.getAttribute('open') !== null);
  const det10GapFirstManifest = det10Gap ? det10Gap.querySelector('tbody').querySelectorAll('tr')[0].getAttribute('data-manifest') : null;

  console.log(JSON.stringify({
    sameExport: Cart.gaps.manifestCoverage === Cart.gapsView.manifestCoverage,
    emptyLen: emptyManifests.length,
    rows,
    badgeText,
    manifestDetailsOpen: !!(manifestDetails && manifestDetails.getAttribute('open') !== null),
    headerTexts,
    renderedOrder,
    clickableManifests,
    nonClickableManifests,
    initUncatOpen,
    initUncatCount,
    initUncatKeys,
    afterSrcOpen,
    afterSrcCount,
    afterSrcKeys,
    afterSrcChip,
    srcBtnActive,
    afterObjCount,
    afterObjKeys,
    afterObjChip,
    srcBtnInactiveAfterSwitch,
    objBtnActive,
    afterClearChip,
    afterClearCount,
    afterClearKeys,
    afterToggleKeys,
    afterToggleChip,
    det10CompleteOpen,
    det10CompleteSummary,
    det10CompleteRows,
    det10GapOpen,
    det10GapFirstManifest
  }));
})().catch(e => { console.error(e); process.exit(1); });
