'use strict';

const {loadUiFiles} = require('./dom-shim');

const [uiRoot] = process.argv.slice(2);
globalThis.window = globalThis;

const calls = [];
let resolveExport = null;
let resolveGaps = null;
let resolveFull = null;

const jsonlBase = [
  JSON.stringify({record: 'cluster', id: 'nh', version: 3, imports: []}),
  JSON.stringify({record: 'entity', qid: 'nh#excalibur', slug: 'excalibur', canonical_name: 'Excalibur', meta_kind: 'concept', type: 'artifact', is_stub: false}),
  JSON.stringify({record: 'fact', id: 'f1', subject: 'nh#excalibur', predicate: 'weight', status: 'active', object: {literal: 40}})
].join('\n');
const jsonlFull = jsonlBase + '\n' + JSON.stringify({record: 'justification', id: 'j1', fact_id: 'f1', support: 'premise', antecedents: []});

globalThis.fetch = function (url) {
  calls.push(url);
  const mkResp = body => ({ok: true, status: 200, text: () => Promise.resolve(body)});
  if (url.includes('list_clusters')) {
    return Promise.resolve(mkResp(JSON.stringify({clusters: [{id: 'nh', layer_kind: 'general', version: 3, imports: []}]})));
  }
  if (url.includes('justifications=false')) {
    return new Promise(res => { resolveExport = () => res(mkResp(jsonlBase)); });
  }
  if (url.includes('justifications=true')) {
    return new Promise(res => { resolveFull = () => res(mkResp(jsonlFull)); });
  }
  if (url.includes('get_gaps')) {
    return new Promise(res => { resolveGaps = () => res(mkResp(JSON.stringify({findings: [{kind: 'sample-gap', severity: 'advisory', subjects: ['nh#excalibur']}]}))); });
  }
  throw new Error('Unexpected fetch: ' + url);
};

loadUiFiles(uiRoot, ['core/00-dom.js', 'core/10-api.js', 'core/20-store.js']);

(async () => {
  const notifications = [];
  Cart.store.subscribe((id, detail) => notifications.push({
    id,
    kind: detail && detail.kind,
    count: detail && detail.model ? detail.model.findings.length : null
  }));
  const exportUrlPlain = Cart.api.exportUrl('nh', 'jsonl');
  const loadP = Cart.store.cluster('nh');
  await new Promise(r => setImmediate(r));
  const gapsCalledBeforeExportResolved = calls.some(u => u.includes('get_gaps'));
  const exportUrlCalled = calls.find(u => u.includes('/export?'));
  resolveExport();
  const model = await loadP;
  const findingsBeforeGaps = model.findings.length;
  const peekedMatches = Cart.store.peek('nh') === model;
  await new Promise(r => setImmediate(r));
  const gapsCalledAfterExportResolved = calls.some(u => u.includes('get_gaps'));
  resolveGaps();
  const waitedFindings = await Cart.store.findings('nh');
  const findingsAfterGaps = model.findings.length;
  const subjectFindings = (model.findingsBySubject.get('nh#excalibur') || []).length;
  const justsBefore = model.justificationsLoaded;
  const justP = Cart.store.loadJustifications('nh');
  await new Promise(r => setImmediate(r));
  const fullUrlCalled = calls.find(u => u.includes('justifications=true'));
  resolveFull();
  await justP;
  console.log(JSON.stringify({
    exportUrlPlain,
    exportUrlCalled,
    fullUrlCalled,
    gapsCalledBeforeExportResolved,
    gapsCalledAfterExportResolved,
    findingsBeforeGaps,
    findingsAfterGaps,
    waitedFindingsLen: waitedFindings.length,
    subjectFindings,
    peekedMatches,
    notifications,
    justsBefore,
    justsAfter: model.justificationsLoaded,
    justCount: (model.justsByFact.get('f1') || []).length
  }));
})().catch(e => { console.error(e); process.exit(1); });
