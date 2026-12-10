'use strict';

const fs = require('fs');
const {loadUiFiles} = require('./dom-shim');

const [uiRoot, dataPath] = process.argv.slice(2);
globalThis.window = globalThis;
loadUiFiles(uiRoot, ['core/00-dom.js', 'core/10-api.js', 'core/20-store.js']);

const data = JSON.parse(fs.readFileSync(dataPath, 'utf8'));
const out = {checked: 0, nonEmpty: 0, mismatches: []};
for (const c of data.clusters) {
  const snap = Cart.api.parseJsonl(c.jsonl);
  const m = new Cart.store.Model(snap, snap.cluster);
  const want = {};
  const slot = q => (want[q] = want[q] || {pillar: [], schema: []});
  for (const f of c.findings) {
    if (f.kind === 'four-pillar-gap') slot(f.subjects[0]).pillar = f.detail.facets.slice().sort();
    if (f.kind === 'missing-expected-facet') slot(f.subjects[0]).schema = f.detail.predicates.slice().sort();
  }
  m.entities.forEach((e, qid) => {
    const got = m.missingFacets(qid);
    got.pillar.sort();
    got.schema.sort();
    const w = want[qid] || {pillar: [], schema: []};
    out.checked++;
    if (w.pillar.length || w.schema.length) out.nonEmpty++;
    if (JSON.stringify(got) !== JSON.stringify(w)) out.mismatches.push({qid, got, want: w});
  });
}
console.log(JSON.stringify(out));
