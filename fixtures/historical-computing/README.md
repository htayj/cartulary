# historical-computing fixtures

Wire-format records for the pilot cluster `historical-computing` (general layer). Each JSONL
line carries a `"record"` discriminator and decodes strictly with `json->record`
(`validate.lisp` checks every file that way).

| File | Content |
|---|---|
| `schema.json` | Cluster record, 14 schema cards (hardware to computer to minicomputer, mainframe, microcomputer, lisp-machine; cpu; bus-standard; software to operating-system; programming-language; organization; engineer; standard) and 22 predicate definitions |
| `entities-300.jsonl`, `facts-300.jsonl` | 321 entities (8 stubs) and 1,079 facts |
| `expected-findings.json` | What the baseline rules must report on the 300 set: 12 missing expected facets, 8 frontier stubs, 3 single-valued contradictions |
| `entities-1000.jsonl`, `facts-1000.jsonl`, `expected-findings-1000.json` | Scaled set: 1,000 entities (20 stubs), 4,206 facts |

Regenerate with `python3 build-300.py` then `python3 scale-to-1000.py`; both are deterministic and
byte-identical across runs. Edit `data300.py` to change the base data. The base data is curated
for fixture use and is not a citable reference: dates are the commonly cited introduction years,
and software entries whose summary starts with "c." are approximate. The 679 scaled entities are
synthetic.
