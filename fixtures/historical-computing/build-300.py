#!/usr/bin/env python3
"""Deterministically build schema.json, entities-300.jsonl, facts-300.jsonl and expected-findings.json."""
import os
import sys
from collections import defaultdict

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)

import data300 as D  # noqa: E402
from fxlib import (CLUSTER, SLUG_RE, UUID7_RE, IdSource, entity_object, literal_object,  # noqa: E402
                   qid, write_json, write_jsonl)

ENTITY_PREDICATES = {
    "manufacturer": ("single", "manufactures", "Company that built the product."),
    "designed-by": ("multi", "designer-of", "Person or organization that designed it."),
    "developed-by": ("multi", "developer-of", "Person or organization that developed it."),
    "cpu": ("multi", "cpu-of", "Processor the machine is built around."),
    "successor-of": ("single", "predecessor-of", "The product this one directly succeeds."),
    "written-in": ("multi", "implementation-language-of", "Language the system is implemented in."),
    "runs-on": ("multi", "hosts", "Hardware the software runs on."),
    "runs-os": ("multi", "os-of", "Operating system the machine runs."),
    "uses-bus": ("multi", "bus-of", "Bus standard the machine uses."),
    "conforms-to": ("multi", "conformed-to-by", "Standard the product conforms to."),
    "employed-by": ("multi", "employs", "Employer of the person."),
    "published-by": ("single", "publishes", "Body that publishes the standard."),
    "influenced-by": ("multi", "influenced", "Earlier work that shaped this one."),
    "dialect-of": ("single", "has-dialect", "Language or system this one is a dialect of."),
    "part-of": ("single", "has-part", "Larger system or family containing this one."),
}
LITERAL_PREDICATES = {
    "introduced-year": ("single", "Year of first announcement or shipment."),
    "word-size-bits": ("single", "Native word size in bits."),
    "birth-year": ("single", "Year of birth."),
    "death-year": ("single", "Year of death."),
    "founded-year": ("single", "Year the organization was founded."),
    "headquarters": ("single", "Headquarters location."),
    "standard-id": ("single", "Formal designation of the standard."),
}
SINGLE = {p for p, v in ENTITY_PREDICATES.items() if v[0] == "single"} | \
         {p for p, v in LITERAL_PREDICATES.items() if v[0] == "single"}

TYPES = [
    ("hardware", None, ["introduced-year", "manufacturer"]),
    ("computer", "hardware", []),
    ("minicomputer", "computer", ["word-size-bits"]),
    ("mainframe", "computer", ["word-size-bits"]),
    ("microcomputer", "computer", ["cpu"]),
    ("lisp-machine", "computer", ["runs-os"]),
    ("cpu", "hardware", ["word-size-bits"]),
    ("bus-standard", None, ["introduced-year", "designed-by"]),
    ("software", None, ["introduced-year", "developed-by"]),
    ("operating-system", "software", ["written-in"]),
    ("programming-language", None, ["introduced-year", "designed-by"]),
    ("organization", None, ["founded-year", "headquarters"]),
    ("engineer", None, ["birth-year"]),
    ("standard", None, ["introduced-year", "standard-id", "published-by"]),
]


def expected_closure(type_slug):
    parents = {t: p for t, p, _ in TYPES}
    own = {t: e for t, _, e in TYPES}
    out = []
    while type_slug:
        out = own[type_slug] + out
        type_slug = parents[type_slug]
    return out


def as_list(value):
    if value is None:
        return []
    return value if isinstance(value, list) else [value]


def build():
    ids = IdSource("hc300")
    entities, facts, types = [], [], {}
    created_at = ids.timestamp()

    def add_entity(slug, name, type_slug, aliases, summary, stub=False):
        if slug in D.PRUNE:
            return
        assert SLUG_RE.match(slug), slug
        assert slug not in types, f"duplicate entity {slug}"
        types[slug] = type_slug
        entities.append({
            "record": "entity", "qid": qid(slug), "cluster": CLUSTER, "slug": slug,
            "canonical_name": name, "aliases": list(aliases), "summary": summary,
            "type": type_slug, "meta_kind": "concept", "is_stub": stub,
            "created_by": "fixture-seed", "created_at": created_at,
        })

    def add_fact(slug, predicate, obj):
        facts.append({
            "record": "fact", "id": ids.next(), "cluster": CLUSTER, "subject": qid(slug),
            "predicate": predicate, "object": obj, "status": "active",
            "asserted_by": "fixture-seed", "source_ref": "fixtures/historical-computing/build-300.py",
            "anchor_ids": [], "confidence": 1, "created_at": created_at,
            "retracted_at": None, "retraction_cause": None,
        })

    def lit(slug, predicate, value):
        if value is not None and slug not in D.PRUNE:
            add_fact(slug, predicate, literal_object(value))

    def rel(slug, predicate, targets):
        for target in as_list(targets):
            if slug in D.PRUNE or target in D.PRUNE:
                continue
            add_fact(slug, predicate, entity_object(target))

    for slug, name, founded, hq, aliases, summary in D.ORGS + D.EXTRA_ORGS:
        add_entity(slug, name, "organization", aliases, summary)
        lit(slug, "founded-year", founded)
        lit(slug, "headquarters", hq)
    for slug, name, birth, death, employers, aliases, summary in D.PEOPLE:
        add_entity(slug, name, "engineer", aliases, summary)
        lit(slug, "birth-year", birth)
        lit(slug, "death-year", death)
        rel(slug, "employed-by", employers)
    for slug, name, year, mfr, bits, aliases, summary, rels in D.CPUS:
        add_entity(slug, name, "cpu", aliases, summary)
        lit(slug, "introduced-year", year)
        rel(slug, "manufacturer", mfr)
        lit(slug, "word-size-bits", bits)
        for predicate, targets in rels.items():
            rel(slug, predicate, targets)
    for slug, name, subtype, year, mfr, bits, aliases, summary, rels in D.COMPUTERS:
        add_entity(slug, name, subtype, aliases, summary)
        lit(slug, "introduced-year", year)
        rel(slug, "manufacturer", mfr)
        lit(slug, "word-size-bits", bits)
        for predicate, targets in rels.items():
            rel(slug, predicate, targets)
    for slug, name, year, designers, aliases, summary in D.BUSES:
        add_entity(slug, name, "bus-standard", aliases, summary)
        lit(slug, "introduced-year", year)
        rel(slug, "designed-by", designers)
    for slug, name, year, developers, written_in, aliases, summary, rels in D.OSES:
        add_entity(slug, name, "operating-system", aliases, summary)
        lit(slug, "introduced-year", year)
        rel(slug, "developed-by", developers)
        rel(slug, "written-in", written_in)
        for predicate, targets in rels.items():
            rel(slug, predicate, targets)
    for slug, name, year, designers, aliases, summary, rels in D.LANGS:
        add_entity(slug, name, "programming-language", aliases, summary)
        lit(slug, "introduced-year", year)
        rel(slug, "designed-by", designers)
        for predicate, targets in rels.items():
            rel(slug, predicate, targets)
    for slug, name, year, developers, aliases, summary, rels in D.SOFTWARE:
        add_entity(slug, name, "software", aliases, summary)
        lit(slug, "introduced-year", year)
        rel(slug, "developed-by", developers)
        for predicate, targets in rels.items():
            rel(slug, predicate, targets)
    for slug, name, year, std_id, publisher, aliases, summary in D.STANDARDS:
        add_entity(slug, name, "standard", aliases, summary)
        lit(slug, "introduced-year", year)
        lit(slug, "standard-id", std_id)
        rel(slug, "published-by", publisher)
    for slug, name, summary in D.STUBS:
        add_entity(slug, name, None, [], summary, stub=True)
        entities[-1]["type"] = None
    for slug, predicate, target in D.EXTRA_RELS:
        rel(slug, predicate, target)
    for slug, predicate, value in D.CONTRADICTIONS:
        lit(slug, predicate, value)

    dropped = {(s, p) for s, p in D.DELIBERATE_MISSING if s not in D.PRUNE}
    facts = [f for f in facts if (f["subject"].split("#")[1], f["predicate"]) not in dropped]
    return ids, entities, facts, types


def check_references(entities, facts):
    defined = {e["qid"] for e in entities}
    for fact in facts:
        assert UUID7_RE.match(fact["id"]), fact["id"]
        assert fact["subject"] in defined, fact["subject"]
        target = fact["object"].get("entity")
        if target:
            assert target in defined, f"{fact['subject']} {fact['predicate']} -> undefined {target}"
    for entity in entities:
        assert not entity["is_stub"] or entity["type"] is None


def compute_findings(entities, facts):
    """Independent plain-Python oracle for the three baseline finding kinds."""
    stubs = {e["qid"] for e in entities if e["is_stub"]}
    by_subject = defaultdict(lambda: defaultdict(list))
    for fact in facts:
        by_subject[fact["subject"]][fact["predicate"]].append(fact)

    missing = []
    for entity in entities:
        if entity["is_stub"]:
            continue
        for predicate in expected_closure(entity["type"]):
            if not by_subject[entity["qid"]].get(predicate):
                missing.append({"entity": entity["qid"], "predicate": predicate})
    frontier = defaultdict(list)
    for fact in facts:
        target = fact["object"].get("entity")
        if target in stubs and target != fact["subject"]:
            frontier[target].append(fact["id"])
    contradictions = []
    for subject, preds in by_subject.items():
        for predicate, group in preds.items():
            values = {repr(f["object"]) for f in group}
            if predicate in SINGLE and len(values) > 1:
                contradictions.append({"subject": subject, "predicate": predicate,
                                       "fact_ids": sorted(f["id"] for f in group)})
    return {
        "cluster": CLUSTER,
        "missing_expected_facet": sorted(missing, key=lambda m: (m["entity"], m["predicate"])),
        "frontier_stubs": [{"stub": s, "referenced_by_fact_ids": sorted(ids)}
                           for s, ids in sorted(frontier.items())],
        "single_valued_contradiction": sorted(contradictions, key=lambda c: (c["subject"], c["predicate"])),
    }


def with_counts(findings, entities, facts):
    findings["counts"] = {
        "entities": len(entities), "stub_entities": sum(e["is_stub"] for e in entities),
        "facts": len(facts), "missing_expected_facet": len(findings["missing_expected_facet"]),
        "frontier_stubs": len(findings["frontier_stubs"]),
        "single_valued_contradiction": len(findings["single_valued_contradiction"]),
    }
    return findings


def validate_and_findings(entities, facts):
    check_references(entities, facts)
    findings = compute_findings(entities, facts)
    wanted = {(qid(s), p) for s, p in D.DELIBERATE_MISSING if s not in D.PRUNE}
    got = {(m["entity"], m["predicate"]) for m in findings["missing_expected_facet"]}
    assert got == wanted, f"unintended gaps: {sorted(got - wanted)}; deliberate but present: {sorted(wanted - got)}"
    return findings


def schema(ids):
    stamp = ids.timestamp()
    cards = [{
        "record": "schema-card", "cluster": CLUSTER, "type": t, "parent_type": p,
        "meta_kind": "concept", "expected_predicates": e, "updated_at": stamp,
    } for t, p, e in TYPES]
    defs = []
    for slug, (card, inverse, description) in sorted(ENTITY_PREDICATES.items()):
        defs.append({"record": "predicate-def", "cluster": CLUSTER, "slug": slug, "cardinality": card,
                     "value_kind": "entity", "inverse": inverse, "description": description})
    for slug, (card, description) in sorted(LITERAL_PREDICATES.items()):
        defs.append({"record": "predicate-def", "cluster": CLUSTER, "slug": slug, "cardinality": card,
                     "value_kind": "literal", "inverse": None, "description": description})
    return {
        "cluster": {
            "record": "cluster", "id": CLUSTER, "layer_kind": "general",
            "description": "Historical computing hardware, software, standards, organizations, and people.",
            "prefix": "hc", "gate_status": "draft", "version": 0, "parent_revision": None,
            "imports": [], "last_commit": None, "created_at": stamp,
        },
        "schema_cards": cards,
        "predicate_defs": defs,
    }


def main():
    ids, entities, facts, types = build()
    findings = with_counts(validate_and_findings(entities, facts), entities, facts)
    write_json(os.path.join(HERE, "schema.json"), schema(ids))
    write_jsonl(os.path.join(HERE, "entities-300.jsonl"), entities)
    write_jsonl(os.path.join(HERE, "facts-300.jsonl"), facts)
    write_json(os.path.join(HERE, "expected-findings.json"), findings)
    print(findings["counts"])


if __name__ == "__main__":
    main()
