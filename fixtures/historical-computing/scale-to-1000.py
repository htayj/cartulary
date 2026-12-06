#!/usr/bin/env python3
"""Scale the 300-entity base to 1,000 entities for the M1/M2 benchmarks.

Deterministic: fixed seed, no clock or environment input. Run build-300.py first. Writes
entities-1000.jsonl, facts-1000.jsonl and expected-findings-1000.json. The 679 synthetic
entities mirror the base topology (model families chained by successor-of, manufacturers drawn
from a Zipf-like distribution, a long tail of stubs) and carry the same anomaly kinds at a
similar rate.
"""
import importlib.util
import json
import os
import random
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)

from fxlib import (CLUSTER, BASE_MS, SLUG_RE, IdSource, entity_object, literal_object,  # noqa: E402
                   qid, write_json, write_jsonl)

SEED = 20261206
TARGET_ENTITIES = 1000

spec = importlib.util.spec_from_file_location("build300", os.path.join(HERE, "build-300.py"))
build300 = importlib.util.module_from_spec(spec)
spec.loader.exec_module(build300)

ORG_WORDS = ["Aurora", "Meridian", "Vector", "Polaris", "Cascade", "Helix", "Orion", "Paragon", "Summit",
             "Zenith", "Argo", "Beacon", "Corvus", "Delta", "Ember", "Falcon", "Granite", "Harbor",
             "Ironwood", "Juniper", "Keystone", "Lattice", "Mercury", "Nimbus", "Onyx", "Pioneer",
             "Quasar", "Redwood", "Sierra", "Titan", "Umbra", "Valiant", "Westgate", "Xenon", "Yarrow", "Zephyr"]
ORG_SUFFIXES = ["Data Systems", "Computer Corporation", "Microsystems", "Electronics", "Laboratories",
                "Instruments", "Semiconductor", "Research"]
CITIES = ["Boston, Massachusetts", "Palo Alto, California", "Austin, Texas", "Minneapolis, Minnesota",
          "Raleigh, North Carolina", "San Diego, California", "Rochester, New York", "Portland, Oregon",
          "Pittsburgh, Pennsylvania", "Cambridge, United Kingdom", "Munich, Germany", "Kyoto, Japan"]
FIRST = ["Alan", "Barbara", "Carl", "Dolores", "Edwin", "Frances", "Gregory", "Helen", "Irving", "Joan",
         "Kenneth", "Lois", "Marvin", "Nora", "Oscar", "Priya", "Quentin", "Rosalind", "Stanley", "Thea",
         "Ulrich", "Vera", "Walter", "Xiu", "Yusuf", "Zelda"]
LAST = ["Abbott", "Brandt", "Castellan", "Dunmore", "Eastman", "Fairweather", "Galloway", "Hargrove",
        "Iverson", "Jameson", "Kessler", "Lindqvist", "Marlowe", "Novak", "Okafor", "Pemberton",
        "Quarles", "Rasmussen", "Sorensen", "Tamura", "Underhill", "Vasquez", "Whitcomb", "Yamada"]
SUBTYPE_COUNTS = [("minicomputer", 70), ("mainframe", 50), ("microcomputer", 80), ("lisp-machine", 15),
                  ("computer", 15), ("hardware", 30)]
OTHER_COUNTS = [("cpu", 55), ("bus-standard", 20), ("software", 40), ("operating-system", 55),
                ("programming-language", 40), ("organization", 60), ("engineer", 107), ("standard", 30)]
STUB_COUNT = 12


class Builder:
    def __init__(self):
        self.rng = random.Random(SEED)
        self.ids = IdSource("hc1000")
        self.ids.n = 100_000
        self.created_at = self.ids.timestamp()
        self.entities = []
        self.facts = []
        self.slugs = set()
        self.by_type = {}
        self.year = {}

    def unique_slug(self, base):
        base = "".join(c if c in "abcdefghijklmnopqrstuvwxyz0123456789-" else "-" for c in base.lower())
        base = "-".join(part for part in base.split("-") if part)[:100]
        slug, n = base, 2
        while slug in self.slugs:
            slug = f"{base}-{n}"
            n += 1
        assert SLUG_RE.match(slug)
        return slug

    def entity(self, slug, name, type_slug, aliases, summary, year=None, stub=False):
        self.slugs.add(slug)
        self.entities.append({
            "record": "entity", "qid": qid(slug), "cluster": CLUSTER, "slug": slug,
            "canonical_name": name, "aliases": aliases, "summary": summary, "type": type_slug,
            "meta_kind": "concept", "is_stub": stub, "created_by": "fixture-scale",
            "created_at": self.created_at,
        })
        if type_slug:
            self.by_type.setdefault(type_slug, []).append(slug)
        if year is not None:
            self.year[slug] = year
        return slug

    def fact(self, slug, predicate, obj):
        self.facts.append({
            "record": "fact", "id": self.ids.next(), "cluster": CLUSTER, "subject": qid(slug),
            "predicate": predicate, "object": obj, "status": "active",
            "asserted_by": "fixture-scale", "source_ref": "fixtures/historical-computing/scale-to-1000.py",
            "anchor_ids": [], "confidence": 1, "created_at": self.created_at,
            "retracted_at": None, "retraction_cause": None,
        })

    def lit(self, slug, predicate, value):
        self.fact(slug, predicate, literal_object(value))

    def rel(self, slug, predicate, target):
        self.fact(slug, predicate, entity_object(target))

    def zipf(self, pool):
        weights = [1.0 / (rank + 1) for rank in range(len(pool))]
        return self.rng.choices(pool, weights=weights)[0]


def load_base(builder):
    with open(os.path.join(HERE, "entities-300.jsonl"), encoding="utf-8") as f:
        entities = [json.loads(line) for line in f]
    with open(os.path.join(HERE, "facts-300.jsonl"), encoding="utf-8") as f:
        facts = [json.loads(line) for line in f]
    for e in entities:
        builder.slugs.add(e["slug"])
        if e["type"]:
            builder.by_type.setdefault(e["type"], []).append(e["slug"])
    for fact in facts:
        if fact["predicate"] == "introduced-year":
            builder.year[fact["subject"].split("#")[1]] = fact["object"]["literal"]
    builder.entities.extend(entities)
    builder.facts.extend(facts)


def generate(builder):
    rng = builder.rng
    orgs = list(builder.by_type["organization"])
    computer_types = ["minicomputer", "mainframe", "microcomputer", "lisp-machine", "computer", "hardware"]

    for _ in range(dict(OTHER_COUNTS)["organization"]):
        name = f"{rng.choice(ORG_WORDS)} {rng.choice(ORG_SUFFIXES)}"
        slug = builder.unique_slug(name)
        short = name.split()[0]
        builder.entity(slug, name, "organization",
                       [short, f"{short} Inc."], f"Synthetic company in the {name.split()[-1].lower()} business.")
        builder.lit(slug, "founded-year", rng.randint(1948, 1989))
        builder.lit(slug, "headquarters", rng.choice(CITIES))
        orgs.append(slug)

    people = list(builder.by_type["engineer"])
    for _ in range(dict(OTHER_COUNTS)["engineer"]):
        first, last = rng.choice(FIRST), rng.choice(LAST)
        slug = builder.unique_slug(f"{first}-{last}")
        builder.entity(slug, f"{first} {last}", "engineer", [f"{first[0]}. {last}", last],
                       "Synthetic engineer.")
        builder.lit(slug, "birth-year", rng.randint(1915, 1968))
        for _ in range(rng.choice([0, 1, 1, 2])):
            builder.rel(slug, "employed-by", builder.zipf(orgs))
        people.append(slug)

    designers = orgs + people
    bodies = ["ieee", "iso", "ansi", "ietf", "eia"]
    for n in range(dict(OTHER_COUNTS)["standard"]):
        code = 1000 + rng.randint(0, 8999)
        year = rng.randint(1963, 1999)
        slug = builder.unique_slug(f"std-{code}")
        builder.entity(slug, f"Standard {code}", "standard", [f"STD {code}", f"Std-{code}"],
                       "Synthetic interface standard.", year)
        builder.lit(slug, "introduced-year", year)
        builder.lit(slug, "standard-id", f"X{code}-{year}")
        builder.rel(slug, "published-by", rng.choice(bodies))

    buses = list(builder.by_type["bus-standard"])
    for _ in range(dict(OTHER_COUNTS)["bus-standard"]):
        code = rng.choice("XBVQ") + rng.choice("BSPM") + "-" + str(rng.randint(10, 990))
        slug = builder.unique_slug(f"{code}-bus")
        year = rng.randint(1968, 1995)
        builder.entity(slug, f"{code} bus", "bus-standard", [code, f"{code} backplane"],
                       "Synthetic backplane bus.", year)
        builder.lit(slug, "introduced-year", year)
        builder.rel(slug, "designed-by", builder.zipf(orgs))
        buses.append(slug)

    cpus = list(builder.by_type["cpu"])
    fabs = [o for o in orgs if o in ("intel", "motorola", "zilog", "mos-technology", "dec", "acorn")] or orgs[:6]
    previous = {}
    for _ in range(dict(OTHER_COUNTS)["cpu"]):
        fab = builder.zipf(fabs + orgs[-20:])
        family = rng.choice(ORG_WORDS)[:3].upper()
        number = rng.choice([8, 16, 32, 64]) * 10 + rng.randint(0, 9)
        slug = builder.unique_slug(f"{family}-{number}")
        year = rng.randint(1971, 1994)
        bits = rng.choice([8, 8, 16, 16, 32, 32, 64])
        builder.entity(slug, f"{family}{number}", "cpu", [f"{family}-{number}", f"{family} {number}"],
                       "Synthetic microprocessor.", year)
        builder.lit(slug, "introduced-year", year)
        builder.rel(slug, "manufacturer", fab)
        builder.lit(slug, "word-size-bits", bits)
        if fab in previous and builder.year.get(previous[fab], 0) <= year:
            builder.rel(slug, "successor-of", previous[fab])
        if rng.random() < 0.4:
            builder.rel(slug, "influenced-by", rng.choice(cpus))
        previous[fab] = slug
        cpus.append(slug)

    computers = []
    for subtype, count in SUBTYPE_COUNTS:
        made = 0
        while made < count:
            maker = builder.zipf(orgs)
            word = rng.choice(ORG_WORDS)
            prefix = word[:2].upper() + rng.choice("XYZ")
            chain = rng.randint(2, 6)
            last = None
            base_year = rng.randint(1955, 1990)
            for step in range(min(chain, count - made)):
                number = (step + 1) * rng.choice([100, 110, 200]) + rng.randint(0, 40)
                slug = builder.unique_slug(f"{prefix}-{number}")
                year = base_year + step * rng.randint(1, 3)
                builder.entity(slug, f"{word} {prefix}-{number}", subtype,
                               [f"{prefix}{number}", f"{prefix} {number}", f"{word} {number}"],
                               f"Synthetic {subtype.replace('-', ' ')} from the {word} line.", year)
                builder.lit(slug, "introduced-year", year)
                builder.rel(slug, "manufacturer", maker)
                if subtype in ("minicomputer", "mainframe"):
                    builder.lit(slug, "word-size-bits", rng.choice([12, 16, 18, 24, 32, 36, 48, 60, 64]))
                if subtype == "microcomputer":
                    builder.rel(slug, "cpu", builder.zipf(cpus))
                if subtype != "hardware" and rng.random() < 0.5:
                    builder.rel(slug, "uses-bus", rng.choice(buses))
                if last:
                    builder.rel(slug, "successor-of", last)
                if rng.random() < 0.25:
                    builder.rel(slug, "designed-by", rng.choice(people))
                computers.append(slug)
                last = slug
                made += 1

    languages = list(builder.by_type["programming-language"])
    for _ in range(dict(OTHER_COUNTS)["programming-language"]):
        name = rng.choice(ORG_WORDS)[:4] + rng.choice(["ol", "ix", "lang", "script", "talk"])
        slug = builder.unique_slug(name)
        year = rng.randint(1958, 1992)
        builder.entity(slug, name.capitalize(), "programming-language", [name.upper()],
                       "Synthetic programming language.", year)
        builder.lit(slug, "introduced-year", year)
        for _ in range(rng.choice([1, 1, 2])):
            builder.rel(slug, "designed-by", rng.choice(people))
        if rng.random() < 0.6:
            builder.rel(slug, "influenced-by", rng.choice(languages))
        languages.append(slug)

    oses = list(builder.by_type["operating-system"])
    impl = ["assembly", "c", "pl-i", "pascal", "bliss", "macro-11"]
    for _ in range(dict(OTHER_COUNTS)["operating-system"]):
        name = rng.choice(ORG_WORDS) + rng.choice(["OS", "DOS", "ix", "-X", "MP"])
        slug = builder.unique_slug(name)
        year = rng.randint(1960, 1994)
        builder.entity(slug, name, "operating-system", [name.upper(), name.lower()],
                       "Synthetic operating system.", year)
        builder.lit(slug, "introduced-year", year)
        builder.rel(slug, "developed-by", builder.zipf(orgs))
        builder.rel(slug, "written-in", builder.zipf(impl))
        for _ in range(rng.choice([1, 1, 2])):
            builder.rel(slug, "runs-on", rng.choice(computers))
        if rng.random() < 0.3:
            builder.rel(slug, "dialect-of", rng.choice(oses))
        if rng.random() < 0.3:
            builder.rel(slug, "influenced-by", rng.choice(oses))
        oses.append(slug)

    software = list(builder.by_type["software"])
    for _ in range(dict(OTHER_COUNTS)["software"]):
        name = rng.choice(ORG_WORDS) + rng.choice(["Edit", "Calc", "Write", "Base", "Draw", "Mail"])
        slug = builder.unique_slug(name)
        year = rng.randint(1970, 1994)
        builder.entity(slug, name, "software", [name.upper()], "Synthetic application.", year)
        builder.lit(slug, "introduced-year", year)
        builder.rel(slug, "developed-by", builder.zipf(orgs))
        builder.rel(slug, "runs-on", rng.choice(oses))
        if rng.random() < 0.4:
            builder.rel(slug, "written-in", rng.choice(languages))
        software.append(slug)

    standards = list(builder.by_type["standard"])
    for index, slug in enumerate(computers):
        kind = next(e["type"] for e in builder.entities if e["slug"] == slug)
        if kind == "lisp-machine" or rng.random() < 0.55:
            builder.rel(slug, "runs-os", rng.choice(oses))
        if rng.random() < 0.35:
            builder.rel(slug, "conforms-to", rng.choice(standards))
        if kind != "hardware" and rng.random() < 0.5:
            builder.rel(slug, "uses-bus", rng.choice(buses))
        for _ in range(rng.choice([0, 1, 1, 2])):
            if index:
                builder.rel(slug, "influenced-by", computers[rng.randrange(index)])
    for slug in oses[len(builder.by_type["operating-system"]) - dict(OTHER_COUNTS)["operating-system"]:]:
        if rng.random() < 0.4:
            builder.rel(slug, "conforms-to", rng.choice(standards))
        builder.rel(slug, "runs-on", rng.choice(computers))
    for slug in cpus[len(cpus) - dict(OTHER_COUNTS)["cpu"]:]:
        if rng.random() < 0.5:
            builder.rel(slug, "designed-by", rng.choice(people))
        if rng.random() < 0.3:
            builder.rel(slug, "conforms-to", rng.choice(standards))
    for slug in languages[len(languages) - dict(OTHER_COUNTS)["programming-language"]:]:
        if rng.random() < 0.5:
            builder.rel(slug, "conforms-to", rng.choice(standards))
        if rng.random() < 0.4:
            builder.rel(slug, "runs-on", rng.choice(computers))
    for slug in software[len(software) - dict(OTHER_COUNTS)["software"]:]:
        builder.rel(slug, "runs-on", rng.choice(computers))
        earlier = software[:software.index(slug)]
        if earlier and rng.random() < 0.5:
            builder.rel(slug, "influenced-by", rng.choice(earlier))

    synthetic_products = [e["slug"] for e in builder.entities
                          if e["created_by"] == "fixture-scale" and e["type"] not in (None, "organization", "engineer")]
    for _ in range(STUB_COUNT):
        slug = builder.unique_slug(f"{rng.choice(ORG_WORDS)}-prototype")
        builder.entity(slug, slug.replace("-", " ").title(), None, [],
                       "Synthetic stub, defined only by reference.", stub=True)
        for _ in range(rng.randint(1, 3)):
            builder.rel(rng.choice(synthetic_products), "influenced-by", slug)

    for slug in rng.sample(synthetic_products, 6):
        builder.lit(slug, "introduced-year", builder.year.get(slug, 1980) + rng.randint(1, 3))

    expected = {s: p for s, p in [(e["slug"], e["type"]) for e in builder.entities if e["type"]]}
    synthetic_gap_targets = rng.sample(synthetic_products, 16)
    drop = set()
    for slug in synthetic_gap_targets:
        closure = build300.expected_closure(expected[slug])
        if closure:
            drop.add((qid(slug), rng.choice(closure)))
    builder.facts = [f for f in builder.facts if (f["subject"], f["predicate"]) not in drop]


def main():
    builder = Builder()
    load_base(builder)
    base_entities = len(builder.entities)
    generate(builder)
    seen, unique = set(), []
    for fact in builder.facts:
        key = (fact["subject"], fact["predicate"], json.dumps(fact["object"], sort_keys=True))
        if key not in seen and not (fact["object"].get("entity") == fact["subject"]):
            seen.add(key)
            unique.append(fact)
    builder.facts = unique
    assert len(builder.entities) <= TARGET_ENTITIES + 5, len(builder.entities)
    build300.check_references(builder.entities, builder.facts)
    findings = build300.with_counts(build300.compute_findings(builder.entities, builder.facts),
                                    builder.entities, builder.facts)
    write_jsonl(os.path.join(HERE, "entities-1000.jsonl"), builder.entities)
    write_jsonl(os.path.join(HERE, "facts-1000.jsonl"), builder.facts)
    write_json(os.path.join(HERE, "expected-findings-1000.json"), findings)
    print({"base_entities": base_entities, **findings["counts"]})


if __name__ == "__main__":
    main()
