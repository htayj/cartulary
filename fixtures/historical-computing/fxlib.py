"""Shared helpers for the historical-computing fixture generators (deterministic, stdlib only)."""
import hashlib
import json
import re

CLUSTER = "historical-computing"
BASE_MS = 1_796_515_200_000  # 2026-12-06T00:00:00Z
SLUG_RE = re.compile(r"^[a-z0-9*+=!?_.-]{1,128}$")
UUID7_RE = re.compile(r"^[0-9a-f]{8}-[0-9a-f]{4}-7[0-9a-f]{3}-[89ab][0-9a-f]{3}-[0-9a-f]{12}$")


def unix_ms_to_timestamp(ms):
    import datetime
    dt = datetime.datetime.fromtimestamp(ms // 1000, datetime.timezone.utc)
    return dt.strftime("%Y-%m-%dT%H:%M:%S.") + "%03dZ" % (ms % 1000)


class IdSource:
    """Deterministic UUIDv7 strings: monotonic time, counter in rand_a, hashed rand_b."""

    def __init__(self, namespace):
        self.namespace = namespace
        self.n = 0

    def next(self):
        self.n += 1
        ms = BASE_MS + self.n
        digest = hashlib.sha256(f"{self.namespace}:{self.n}".encode()).hexdigest()
        rand_a = self.n & 0xFFF
        variant = "89ab"[int(digest[0], 16) % 4]
        rand_b = digest[1:4] + digest[4:16]
        h = f"{ms:012x}"
        return f"{h[:8]}-{h[8:]}-7{rand_a:03x}-{variant}{rand_b[:3]}-{rand_b[3:15]}"

    def timestamp(self):
        return unix_ms_to_timestamp(BASE_MS + self.n)


def qid(slug, cluster=CLUSTER):
    return f"{cluster}#{slug}"


def entity_object(slug):
    return {"entity": qid(slug)}


def literal_object(value):
    if isinstance(value, bool):
        raise ValueError("no boolean literals in this fixture")
    if isinstance(value, int):
        return {"literal": value, "datatype": "integer"}
    return {"literal": value, "datatype": "string"}


def write_jsonl(path, rows):
    with open(path, "w", encoding="utf-8", newline="\n") as out:
        for row in rows:
            out.write(json.dumps(row, sort_keys=True, ensure_ascii=False, separators=(",", ":")))
            out.write("\n")


def write_json(path, value):
    with open(path, "w", encoding="utf-8", newline="\n") as out:
        json.dump(value, out, sort_keys=True, ensure_ascii=False, indent=2)
        out.write("\n")
