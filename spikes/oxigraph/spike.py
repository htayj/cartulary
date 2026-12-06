"""Run from the worktree: agent-job -- nix develop -c python3 spikes/oxigraph/spike.py"""
import base64
from contextlib import contextmanager
import hashlib
import json
import math
import platform
import os
from pathlib import Path
import signal
import statistics
import struct
import subprocess
import sys
import tempfile
import time
from urllib.request import build_opener, ProxyHandler, Request
from uuid import UUID

MAIN, PROV, WORK, VEC, META = (
    "urn:cluster:general:test", "urn:cluster-prov:test", "urn:cluster-work:test",
    "urn:cluster-vec:test", "urn:cartulary:meta",
)
CY = "urn:cartulary:v:"
RDF = "http://www.w3.org/1999/02/22-rdf-syntax-ns#"
PREFIX = f"PREFIX cy: <{CY}>\nPREFIX rdf: <{RDF}>\n"
C = "<urn:cartulary:cluster:test>"
S = "<urn:cartulary:e:test#alpha>"
P = "<urn:cartulary:p:relates>"
O = "<urn:cartulary:e:test#beta>"
FACT = "<fact:00000000-0000-4000-8000-000000000001>"
SPO = f"{S} {P} {O}"
SELECT = "SELECT ?g ?s ?p ?o WHERE { GRAPH ?g { ?s ?p ?o } }"
JSON = "application/sparql-results+json"
NQ = "application/n-quads"
TRIG = "application/trig"
HTTP = build_opener(ProxyHandler({}))
WIRE = {}


def request(base, path, *, data=None, content_type=None, accept=None, capture=None, excerpt=False):
    headers = {}
    if content_type:
        headers["Content-Type"] = content_type
    if accept:
        headers["Accept"] = accept
    req = Request(base + path, data=data.encode() if data is not None else None, headers=headers)
    with HTTP.open(req, timeout=30) as response:
        body = response.read().decode()
        if capture:
            WIRE[capture] = dict(method=req.get_method(), path=path, headers=headers,
                                 request=data, status=response.status,
                                 content_type=response.headers.get("Content-Type"),
                                 body=body[:550] if excerpt else body)
            if excerpt:
                WIRE[capture]["total_bytes"] = len(body.encode())
        return body


def query(base, text, capture=None):
    return json.loads(request(base, "/query", data=text, content_type="application/sparql-query",
                              accept=JSON, capture=capture))


def update(base, text, capture=None):
    return request(base, "/update", data=PREFIX + text, content_type="application/sparql-update",
                   capture=capture)


def rows(base, capture=None):
    bindings = query(base, SELECT, capture)["results"]["bindings"]
    return sorted(bindings, key=lambda row: json.dumps(row, sort_keys=True))


def listening_url(pid):
    # Bind port zero and discover the kernel-assigned listener owned by this PID.
    # Oxigraph 0.5.11 prints the requested port (zero) in its startup message.
    sockets = {os.readlink(fd) for fd in Path(f"/proc/{pid}/fd").iterdir()
               if fd.is_symlink()}
    for line in Path("/proc/net/tcp").read_text().splitlines()[1:]:
        fields = line.split()
        host, port = fields[1].split(":")
        if host == "0100007F" and fields[3] == "0A" and f"socket:[{fields[9]}]" in sockets:
            return f"http://127.0.0.1:{int(port, 16)}"
    return None


@contextmanager
def server(db):
    with tempfile.TemporaryFile() as log:
        process = subprocess.Popen(["oxigraph", "serve", "--location", db, "--bind", "127.0.0.1:0"],
                                   stdout=log, stderr=subprocess.STDOUT)
        try:
            deadline = time.monotonic() + 15
            while process.poll() is None and time.monotonic() < deadline:
                try:
                    base = listening_url(process.pid)
                except FileNotFoundError:  # OS thread closed a descriptor during enumeration
                    base = None
                if base:
                    yield base
                    return
                time.sleep(.01)
            log.seek(0)
            raise RuntimeError(f"Oxigraph startup failed: {log.read().decode()}")
        finally:
            if process.poll() is None:
                process.terminate()
                try:
                    process.wait(timeout=5)
                except subprocess.TimeoutExpired:
                    process.kill()
                    process.wait()


def reload_check(db, trig, expected, capture):
    with server(db) as fresh:
        assert not rows(fresh)
        request(fresh, "/store", data=trig, content_type=TRIG, capture=capture)
        assert rows(fresh, capture + "_select") == expected


def graph(g, triples):
    return f"GRAPH <{g}> {{ {triples} }}"


def state(label):
    return "\n".join(graph(g, f'{S} cy:marker "{label}" .') for g in (MAIN, PROV, WORK))


def cas(old, new, expected):
    def meta(triples):
        return graph(META, f"{C} {triples}")

    new_meta = meta(f'cy:version {expected + 1} ; cy:lastCommit "{new}" .')
    return (f'DELETE {{\n{state(old)}\n{meta("cy:version ?v ; cy:lastCommit ?previous .")}\n}}\n'
            f'INSERT {{\n{state(new)}\n{new_meta}\n}}\n'
            f'WHERE {{ {meta(f"cy:version ?v ; cy:lastCommit ?previous . FILTER(?v = {expected})")} }}')


def functional(root):
    with server(root / "source") as base:
        update(base, "INSERT DATA {\n" + graph(MAIN, SPO + " .") + "\n"
               + graph(PROV, f"{FACT} rdf:reifies <<( {SPO} )>> .") + "\n}", "insert_fact")
        original = rows(base, "select_fact")
        assert len(original) == 2
        main, = (r for r in original if r["g"]["value"] == MAIN)
        prov, = (r for r in original if r["g"]["value"] == PROV)
        uri = lambda value: {"type": "uri", "value": value.strip("<>")}
        assert [main[k] for k in "spo"] == [uri(x) for x in (S, P, O)]
        assert prov["s"] == uri(FACT) and prov["p"] == uri(RDF + "reifies")
        assert prov["o"] == {"type": "triple", "value": {
            name: main[key] for name, key in zip(("subject", "predicate", "object"), "spo")}}
        trig = request(base, "/store", accept=TRIG, capture="trig")
        reload_check(root / "restored", trig, original, "reload")

        update(base, 'INSERT DATA {\n' + state("initial") + "\n"
               + graph(META, f'{C} cy:version 7 ; cy:lastCommit "initial" .') + "\n}")
        update(base, cas("initial", "winner", 7), "matching")
        verify = "ASK {\n" + state("winner") + "\n" + graph(
            META, f'{C} cy:version 8 ; cy:lastCommit "winner" .') + "\n}"
        assert query(base, PREFIX + verify, "ask_winner")["boolean"]
        # Exactly two original quads, three replacement markers, and two metadata triples.
        winner_rows = rows(base)
        assert len(winner_rows) == 7 and all(r in winner_rows for r in original)
        before = sorted(request(base, "/store", accept=NQ, capture="before_stale").splitlines())
        update(base, cas("winner", "stale", 7), "stale")
        after = sorted(request(base, "/store", accept=NQ, capture="after_stale").splitlines())
        assert after == before
        assert not query(base, PREFIX + "ASK { " + graph(META, f'{C} cy:lastCommit "stale"')
                         + " }", "ask_stale")["boolean"]
        raw_vector = struct.pack("<384f", *[i / 384 for i in range(384)])
        encoded = base64.b64encode(raw_vector).decode()
        update(base, 'INSERT DATA { ' + graph(VEC, f'{S} cy:embedding "{encoded}"^^cy:f32vec ; '
                                               'cy:embeddingModel "spike" ; cy:textHash "abc" .') + ' }',
               "insert_vector")
        all_rows = rows(base)
        vec = [r for r in all_rows if r["g"]["value"] == VEC]
        assert len(vec) == 3
        obj, = (r["o"] for r in vec if r["p"]["value"] == CY + "embedding")
        assert obj["datatype"] == CY + "f32vec" and base64.b64decode(obj["value"]) == raw_vector
        details = query(base, PREFIX + 'SELECT (DATATYPE(?v) AS ?dt) (STRLEN(STR(?v)) AS ?chars) '
                        '(SUBSTR(STR(?v), 1, 16) AS ?prefix) WHERE { '
                        + graph(VEC, f'{S} cy:embedding ?v') + ' }', "vector_details")
        assert details["results"]["bindings"][0]["chars"]["value"] == str(len(encoded))
        assert encoded in request(base, "/store", accept=TRIG)
        # Graph Store returns triples without their graph labels. Reattach the IRI
        # of each allowlisted graph to generate a standalone review dataset.
        review = ""
        for g in (MAIN, PROV, WORK):
            triples = request(base, f"/store?graph={g}", accept=NQ, capture=f"graph_{g}")
            review += f"<{g}> {{\n{triples}}}\n"
        assert encoded not in review and VEC not in review and "f32vec" not in review
        review_rows = [r for r in all_rows if r["g"]["value"] in (MAIN, PROV, WORK)]
        reload_check(root / "review", review, review_rows, "reload_review")
        return dict(restored_quads=len(original), winner_quads=len(winner_rows),
                    stale_added=len(set(after)-set(before)), stale_deleted=len(set(before)-set(after)),
                    stale_dataset_sha256=hashlib.sha256(("\n".join(after)+"\n").encode()).hexdigest(),
                    vector_bytes=len(raw_vector), vector_quads=len(vec), review_quads=len(review_rows))


def fixture(n):
    blocks = {g: [] for g in (MAIN, PROV, WORK, META)}
    for i in range(n):
        s = f"<urn:cartulary:e:test#e{i}>"
        fact = f"<fact:{UUID(int=i+1)}>"
        label = f'{s} <http://www.w3.org/2000/01/rdf-schema#label> "Entity {i}"'
        blocks[MAIN].extend([label, f"{s} rdf:type <urn:cartulary:t:test#concept>"])
        blocks[PROV].extend([f"{fact} rdf:reifies <<( {label} )>>", f'{fact} cy:status "active"'])
        blocks[WORK].append(f'<urn:anchor:{i}> cy:covers {s}')
        if n == 300:
            blocks[MAIN].extend([f'{s} cy:metaKind "concept"', f'{s} cy:stub false'])
            blocks[PROV].extend([f'{fact} cy:assertedBy "spike"', f'{fact} cy:source "fixture"'])
            blocks[WORK].append(f'<urn:anchor:{i}> cy:coverage "cataloged"')
    blocks[META].append(f"{C} cy:version 1")
    body = "\n".join(graph(g, " .\n".join(triples) + " .") for g, triples in blocks.items())
    return "INSERT DATA {\n" + body + "\n}", {g: len(v) for g, v in blocks.items()}


def evict_db_files(db):
    # Only advise eviction on this stopped fixture's files. No global drop_caches.
    for path in db.rglob("*"):
        if path.is_file():
            with path.open("rb") as f:
                os.fsync(f.fileno())
                os.posix_fadvise(f.fileno(), 0, 0, os.POSIX_FADV_DONTNEED)


def benchmark(root, n, rounds):
    db = root / f"bench-{n}"
    payload, counts = fixture(n)
    with server(db) as base:
        update(base, payload)
        select = "SELECT ?g ?s ?p ?o WHERE { VALUES ?g { " + " ".join(
            f"<{g}>" for g in counts) + " } GRAPH ?g { ?s ?p ?o } }"
        request(base, "/query", data=select, content_type="application/sparql-query",
                accept=JSON, capture=f"bench_{n}_json", excerpt=True)
        request(base, f"/store?graph={PROV}", accept=NQ, capture=f"bench_{n}_nq", excerpt=True)
    samples = {"JSON": [], "NQ": []}
    script = Path(__file__).with_name("bench.lisp")
    with subprocess.Popen(["sbcl", "--noinform", "--no-sysinit", "--no-userinit", "--script", script],
                          text=True, stdin=subprocess.PIPE, stdout=subprocess.PIPE) as lisp:
        try:
            while (line := lisp.stdout.readline()) and line.strip() != "READY":
                print(line.rstrip(), file=sys.stderr)
            if not line:
                raise RuntimeError("SBCL failed during startup")
            for trial in range(rounds + 1):
                for fmt in (("JSON", "NQ") if trial % 2 == 0 else ("NQ", "JSON")):
                    evict_db_files(db)
                    with server(db) as base:
                        lisp.stdin.write(f"{base}\n{fmt}\n")
                        lisp.stdin.flush()
                        answer = lisp.stdout.readline().split()
                        if len(answer) != 2:
                            raise RuntimeError(f"SBCL did not finish {n}/{fmt}: {answer}")
                        count, ms = answer
                        assert int(count) == sum(counts.values())
                        if trial:
                            samples[fmt].append(float(ms))
        finally:
            lisp.stdin.close()
        assert lisp.wait() == 0
    return dict(entities=n, graph_counts=counts, samples_ms=samples, summary_ms={
        fmt: {"median": statistics.median(times), "p95": sorted(times)[math.ceil(.95*len(times))-1]}
        for fmt, times in samples.items()})


def main():
    if not __debug__:
        sys.exit("Python assertions must be enabled")
    version = subprocess.check_output(["oxigraph", "--version"], text=True).strip()
    assert version == "oxigraph 0.5.11", version
    rounds = int(os.environ.get("S1_ROUNDS", "50"))
    assert rounds > 0
    host = dict(kernel=platform.release(), load_before=os.getloadavg())
    with tempfile.TemporaryDirectory(prefix=".s1-", dir=Path(__file__).parent) as d:
        root = Path(d)
        checks = functional(root)
        print("Functional checks passed", file=sys.stderr, flush=True)
        bench = []
        for n in (300, 1000):
            bench.append(benchmark(root, n, rounds))
            print(n, bench[-1]["summary_ms"], file=sys.stderr, flush=True)
        host["load_after"] = os.getloadavg()
        print(json.dumps(dict(host=host, oxigraph=version, sbcl=subprocess.check_output(["sbcl", "--version"],
                             text=True).strip(), checks=checks, wire=WIRE, benchmarks=bench), indent=2))


if __name__ == "__main__":
    signal.signal(signal.SIGTERM, lambda *_: sys.exit(143))
    main()
