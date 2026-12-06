#!/usr/bin/env python3
"""Build corpus.jsonl: 400 dedup queries, 100 per kind, split 50/50 into dev and test per kind.

Rows: {query, aliases?, cluster, expected: qid|null, kind, split}. Deterministic and offline:
historical-computing entities come from the base fixture; source/herdr-core entities are the
operation slugs of `hc schema --json` at hc 0.1.22 (the W1.9 anchor set), listed below.
"""
import hashlib
import json
import os
import re
import unicodedata

HERE = os.path.dirname(os.path.abspath(__file__))
HC = "historical-computing"
HERDR = "source/herdr-core"

HERDR_METHODS = """hello server.status server.stop server.restart terminal.run templates.list terminal.list
terminal.get terminal.kill terminal.rm terminal.keep terminal.label terminal.read terminal.attach
terminal.send terminal.wait terminal.keys terminal.interrupt terminal.put terminal.put_begin
terminal.put_chunk terminal.put_finish terminal.put_abort machine.exec file.read file.write file.edit
doc.get doc.set events.subscribe machine.add machine.list machine.connect machine.rename machine.rm
rpc.discover""".split()


def normalize(text):
    return re.sub(r"[^a-z0-9]", "", unicodedata.normalize("NFKC", text).lower())


def load_entities():
    path = os.path.join(HERE, "..", "historical-computing", "entities-300.jsonl")
    with open(path, encoding="utf-8") as f:
        return [json.loads(line) for line in f]


ENTITIES = [e for e in load_entities() if not e["is_stub"]]
BY_SLUG = {e["slug"]: e for e in ENTITIES}
HERDR_QIDS = {m: f"{HERDR}#{m}" for m in HERDR_METHODS}


def surface_forms(entity):
    return [entity["canonical_name"]] + entity["aliases"]


def names_in(cluster):
    if cluster == HC:
        return {normalize(s) for e in ENTITIES for s in surface_forms(e)} | {normalize(e["slug"]) for e in ENTITIES}
    return {normalize(m) for m in HERDR_METHODS}


def stable_key(*parts):
    return hashlib.sha256("|".join(parts).encode()).hexdigest()


def row(query, cluster, expected, kind, aliases=None):
    out = {"query": query, "cluster": cluster, "expected": expected, "kind": kind}
    if aliases:
        out["aliases"] = aliases
    return out


# ---- syntactic -------------------------------------------------------------------------------

def variants(text):
    out = []
    lower = text.lower()
    out.append(lower)
    out.append(re.sub(r"[-/]", " ", lower))
    out.append(re.sub(r"[^a-z0-9 ]", "", lower))
    out.append(re.sub(r"[^a-z0-9]", "", lower))
    out.append(re.sub(r"[-_/.]", " ", text).upper())
    out.append(re.sub(r"\s+", "-", text.lower()))
    return [v for v in dict.fromkeys(out) if v != text]


def syntactic_rows():
    ambiguous = {}
    for e in ENTITIES:
        for s in surface_forms(e):
            ambiguous.setdefault(normalize(s), set()).add(e["slug"])
    candidates = []
    for e in ENTITIES:
        if not re.search(r"[0-9]", e["canonical_name"]) and not re.search(r"[-/.+&]", e["canonical_name"]):
            continue
        key = normalize(e["canonical_name"])
        if len(key) < 3 or len(ambiguous[key]) != 1:
            continue
        pool = variants(e["canonical_name"])
        raw = {s for s in surface_forms(e)}
        pool = [v for v in pool if v not in raw and normalize(v) == key]
        if pool:
            index = int(stable_key("syn", e["slug"])[:8], 16) % len(pool)
            candidates.append((stable_key("syn-order", e["slug"]), e, pool[index]))
    candidates.sort(key=lambda c: c[0])
    rows = []
    for _, e, query in candidates[:88]:
        extra = None
        if len(e["aliases"]) > 1 and int(stable_key("alias", e["slug"])[:4], 16) % 4 == 0:
            extra = [e["aliases"][-1]]
        rows.append(row(query, HC, e["qid"], "syntactic", extra))
    herdr_pool = [m for m in HERDR_METHODS if "." in m or "_" in m]
    herdr_pool.sort(key=lambda m: stable_key("herdr-syn", m))
    for m in herdr_pool[:12]:
        style = int(stable_key("herdr-style", m)[:4], 16) % 3
        query = [m.replace(".", " ").replace("_", " "), m.replace(".", "_").upper(), m.replace(".", "-")][style]
        rows.append(row(query, HERDR, HERDR_QIDS[m], "syntactic"))
    assert len(rows) == 100, len(rows)
    return rows


# ---- semantic --------------------------------------------------------------------------------

SEMANTIC_HC = [
    ("Digital Equipment", "dec"), ("Digital Equipment Co", "dec"), ("International Business Machines Corp", "ibm"),
    ("Intel Corp", "intel"), ("Motorola Semiconductor Products", "motorola"), ("Zilog Z80 CPU", "zilog-z80"),
    ("Z80 microprocessor", "zilog-z80"), ("8080 microprocessor", "intel-8080"), ("Intel 8086 CPU", "intel-8086"),
    ("iAPX 88", "intel-8088"), ("Motorola 68k processor", "motorola-68000"), ("Intel 386DX", "intel-80386"),
    ("DEC PDP-11 minicomputer", "pdp-11"), ("Programmed Data Processor 11", "pdp-11"),
    ("Digital VAX 11/780", "vax-11-780"), ("VAX 11 780 minicomputer", "vax-11-780"),
    ("IBM 360 mainframe", "ibm-system-360"), ("IBM System 360 Model 67", "ibm-360-model-67"),
    ("IBM 5150 personal computer", "ibm-pc"), ("IBM AT personal computer", "ibm-pc-at"),
    ("Symbolics Lisp Machine 3600", "symbolics-3600"), ("Symbolics 3600 series Lisp machine", "symbolics-3600"),
    ("MIT Lisp Machine CADR model", "mit-cadr"), ("Xerox Alto computer", "xerox-alto"),
    ("Alto workstation from PARC", "xerox-alto"), ("Xerox 8010 Star workstation", "xerox-star-8010"),
    ("Original Macintosh 1984", "macintosh-128k"), ("Commodore C-64 computer", "commodore-64"),
    ("Sinclair Spectrum", "zx-spectrum"), ("BBC Micro Model B", "bbc-micro"), ("MITS Altair kit computer", "altair-8800"),
    ("Cray Research Cray-1 supercomputer", "cray-1"), ("Cray 1 vector supercomputer", "cray-1"),
    ("Control Data Corporation 6600", "cdc-6600"), ("GE 645 mainframe for Multics", "ge-645"),
    ("Unix operating system from Bell Labs", "unix"), ("UNIX Version 6", "unix-v6"), ("Sixth Edition UNIX", "unix-v6"),
    ("Seventh Edition Unix", "unix-v7"), ("Multiplexed Information Computing Service", "multics"),
    ("MIT AI Lab time-sharing operating system", "its"), ("TOPS 10 operating system", "tops-10"),
    ("BBN TENEX operating system", "tenex"), ("VAX VMS operating system", "vms"), ("Symbolics Genera operating system", "genera"),
    ("Genera Lisp environment", "genera"), ("Symbolics ZetaLisp dialect", "zetalisp"),
    ("ANSI Common Lisp language", "common-lisp"), ("Common Lisp the Language", "common-lisp"),
    ("The C language", "c"), ("C Plus Plus language", "c++"), ("Smalltalk 80 language", "smalltalk"),
    ("Xerox Smalltalk system", "smalltalk"), ("Scheme Lisp dialect", "scheme"), ("IBM FORTRAN language", "fortran"),
    ("Formula Translator", "fortran"), ("COBOL business language", "cobol"), ("Algorithmic Language 1960", "algol-60"),
    ("Wirth's Pascal", "pascal"), ("Ada programming language", "ada"), ("Prolog logic language", "prolog"),
    ("POSIX 1003.1 standard", "posix"), ("Portable OS Interface", "posix"), ("IEEE floating point standard", "ieee-754"),
    ("US ASCII character set", "ascii"), ("DEC Unibus backplane", "unibus"), ("PDP-11 Unibus", "unibus"),
    ("Intel Multibus backplane", "multibus"), ("DEC Q-bus", "q-bus"), ("Altair S-100 backplane", "s-100-bus"),
    ("ISA expansion bus", "isa-bus"), ("PCI local bus", "pci"), ("VME backplane bus", "vme"), ("Apple NuBus", "nubus"),
    ("SCSI interface", "scsi"), ("Ethernet LAN standard", "ethernet"), ("Palo Alto Research Center", "xerox-parc"),
    ("AT&T Bell Labs research", "bell-labs"), ("MIT Artificial Intelligence Lab", "mit-ai-lab"),
    ("Symbolics Incorporated", "symbolics"), ("Lisp Machines Incorporated", "lmi"), ("Sun Microsystems Inc", "sun-microsystems"),
    ("Microsoft Corp", "microsoft"), ("Apple Computer Inc", "apple"), ("Ritchie, Dennis", "dennis-ritchie"),
    ("Thompson, Ken", "ken-thompson"), ("Stallman, Richard", "richard-stallman"), ("McCarthy, John", "john-mccarthy"),
    ("Steele, Guy", "guy-steele"), ("GNU Emacs editor", "gnu-emacs"), ("Emacs for ITS in TECO", "teco-emacs"),
    ("Zwei Lisp machine editor", "zmacs"), ("Statice object database", "statice"), ("Joshua expert system shell", "joshua"),
    ("Symbolics Dynamic Windows system", "dynamic-windows"), ("Spacewar PDP-1 game", "spacewar"),
    ("VisiCalc spreadsheet", "visicalc"), ("TeX typesetting program", "tex"), ("X11 windowing system", "x-window-system"),
    ("Flavors object system", "flavors"), ("CLOS object system", "clos"), ("MacLisp for PDP-10", "maclisp"),
    ("Interlisp Xerox environment", "interlisp-lang"), ("Lisp Machine Lisp dialect", "lisp-machine-lisp-lang"),
    ("MOS 6502 CPU", "mos-6502"),
]

SEMANTIC_HERDR = [
    ("attach stream", "terminal.attach"), ("open a raw stream to a terminal", "terminal.attach"),
    ("list all terminals", "terminal.list"), ("kill a terminal", "terminal.kill"), ("send text to a terminal", "terminal.send"),
    ("wait until terminal is idle", "terminal.wait"), ("read terminal output", "terminal.read"),
    ("get terminal details", "terminal.get"), ("run a command in a new terminal", "terminal.run"),
    ("server health check", "server.status"), ("restart the server", "server.restart"), ("shut down the server", "server.stop"),
    ("subscribe to events", "events.subscribe"), ("execute a command on a machine", "machine.exec"),
    ("add a remote machine", "machine.add"), ("read a file on a machine", "file.read"), ("write a file", "file.write"),
    ("edit part of a file", "file.edit"), ("protocol handshake greeting", "hello"), ("rename a machine", "machine.rename"),
    ("set a terminal label", "terminal.label"), ("keep a terminal alive", "terminal.keep"),
    ("interrupt the running process", "terminal.interrupt"), ("send key presses", "terminal.keys"),
    ("discover rpc methods", "rpc.discover"), ("list terminal templates", "templates.list"), ("get a document", "doc.get"),
]


def semantic_rows():
    hc_names = names_in(HC)
    herdr_names = names_in(HERDR)
    hc = []
    for query, slug in SEMANTIC_HC:
        if slug not in BY_SLUG:
            continue
        if normalize(query) in hc_names:
            continue
        hc.append(row(query, HC, BY_SLUG[slug]["qid"], "semantic"))
    herdr = [row(q, HERDR, HERDR_QIDS[m], "semantic") for q, m in SEMANTIC_HERDR if normalize(q) not in herdr_names]
    hc.sort(key=lambda r: stable_key("sem", r["query"]))
    herdr.sort(key=lambda r: stable_key("sem", r["query"]))
    rows = herdr[:22] + hc[:100 - min(22, len(herdr))]
    assert len(rows) == 100, (len(hc), len(herdr), len(rows))
    return rows


# ---- hard negatives --------------------------------------------------------------------------

FAMILIES_HC = [
    "pdp-1 pdp-4 pdp-6 pdp-7 pdp-8 pdp-10 pdp-11",
    "pdp-11 pdp-11-20 pdp-11-45 pdp-11-70 lsi-11",
    "vax-11-780 vax-11-750 vax-8600 microvax-i microvax-ii",
    "intel-4004 intel-8008 intel-8080 intel-8086 intel-8088 intel-80286 intel-80386 intel-80486",
    "motorola-6800 motorola-68000 motorola-68020 motorola-68030 mc6809",
    "ibm-701 ibm-704 ibm-709 ibm-7090 ibm-7094",
    "ibm-system-360 ibm-360-model-67 ibm-system-370",
    "cray-1 cray-x-mp cdc-6600",
    "apple-i apple-ii apple-lisa macintosh-128k",
    "symbolics-lm-2 symbolics-3600 symbolics-3640 symbolics-3670 symbolics-xl1200 symbolics-macivory",
    "xerox-1100-dolphin xerox-1108-dandelion xerox-1132-dorado xerox-alto xerox-star-8010",
    "unix unix-v6 unix-v7 bsd 4-3bsd system-v sunos ultrix",
    "tops-10 tops-20 tenex its waits",
    "maclisp lisp-machine-lisp-lang zetalisp common-lisp interlisp-lang scheme lisp emacs-lisp",
    "c b-language bcpl c++ pascal",
    "sun-1 sun-2 sun-3 sparcstation-1",
    "ms-dos pc-dos cp-m cp-m-86",
    "mit-cons mit-cadr lmi-lambda ti-explorer",
    "unibus q-bus massbus multibus s-100-bus isa-bus eisa pci vme nubus",
    "zilog-z80 mos-6502 intel-8080",
    "gnu-emacs teco-emacs zmacs vi ed",
    "apple commodore atari acorn sinclair-research",
    "dec data-general prime-computer wang-laboratories",
    "genera lisp-machine-lisp lmi-lisp-os interlisp-d",
]

FAMILIES_HERDR = [
    "terminal.put terminal.put_begin terminal.put_chunk terminal.put_finish terminal.put_abort",
    "terminal.get terminal.list terminal.read terminal.send terminal.keys terminal.wait",
    "terminal.kill terminal.rm terminal.keep terminal.interrupt terminal.label",
    "machine.add machine.list machine.connect machine.rename machine.rm machine.exec",
    "file.read file.write file.edit doc.get doc.set",
    "server.status server.stop server.restart",
]


def hard_negative_rows():
    rows = []
    seen = set()
    for family in FAMILIES_HC:
        members = [m for m in family.split() if m in BY_SLUG]
        for slug in members:
            e = BY_SLUG[slug]
            forms = surface_forms(e)
            query = forms[int(stable_key("hn", slug)[:4], 16) % len(forms)]
            if (HC, slug) not in seen:
                seen.add((HC, slug))
                rows.append(row(query, HC, e["qid"], "hard-negative"))
    herdr = []
    for family in FAMILIES_HERDR:
        for m in family.split():
            herdr.append(row(m, HERDR, HERDR_QIDS[m], "hard-negative"))
    hc = sorted(rows, key=lambda r: stable_key("hn-order", r["query"]))
    herdr.sort(key=lambda r: stable_key("hn-order", r["query"]))
    out = herdr[:30] + hc[:70]
    assert len(out) == 100, (len(hc), len(herdr))
    return out


# ---- false friends / not present -------------------------------------------------------------

ABSENT_NEAR_MISS = [
    "PDP-9", "PDP-5", "PDP-14", "VAX-11/785", "VAX 6000", "Intel 80186", "Intel 8048", "Intel 8051", "Z80000",
    "IBM 7080", "IBM 360/91", "Cray-3", "Apple IIc", "Apple IIgs", "Macintosh Plus", "Symbolics 3645",
    "Symbolics 3650", "Symbolics G-machine", "Xerox 1186", "TI Explorer II", "LMI K-machine", "Unix V8", "UNIX System III",
    "4.2BSD", "TOPS-30", "RSTS/E", "Multics Honeywell 68/80", "CDC 3600", "CDC 1604", "Burroughs B6700", "DEC Rainbow",
    "Atari ST", "Amiga 1000", "Commodore VIC-20", "TRS-80 Model III", "Compaq Portable", "Sun-4", "NeXT Cube",
    "MIPS R3000", "Motorola 68010",
]
GENERIC_FALSE_FRIENDS = [
    "terminal", "session", "host", "frame", "mirror", "scrollback", "alternate screen", "resize", "attach", "label",
    "window", "pane", "focus", "tile", "buffer", "process", "pty", "incarnation", "winsize", "placement",
]


def false_friend_rows():
    hc_names = names_in(HC)
    herdr_names = names_in(HERDR)
    rows = []
    for q in ABSENT_NEAR_MISS:
        assert normalize(q) not in hc_names, q
        rows.append(row(q, HC, None, "false-friend"))
    for q in GENERIC_FALSE_FRIENDS:
        assert normalize(q) not in hc_names, q
        rows.append(row(q, HC, None, "false-friend"))
    cross_hc = ["PDP-11", "VAX-11/780", "Intel 8086", "Symbolics 3600", "Common Lisp", "Unix", "POSIX", "UNIBUS",
                "Xerox Alto", "ITS", "Multics", "Smalltalk", "Zilog Z80", "IBM System/360", "MIT CADR", "Genera",
                "Motorola 68000", "IEEE 754", "Cray-1", "TOPS-20"]
    for q in cross_hc:
        assert normalize(q) not in herdr_names, q
        rows.append(row(q, HERDR, None, "false-friend"))
    cross_herdr = ["terminal.attach", "terminal.get", "machine.exec", "file.read", "server.status", "events.subscribe",
                   "terminal.put_begin", "rpc.discover", "doc.set", "terminal.wait", "machine.add", "terminal.keys",
                   "templates.list", "terminal.interrupt", "machine.rename", "terminal.label", "file.edit",
                   "server.restart", "terminal.keep", "hello"]
    for q in cross_herdr:
        assert normalize(q) not in hc_names, q
        rows.append(row(q, HC, None, "false-friend"))
    assert len(rows) == 100, len(rows)
    return rows


def split(rows):
    assert len({(r["cluster"], r["query"]) for r in rows}) == len(rows), "duplicate query within cluster"
    for kind in {r["kind"] for r in rows}:
        ordered = sorted((r for r in rows if r["kind"] == kind),
                         key=lambda r: stable_key("split", r["cluster"], r["query"]))
        for index, r in enumerate(ordered):
            r["split"] = "dev" if index % 2 == 0 else "test"
    return rows


def main():
    rows = syntactic_rows() + semantic_rows() + hard_negative_rows() + false_friend_rows()
    rows = split(rows)
    kind_order = {"syntactic": 0, "semantic": 1, "hard-negative": 2, "false-friend": 3}
    rows.sort(key=lambda r: (kind_order[r["kind"]], r["split"], stable_key("final", r["query"], r["cluster"])))
    with open(os.path.join(HERE, "corpus.jsonl"), "w", encoding="utf-8", newline="\n") as out:
        for r in rows:
            out.write(json.dumps(r, sort_keys=True, ensure_ascii=False, separators=(",", ":")) + "\n")
    print(len(rows))


if __name__ == "__main__":
    main()
