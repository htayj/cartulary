#!/usr/bin/env python3
"""Write ui-multiplexer-core.json and ../neglect-probes.json deterministically."""
import os
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(HERE, "..", "historical-computing"))

from fxlib import SLUG_RE, IdSource, write_json  # noqa: E402

PACK = "ui-multiplexer-core"

QUESTIONS = [
    ("CQ-SPACE",
     "How is geometry divided into a hierarchy, what are its leaf nodes, and how does a leaf become a native operating-system mirror or window?",
     ["concept", "relation", "invariant"]),
    ("CQ-OCCUPANCY",
     "What holds a container's content or application state, what is the cardinality between containers and content, and what is the content's lifetime when zero containers show it?",
     ["concept", "relation", "invariant"]),
    ("CQ-VIEW-STATE",
     "When several containers show the same content, which facets are per-container and which are shared?",
     ["concept", "relation", "invariant"]),
    ("CQ-INPUT",
     "What is the full dispatch chain from a raw display event through keymaps, command tables, translators, and encoders, including swallowed, prefix, and unbound chords?",
     ["concept", "operation", "relation", "invariant"]),
    ("CQ-TYPED-UI",
     "How does rendered output keep its typed object identity across renames and redisplay?",
     ["concept", "relation", "operation"]),
    ("CQ-PLACEMENT-HISTORY",
     "Which automated policies choose the container for new content, and are undo and previous histories per container or global?",
     ["concept", "operation", "invariant"]),
    ("CQ-PROCESS-GEOMETRY",
     "How is an operating-system subprocess or PTY attached to a container, how is (rows, cols) arbitrated under multiple observers and reattach, and what are the exit and respawn incarnation semantics?",
     ["concept", "relation", "operation", "invariant"]),
]

PROBES = {
    "source/clim-2": [
        ("output-record", "concept"), ("updating-output", "operation"), ("presentation-translator", "concept"),
        ("presentation-to-command-translator", "operation"), ("input-context", "concept"),
        ("command-table", "concept"), ("space-requirement", "concept"), ("compose-space", "operation"),
        ("allocate-space", "operation"), ("mirror", "concept"),
    ],
    "source/gnu-emacs": [
        ("process-filter", "concept"), ("process-sentinel", "concept"), ("set-process-window-size", "operation"),
        ("marker", "concept"), ("overlay", "concept"), ("indirect-buffer", "concept"),
        ("display-buffer-alist", "concept"), ("window-dedicated-p", "relation"), ("side-window", "concept"),
        ("window-configuration", "concept"), ("major-mode", "concept"), ("minor-mode", "concept"),
        ("input-decode-map", "concept"),
    ],
    "source/stumpwm": [
        ("tile-group", "concept"), ("float-group", "concept"), ("dynamic-group", "concept"),
        ("frame-tree", "concept"), ("define-frame-preference", "operation"), ("pull-window", "operation"),
        ("define-stumpwm-type", "operation"), ("*mouse-focus-policy*", "concept"), ("head", "concept"),
    ],
    "source/common-term": [
        ("session", "concept"), ("host", "concept"), ("alternate-screen", "concept"), ("scrollback", "concept"),
        ("dec-private-modes", "concept"), ("da1-reply", "operation"), ("dsr-reply", "operation"),
    ],
    "source/herdr-core": [
        ("terminal.attach-frame-kinds", "concept"), ("resize-law", "invariant"),
        ("respawn-incarnation", "concept"),
    ],
}
PROBE_TEXT = {
    "source/clim-2": "Neglected CLIM concept (design doc 8.1 failure mode 1): must be cataloged with its pillar facets or scoped out with an accepted rationale.",
    "source/gnu-emacs": "Neglected Emacs concept (design doc 8.1 failure mode 1): must be cataloged with its pillar facets or scoped out with an accepted rationale.",
    "source/stumpwm": "Neglected StumpWM concept (design doc 8.1 failure mode 1): must be cataloged with its pillar facets or scoped out with an accepted rationale.",
    "source/common-term": "Neglected terminal-emulation concept (design doc 8.1 failure mode 1): must be cataloged with its pillar facets or scoped out with an accepted rationale.",
    "source/herdr-core": "Neglected herdr-core law (design doc 8.1 failure mode 1): must be cataloged with its pillar facets or scoped out with an accepted rationale.",
}


def main():
    ids = IdSource("cq-packs")
    write_json(os.path.join(HERE, f"{PACK}.json"), {
        "name": PACK,
        "description": "Executable domain competency questions attached to every source-catalog cluster.",
        "questions": [{
            "record": "competency-question", "id": ids.next(), "domain_pack": PACK, "cq_code": code,
            "question_text": text, "required_meta_kinds": kinds,
        } for code, text, kinds in QUESTIONS],
    })
    sources = {}
    for cluster, probes in sorted(PROBES.items()):
        entries = []
        for slug, kind in probes:
            assert SLUG_RE.match(slug), slug
            entries.append({
                "slug": slug, "qid": f"{cluster}#{slug}", "meta_kind_hint": kind,
                "pass_when": "non-stub entity with its pillar facets, or anchor out-of-scope with an accepted rationale",
            })
        sources[cluster] = {"description": PROBE_TEXT[cluster], "probes": entries}
    write_json(os.path.join(HERE, "..", "neglect-probes.json"), {
        "version": 1,
        "source": "ACTION_PLAN.md section 5 step 3; design doc section 8.1",
        "note": "Probe slugs for herdr-core and common-term prose items are the proposed canonical slugs; meta_kind_hint is advisory.",
        "sources": sources,
    })
    print(sum(len(v) for v in PROBES.values()), "probes")


if __name__ == "__main__":
    main()
