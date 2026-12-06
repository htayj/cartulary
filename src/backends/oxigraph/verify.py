"""Run from the repo root: agent-job -- nix develop -c python3 -B src/backends/oxigraph/verify.py"""
import os
from pathlib import Path
import subprocess
import sys
import tempfile

# Reuse S1's private port-zero listener and process cleanup.
sys.dont_write_bytecode = True
sys.path.insert(0, str(Path("spikes/oxigraph").resolve()))
from spike import server


def verify(db, phase, tmp):
    with server(db) as url:
        subprocess.run(["scripts/sbcl", "--eval", '(asdf:load-system "cartulary/tests")',
                        "--script", "src/backends/oxigraph/verify.lisp"],
                       env=dict(os.environ, W15_URL=url, W15_PHASE=phase, W15_TEMP=str(tmp)),
                       check=True)


with tempfile.TemporaryDirectory(prefix="cartulary-w15-") as scratch:
    tmp = Path(scratch)
    verify(tmp / "source", "source", tmp)
    subprocess.run(["oxigraph", "load", "--location", tmp / "restore",
                    "--file", tmp / "review.trig"], check=True)
    verify(tmp / "restore", "restore", tmp)
    print("Oxigraph live checks passed, including fresh CLI restore of 50 facts.")
