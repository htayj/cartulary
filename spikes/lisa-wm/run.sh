#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")/../.."
out=spikes/lisa-wm/results.txt
agent-job -- nix develop -c scripts/sbcl --non-interactive --load spikes/lisa-wm/spike.lisp 2>&1 \
  | grep -v '^WARNING: redefining LOG4CL' | grep -v '^;' | grep -v '^$' | tee "$out"
