#!/usr/bin/env bash
# One fresh SBCL per (rule-set, size): in-process sequences contaminate timings via GC.
cd "$(dirname "$0")/../.."
RULESFILE=${RULESFILE:-rules.lisp}
for r in none missing-expected-facet dangling-stub-frontier single-valued-contradiction unaccounted-source-entity invariant-conflict all; do
  for n in ${SIZES:-100 500 1000 2000 4000 8000}; do
    BISECT_RULESFILE=$RULESFILE BISECT_RULES=$r BISECT_SIZES=$n timeout ${PER_RUN_TIMEOUT:-60} \
      agent-job -- nix develop -c scripts/sbcl --non-interactive --load spikes/lisa-wm/bisect.lisp 2>&1 \
      | grep '^rev=' || echo "rules=($r) n=$n TIMEOUT/FAIL"
  done
done
