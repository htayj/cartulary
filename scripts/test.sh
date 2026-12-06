#!/usr/bin/env bash
set -euo pipefail

if [[ $# -ne 1 ]]; then
  printf 'Usage: %s <suite>\n' "$0" >&2
  exit 2
fi

export CARTULARY_TEST_SUITE="$1"
exec "$(dirname -- "${BASH_SOURCE[0]}")/sbcl" --non-interactive \
  --eval '(asdf:load-system "cartulary/tests")' \
  --eval '(uiop:quit (if (cartulary.tests:run-suite (uiop:getenv "CARTULARY_TEST_SUITE")) 0 1))'
