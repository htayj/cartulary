#!/usr/bin/env bash
set -euo pipefail
exec "$(dirname -- "$0")/sbcl" --script /dev/stdin "$@" <<'LISP'
(let ((*standard-output* *error-output*))
  (asdf:load-system "cartulary/seeders"))
(handler-case (cartulary.seeders:main (uiop:command-line-arguments))
  (error (condition)
    (format *error-output* "~&seed-anchors: ~A~%" condition)
    (uiop:quit 1)))
LISP
