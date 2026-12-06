#!/usr/bin/env bash
set -euo pipefail

usage() {
  cat <<'HELP'
Usage: scripts/bakeoff.sh --smoke
       scripts/bakeoff.sh --combo 1A3A|1A3B|1B3A|1B3B [--runs N]
       scripts/bakeoff.sh --replay URL SESSION.jsonl
       scripts/bakeoff.sh --record URL CALLS.jsonl SESSION.jsonl

Use nix develop .#embeddings for embedding combinations. Each full run starts
its own disposable loopback backend. Results and patches go under bench/out/.
Runs defaults to 50 for cold loads and embedding latency. M2 and each M3 worker
perform 200 writes. Smoke uses memory, lexical, two cold loads and two writes.
Session calls have mode, tool, arguments and actor. Record adds status and result.
HELP
}

cd -- "$(dirname -- "${BASH_SOURCE[0]}")/.."
case "${1:-}" in
  --help|-h) usage; exit 0 ;;
  --record|--replay)
    action=$1
    if [[ $action == --record && $# != 4 || $action == --replay && $# != 3 ]]; then usage >&2; exit 2; fi
    export BENCH_URL=$2 BENCH_INPUT=$3
    if [[ $action == --record ]]; then
      export BENCH_SESSION=$4
      form='(let ((caller (cartulary.bench:gateway-client (uiop:getenv "BENCH_URL"))))
              (with-open-file (out (uiop:getenv "BENCH_SESSION") :direction :output :if-exists :error :external-format :utf-8)
                (dolist (row (cartulary.bench::read-json-lines (uiop:getenv "BENCH_INPUT")))
                  (cartulary.bench:record-call out caller (gethash "mode" row) (gethash "tool" row)
                    (gethash "arguments" row) :actor (gethash "actor" row)))))'
    else
      form='(format t "~D calls matched.~%" (cartulary.bench:replay-session (uiop:getenv "BENCH_INPUT")
              (cartulary.bench:gateway-client (uiop:getenv "BENCH_URL"))))'
    fi
    exec scripts/sbcl --non-interactive --eval '(asdf:load-system "cartulary/bench")' --eval "$form" ;;
  --smoke)
    [[ $# == 1 ]] || { usage >&2; exit 2; }
    combo=smoke; runs=2 ;;
  --combo)
    combo=${2:-}
    [[ $combo =~ ^1[AB]3[AB]$ ]] || { usage >&2; exit 2; }
    shift 2
    runs=50
    if (( $# )); then
      [[ $# == 2 && $1 == --runs && $2 =~ ^[1-9][0-9]*$ ]] || { usage >&2; exit 2; }
      runs=$2
    fi ;;
  *) usage >&2; exit 2 ;;
esac

export BENCH_COMBO="$combo" BENCH_RUNS="$runs"
if [[ $combo != smoke ]]; then
  state=$(mktemp -d)
  pg_started=false
  ox_pid=
  cleanup() {
    if [[ -n $ox_pid ]]; then kill "$ox_pid" 2>/dev/null || true; wait "$ox_pid" 2>/dev/null || true; fi
    if [[ $pg_started == true ]]; then pg_ctl -D "$state/pg" -m fast -w stop >/dev/null; fi
    rm -rf -- "$state"
  }
  trap cleanup EXIT
  trap 'exit 130' INT
  trap 'exit 143' TERM
  free_port() {
    python3 -c 'import socket; s=socket.socket(); s.bind(("127.0.0.1",0)); print(s.getsockname()[1])'
  }
  if [[ $combo == 1A* ]]; then
    export PGHOST=127.0.0.1 PGUSER=cartulary PGDATABASE=postgres
    PGPORT=$(free_port); export PGPORT
    initdb -D "$state/pg" -U "$PGUSER" --auth=trust --encoding=UTF8 --no-locale >/dev/null
    pg_ctl -D "$state/pg" -l "$state/postgres.log" -p "$(command -v postgres)" \
      -o "-h 127.0.0.1 -p $PGPORT -k ." -w start >/dev/null
    pg_started=true
  else
    port=$(free_port)
    export CARTULARY_OXIGRAPH_URL="http://127.0.0.1:$port"
    oxigraph serve --location "$state/ox" --bind "127.0.0.1:$port" >"$state/ox.log" 2>&1 & ox_pid=$!
    for ((i=0;i<100;i++)); do
      kill -0 "$ox_pid" || { cat "$state/ox.log" >&2; exit 1; }
      if curl --noproxy '*' -fsS -H 'Content-Type: application/sparql-query' --data 'ASK {}' \
          "$CARTULARY_OXIGRAPH_URL/query" >/dev/null 2>&1; then break; fi
      sleep 0.1
    done
  fi
  if [[ $combo == *3B ]]; then
    CARTULARY_EMBEDDER_PORT=$(free_port)
    export CARTULARY_EMBEDDER_PORT CARTULARY_EMBEDDER_HOST=127.0.0.1
    export CARTULARY_EMBEDDER_URL="http://127.0.0.1:$CARTULARY_EMBEDDER_PORT"
  fi
fi
scripts/sbcl --non-interactive --eval '(asdf:load-system "cartulary/bench")' \
  --eval '(let ((combo (uiop:getenv "BENCH_COMBO")))
            (cartulary.bench:run-bakeoff combo (parse-integer (uiop:getenv "BENCH_RUNS")) :smoke (equal combo "smoke")))'
