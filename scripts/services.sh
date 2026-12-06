#!/usr/bin/env bash
set -euo pipefail
umask 077

action=${1:-}
case "$action" in
  up|down|status) ;;
  *) printf 'Usage: %s up|down|status\n' "$0" >&2; exit 2 ;;
esac

root=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")/.." && pwd -P)
state="$root/.state"
pg_data="$state/postgres"
pg_port=55432
oxigraph_address=127.0.0.1:7878
oxigraph_pid_file="$state/oxigraph.pid"
oxigraph_log="$state/oxigraph.log"
mkdir -p -- "$state"
exec 9>"$state/services.lock"
flock 9

unset PGOPTIONS PGSERVICE PGSERVICEFILE
export PGCONNECT_TIMEOUT=2
pg_connection=(--host "$pg_data" --port "$pg_port" --username cartulary --no-password)

postgres_running() {
  [[ -f "$pg_data/PG_VERSION" ]] && pg_ctl -D "$pg_data" status >/dev/null 2>&1
}

postgres_extensions() {
  psql -XAt -v ON_ERROR_STOP=1 "${pg_connection[@]}" --dbname cartulary \
    --command "SELECT count(*) = 2 FROM pg_extension WHERE extname IN ('pg_trgm', 'vector')"
}

stop_postgres() {
  if postgres_running; then
    pg_ctl -D "$pg_data" -m fast -w -t 15 stop
  fi
}

# A saved start time lets us reject a PID reused by an unrelated process.
process_start_time() {
  local stat
  local -a fields
  stat=$(cat -- "/proc/$1/stat" 2>/dev/null) || return 1
  read -r -a fields <<< "${stat##*) }"
  [[ ${fields[0]:-} != Z && ${fields[19]:-} ]] || return 1
  printf '%s\n' "${fields[19]}"
}

oxigraph_running() {
  local start_time
  [[ -f "$oxigraph_pid_file" ]] || return 1
  read -r oxigraph_pid start_time < "$oxigraph_pid_file" || return 1
  [[ $oxigraph_pid =~ ^[1-9][0-9]*$ && $start_time =~ ^[0-9]+$ ]] &&
    [[ $(process_start_time "$oxigraph_pid") = "$start_time" ]]
}

oxigraph_ready() {
  oxigraph_running &&
    grep -Fq "Listening for requests at http://$oxigraph_address" "$oxigraph_log" &&
    curl --noproxy '*' -fsS --max-time 2 \
      -H 'Content-Type: application/sparql-query' \
      -H 'Accept: application/sparql-results+json' \
      --data 'ASK { ?s ?p ?o }' "http://$oxigraph_address/query" 2>/dev/null |
    jq -e '.boolean | type == "boolean"' >/dev/null
}

stop_oxigraph() {
  local attempt
  if oxigraph_running; then
    kill -TERM "$oxigraph_pid" || ! oxigraph_running || return 1
    for ((attempt=0; attempt<100; attempt++)); do
      oxigraph_running || break
      sleep 0.1
    done
    if oxigraph_running; then
      printf 'Oxigraph did not stop. See %s\n' "$oxigraph_log" >&2
      return 1
    fi
  fi
  rm -f -- "$oxigraph_pid_file"
}

start_services() {
  local attempt
  started_pg=false
  started_oxigraph=false
  trap 'rollback_startup' EXIT
  trap 'exit 130' INT
  trap 'exit 143' TERM

  if [[ ! -f "$pg_data/PG_VERSION" ]]; then
    initdb --pgdata "$pg_data" --username cartulary --auth=trust \
      --encoding=UTF8 --no-locale > "$state/initdb.log" 2>&1 || {
      cat "$state/initdb.log" >&2
      return 1
    }
  fi
  if ! postgres_running; then
    started_pg=true
    # Postgres changes its working directory to PGDATA before binding '.'.
    pg_ctl -D "$pg_data" -l "$state/postgres.log" -p "$(command -v postgres)" \
      -o "-h 127.0.0.1 -p $pg_port -k ." -w -t 15 start 9>&-
  fi
  if [[ $(psql -XAt -v ON_ERROR_STOP=1 "${pg_connection[@]}" --dbname postgres \
      --command "SELECT 1 FROM pg_database WHERE datname = 'cartulary'") != 1 ]]; then
    createdb "${pg_connection[@]}" --maintenance-db postgres cartulary
  fi
  psql -Xq -v ON_ERROR_STOP=1 "${pg_connection[@]}" --dbname cartulary \
    --command 'CREATE EXTENSION IF NOT EXISTS vector; CREATE EXTENSION IF NOT EXISTS pg_trgm;'
  [[ $(postgres_extensions) = t ]]

  if ! oxigraph_running; then
    nohup oxigraph serve --location "$state/oxigraph" --bind "$oxigraph_address" \
      </dev/null >"$oxigraph_log" 2>&1 9>&- &
    local pid=$! start_time
    start_time=$(process_start_time "$pid")
    printf '%s %s\n' "$pid" "$start_time" > "$oxigraph_pid_file"
    started_oxigraph=true
  fi
  for ((attempt=0; attempt<100; attempt++)); do
    if oxigraph_ready; then
      trap - EXIT INT TERM
      printf 'Postgres ready on 127.0.0.1:%s\nOxigraph ready on %s\n' "$pg_port" "$oxigraph_address"
      return 0
    fi
    oxigraph_running || break
    sleep 0.1
  done
  printf 'Oxigraph did not become ready. See %s\n' "$oxigraph_log" >&2
  return 1
}

rollback_startup() {
  if "$started_oxigraph"; then stop_oxigraph || true; fi
  if "$started_pg"; then stop_postgres || true; fi
}

case "$action" in
  up) start_services ;;
  down)
    result=0
    stop_oxigraph || result=1
    stop_postgres || result=1
    exit "$result"
    ;;
  status)
    result=0
    if postgres_running && [[ $(postgres_extensions 2>/dev/null) = t ]]; then
      printf 'Postgres ready on 127.0.0.1:%s\n' "$pg_port"
    else
      printf 'Postgres unavailable\n'
      result=1
    fi
    if oxigraph_ready; then
      printf 'Oxigraph ready on %s\n' "$oxigraph_address"
    else
      printf 'Oxigraph unavailable\n'
      result=1
    fi
    exit "$result"
    ;;
esac
